;;;; Native Compositor Screenshot & Capture Studio ("Generix Screenshot Studio")
;;;; Uses wlr_output / backend-capture-rgba directly (zero grim/slurp dependency),
;;;; produces typed generix-screenshot presentations, supports interactive region
;;;; cropping, in-place vector annotations, pure-Lisp PNG saving, Switchyard
;;;; artifact publishing, and present-to-agent dispatch.

(in-package #:generix.image-studio)

(defvar *screenshots-dir* nil
  "Optional override directory for saved screenshots; defaults to ~/Pictures/Screenshots/.")

(defun default-screenshots-dir ()
  (or *screenshots-dir*
      (merge-pathnames #P"Pictures/Screenshots/" (user-homedir-pathname))))

(defun timestamped-screenshot-path (&optional (prefix "generix"))
  (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
    (let ((dir (uiop:ensure-directory-pathname (default-screenshots-dir))))
      (merge-pathnames (format nil "~A-~4,'0D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D.png"
                               prefix yr mon day hr min sec)
                       dir))))

(defun default-capture-rgba (session)
  (let* ((backend (generix.session:session-backend session))
         (engine (generix.session:session-engine session))
         (out-id (generix.tier1:engine-output-id engine)))
    (generix.hal:backend-capture-rgba backend out-id)))

(defvar *screenshot-capture-fn* #'default-capture-rgba
  "Hook (session) -> (values rgba width height) for compositor framebuffer readback.")

(defvar *switchyard-publish-fn* nil
  "Optional override (path title) -> result-string for publishing Switchyard artifacts in tests.")

(defun capture-output-image (session &key (mode :output) (source-title "Primary Output"))
  "Capture the active compositor output into a typed GENERIX-SCREENSHOT."
  (multiple-value-bind (rgba w h) (funcall *screenshot-capture-fn* session)
    (unless (and rgba (plusp w) (plusp h) (= (length rgba) (* 4 w h)))
      (error "Compositor returned no complete RGBA frame (~Sx~S)" w h))
    (make-instance 'generix-screenshot
      :width w :height h :rgba (copy-seq rgba)
      :format :png :mode mode :source-title source-title
      :name (format nil "~A (~Dx~D)" source-title w h))))

(defun capture-window-image (session surface-entry)
  "Capture the output and crop to SURFACE-ENTRY's compositor geometry."
  (let* ((full (capture-output-image session :mode :window
                                     :source-title (or (generix.tier1:surface-entry-title surface-entry) "Window")))
         (cropped (image-crop full
                              (generix.tier1:surface-entry-x surface-entry)
                              (generix.tier1:surface-entry-y surface-entry)
                              (generix.tier1:surface-entry-width surface-entry)
                              (generix.tier1:surface-entry-height surface-entry))))
    (make-instance 'generix-screenshot
      :width (image-width cropped) :height (image-height cropped)
      :rgba (image-rgba cropped) :format :png
      :mode :window
      :source-title (or (generix.tier1:surface-entry-title surface-entry) "Window")
      :name (format nil "~A (~Dx~D)"
                    (or (generix.tier1:surface-entry-title surface-entry) "Window")
                    (image-width cropped) (image-height cropped)))))

(defun save-screenshot-png (shot &key path annotations)
  "Bake ANNOTATIONS onto SHOT, encode as PNG to PATH (or timestamped default), and return PATH."
  (let* ((baked (bake-image-annotations shot annotations))
         (dest (or path (timestamped-screenshot-path "generix-shot"))))
    (write-rgba-png dest (image-rgba baked) (image-width baked) (image-height baked))
    (setf (screenshot-saved-path shot) dest
          (image-path shot) dest)
    dest))

(defun copy-screenshot-png-to-clipboard (shot &optional (session generix.session:*active-session*))
  "Encode SHOT to PNG octets and copy to SESSION's Wayland clipboard as image/png.
Returns the encoded PNG octet vector."
  (let ((png (encode-rgba-png (image-rgba shot) (image-width shot) (image-height shot))))
    (when (and session (generix.session:session-backend session))
      (generix.hal:backend-clipboard-set-data
       (generix.session:session-backend session) "image/png" png))
    png))

(defun publish-screenshot-switchyard (shot &key path annotations)
  "Save SHOT if needed and publish it via *SWITCHYARD-PUBLISH-FN* or switchyard CLI."
  (when shot
    (let ((dest (or path (screenshot-saved-path shot)
                    (save-screenshot-png shot :annotations annotations))))
      (when dest
        (if *switchyard-publish-fn*
            (funcall *switchyard-publish-fn* dest (screenshot-source-title shot))
            (let ((native (sb-ext:native-namestring dest))
                  (slug (format nil "generix-shot-~D" (mod (get-universal-time) 1000000))))
              (generix.async:submit-async-job
               (lambda ()
                 (generix.async:run-bounded-command
                  (list "switchyard" "artifact" "publish" slug native "--title" (screenshot-source-title shot))
                  :timeout 15 :ignore-error-status t))
               :name "Publish screenshot artifact")
              slug))))))

(defun present-screenshot-to-agent (shot &key annotations)
  "Save SHOT if unsaved and dispatch it to the active agent via PRESENT-TO-AGENT."
  (when shot
    (unless (screenshot-saved-path shot)
      (save-screenshot-png shot :annotations annotations))
    (let* ((pkg (find-package :generix.agentic))
           (fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
      (when (and fn (fboundp fn))
        (funcall fn shot)))))

;;; ---------------------------------------------------------------------------
;;; Screenshot Studio Application
;;; ---------------------------------------------------------------------------

(defclass screenshot-studio-app (ui-window-app)
  ((viewport :reader studio-viewport)
   (current-shot :initform nil :accessor studio-current-shot)
   (captures :initform nil :accessor studio-captures)
   (info-card :initform (make-instance 'lcd-card :min-h 92) :reader studio-info-card)
   (windows-table :reader studio-windows-table)
   (captures-table :reader studio-captures-table)
   (status-label :initform (make-instance 'ui-label :text "") :reader studio-status-label)
   (mode-buttons :initform nil :accessor studio-mode-buttons))
  (:default-initargs :title "Screenshot & Capture Studio"))

(defun studio-update-info (app)
  (let* ((vp (studio-viewport app))
         (shot (studio-current-shot app))
         (crop (viewport-crop-rect vp))
         (anns (length (viewport-annotations vp))))
    (setf (lcd-lines (studio-info-card app))
          (if shot
              (list (cons (format nil "~A" (screenshot-source-title shot)) :kw)
                    (cons (format nil "~D x ~D  ·  Mode: ~A"
                                  (image-width shot) (image-height shot)
                                  (string-upcase (symbol-name (screenshot-mode shot)))) :well)
                    (cons (format nil "Tool: ~A  ·  Markups: ~D"
                                  (string-upcase (symbol-name (viewport-mode vp))) anns) :num)
                    (cons (if crop
                              (format nil "Crop: ~Dx~D @(~D,~D)" (third crop) (fourth crop) (first crop) (second crop))
                              "Crop: none (drag in Crop mode)")
                          (if crop :ok :muted))
                    (cons (if (screenshot-saved-path shot)
                              (format nil "Saved: ~A" (file-namestring (screenshot-saved-path shot)))
                              "Unsaved in-memory presentation")
                          (if (screenshot-saved-path shot) :ok :warn)))
              (list (cons "Ready to Capture" :kw)
                    (cons "Press [f] Full Screen, [w] Window," :well)
                    (cons "or [c] Region Crop" :well))))
    (setf (ui-label-text (studio-status-label app))
          (format nil "Tool: ~A  ·  [f full  w window  c crop  b box  h highlight  a arrow  u undo  Enter apply crop  Ctrl+S save]"
                  (string-upcase (symbol-name (viewport-mode vp)))))))

(defun studio-refresh-windows (app)
  (let* ((s generix.session:*active-session*)
         (eng (and s (generix.session:session-engine s)))
         (entries (and eng (generix.tier1:engine-list-all-active-surfaces eng))))
    (setf (ui-rows (studio-windows-table app))
          (loop for e in entries
                collect (list e (or (generix.tier1:surface-entry-title e)
                                    (generix.tier1:surface-entry-app-id e)
                                    "Surface")
                              (format nil "~Dx~D"
                                      (generix.tier1:surface-entry-width e)
                                      (generix.tier1:surface-entry-height e)))))))

(defun studio-set-mode (app mode)
  (let ((vp (studio-viewport app)))
    (setf (viewport-mode vp) mode
          (viewport-annotation-color vp)
          (case mode
            (:highlight #xF5B942A0)
            (:arrow #x52D17AFF)
            (t #xE84464FF)))
    (ui-play-sound :click)
    (studio-update-info app)))

(defparameter *studio-captures-max* 8
  "Maximum number of screenshots retained in Screenshot Studio's capture history.")
(defparameter *studio-captures-max-bytes* (* 64 1024 1024)
  "Maximum cumulative RGBA pixel bytes retained across older Screenshot Studio captures.")

(defun %trim-studio-captures (captures)
  "Keep the newest capture plus older captures within *STUDIO-CAPTURES-MAX* and *STUDIO-CAPTURES-MAX-BYTES*."
  (let ((kept nil)
        (count 0)
        (bytes 0)
        (max-count (max 1 *studio-captures-max*))
        (max-bytes (max 0 *studio-captures-max-bytes*)))
    (dolist (c captures)
      (let ((sz (if (and c (image-rgba c)) (length (image-rgba c)) 0)))
        (when (or (zerop count)
                  (and (< count max-count) (<= (+ bytes sz) max-bytes)))
          (push c kept)
          (incf count)
          (incf bytes sz))))
    (nreverse kept)))

(defun studio-install-capture (app shot &key (mode :pan))
  (let ((vp (studio-viewport app)))
    (setf (studio-current-shot app) shot
          (viewport-image vp) shot
          (viewport-annotations vp) nil
          (viewport-crop-rect vp) nil)
    (viewport-fit vp)
    (studio-set-mode app mode)
    (setf (studio-captures app) (%trim-studio-captures (cons shot (studio-captures app))))
    (setf (ui-rows (studio-captures-table app))
          (loop for c in (studio-captures app)
                collect (list c (format nil "~A (~Dx~D)"
                                        (string-upcase (symbol-name (screenshot-mode c)))
                                        (image-width c) (image-height c)))))
    (setf (ui-value (studio-captures-table app)) shot)
    (studio-refresh-windows app)
    (studio-update-info app)
    shot))

(defun studio-capture-full (app &key (tool-mode :pan))
  (let ((s generix.session:*active-session*))
    (if s
        (handler-case
            (let ((shot (capture-output-image s :mode (if (eq tool-mode :crop) :region :output))))
              (ui-play-sound :eval)
              (studio-install-capture app shot :mode tool-mode))
          (error (e)
            (setf (ui-label-text (studio-status-label app)) (format nil "Capture failed: ~A" e))
            nil))
        (progn
          (setf (ui-label-text (studio-status-label app)) "No active compositor session")
          nil))))

(defun studio-capture-selected-window (app)
  (let* ((s generix.session:*active-session*)
         (eng (and s (generix.session:session-engine s)))
         (sel (or (ui-value (studio-windows-table app))
                  (and eng (find (generix.tier1:engine-focused-surface-id eng)
                                 (generix.tier1:engine-list-all-active-surfaces eng)
                                 :key #'generix.tier1:surface-entry-id)))))
    (if (and s sel)
        (handler-case
            (let ((shot (capture-window-image s sel)))
              (ui-play-sound :eval)
              (studio-install-capture app shot :mode :pan))
          (error (e)
            (setf (ui-label-text (studio-status-label app)) (format nil "Window capture failed: ~A" e))
            nil))
        (progn
          (setf (ui-label-text (studio-status-label app)) "Select a window to capture")
          nil))))

(defun studio-apply-crop (app)
  (let* ((vp (studio-viewport app))
         (shot (studio-current-shot app))
         (rect (viewport-crop-rect vp)))
    (when (and shot rect)
      (let* ((baked (bake-image-annotations shot (viewport-annotations vp)))
             (cropped (image-crop baked (first rect) (second rect) (third rect) (fourth rect)))
             (next (make-instance 'generix-screenshot
                     :width (image-width cropped) :height (image-height cropped)
                     :rgba (image-rgba cropped) :format :png
                     :mode :region
                     :source-title (format nil "~A [crop]" (screenshot-source-title shot))
                     :name (format nil "Region (~Dx~D)" (image-width cropped) (image-height cropped)))))
        (ui-play-sound :rocker)
        (studio-install-capture app next :mode :pan)))))

(defun studio-save-png (app &optional explicit-path)
  (let ((shot (studio-current-shot app)))
    (if shot
        (handler-case
            (let ((dest (save-screenshot-png shot :path explicit-path
                                             :annotations (viewport-annotations (studio-viewport app)))))
              (ui-play-sound :eval)
              (studio-update-info app)
              (setf (ui-label-text (studio-status-label app))
                    (format nil "Saved PNG -> ~A" (sb-ext:native-namestring dest)))
              dest)
          (error (e)
            (setf (ui-label-text (studio-status-label app)) (format nil "Save failed: ~A" e))
            nil))
        (progn
          (setf (ui-label-text (studio-status-label app)) "Nothing captured yet")
          nil))))

(defun studio-send-to-agent (app)
  (let ((shot (studio-current-shot app)))
    (when shot
      (unless (screenshot-saved-path shot)
        (studio-save-png app))
      (let* ((pkg (find-package :generix.agentic))
             (fn (and pkg (find-symbol "PRESENT-TO-AGENT" pkg))))
        (if (and fn (fboundp fn))
            (handler-case
                (progn
                  (funcall fn shot)
                  (ui-play-sound :eval)
                  (setf (ui-label-text (studio-status-label app))
                        (format nil "Dispatched ~A to Agent Desk" (nth-value 1 (present-object shot)))))
              (error (e)
                (setf (ui-label-text (studio-status-label app)) (format nil "Agent dispatch failed: ~A" e))))
            (setf (ui-label-text (studio-status-label app)) "Agentic subsystem not loaded"))))))

(defun studio-publish-switchyard (app)
  (let ((shot (studio-current-shot app)))
    (when shot
      (let ((path (or (screenshot-saved-path shot) (studio-save-png app))))
        (when path
          (if *switchyard-publish-fn*
              (let ((res (funcall *switchyard-publish-fn* path (screenshot-source-title shot))))
                (ui-play-sound :eval)
                (setf (ui-label-text (studio-status-label app)) (format nil "Published: ~A" res)))
              (let ((native (sb-ext:native-namestring path))
                    (slug (format nil "generix-shot-~D" (mod (get-universal-time) 1000000))))
                (setf (ui-label-text (studio-status-label app))
                      (format nil "Publishing ~A to Switchyard..." slug))
                (generix.async:submit-async-job
                 (lambda ()
                   (generix.async:run-bounded-command
                    (list "switchyard" "artifact" "publish" slug native "--title" (screenshot-source-title shot))
                    :timeout 15 :ignore-error-status t))
                 :name "Publish screenshot artifact"))))))))

(defmethod initialize-instance :after ((app screenshot-studio-app) &key initial-shot initial-mode)
  (let* ((vp (make-instance 'ui-image-viewport :id :studio-viewport :weight 1 :loupe-p nil
                            :on-change (lambda (v reason)
                                         (declare (ignore v reason))
                                         (studio-update-info app))
                            :on-pick (lambda (v ix iy r g b a)
                                       (declare (ignore v))
                                       (let ((sw (make-color-swatch r g b a ix iy)))
                                         (copy-swatch-hex sw)
                                         (setf (ui-label-text (studio-status-label app))
                                               (format nil "Picked & copied ~A (#x~8,'0X) at (~D,~D)"
                                                       (swatch-hex sw) (swatch-argb32 sw) ix iy))))))
         (win-tbl (make-instance 'ui-table :id :studio-windows :headers '("Window" "Size")))
         (cap-tbl (make-instance 'ui-table :id :studio-captures :headers '("Session Captures")))
         (bar1 (make-instance 'ui-hstack :gap 4 :padding 4 :raised-p t
                 :children (list (action-btn "Full" (lambda () (studio-capture-full app :tool-mode :pan))
                                             :hint "Capture full output [f]")
                                 (action-btn "Window" (lambda () (studio-capture-selected-window app))
                                             :hint "Capture selected window [w]")
                                 (action-btn "Region" (lambda () (studio-capture-full app :tool-mode :crop))
                                             :hint "Capture and crop region")
                                 (action-btn "Pan" (lambda () (studio-set-mode app :pan))
                                             :active-fn (lambda () (eq (viewport-mode vp) :pan)))
                                 (action-btn "Crop" (lambda () (studio-set-mode app :crop))
                                             :active-fn (lambda () (eq (viewport-mode vp) :crop)))
                                 (action-btn "Box" (lambda () (studio-set-mode app :box))
                                             :active-fn (lambda () (eq (viewport-mode vp) :box)))
                                 (action-btn "Mark" (lambda () (studio-set-mode app :highlight))
                                             :active-fn (lambda () (eq (viewport-mode vp) :highlight)))
                                 (action-btn "Arrow" (lambda () (studio-set-mode app :arrow))
                                             :active-fn (lambda () (eq (viewport-mode vp) :arrow)))
                                 (action-btn "Pick" (lambda () (studio-set-mode app :eyedropper))
                                             :active-fn (lambda () (eq (viewport-mode vp) :eyedropper)))
                                 (action-btn "Apply" (lambda () (studio-apply-crop app))
                                             :hint "Apply crop rectangle [Enter]")
                                 (action-btn "Undo" (lambda () (viewport-undo-annotation vp) (ui-play-sound :click))
                                             :hint "Undo last markup [u]")
                                 (action-btn "Clear" (lambda ()
                                                       (setf (viewport-annotations vp) nil)
                                                       (viewport-clear-crop vp)
                                                       (ui-play-sound :click))
                                             :hint "Clear markups and crop"))))
         (bar2 (make-instance 'ui-hstack :gap 4 :padding 4 :raised-p t
                 :children (list (action-btn "Save PNG" (lambda () (studio-save-png app)) :primary t)
                                 (action-btn "Copy Path"
                                   (lambda ()
                                     (let* ((shot (studio-current-shot app))
                                            (p (and shot (or (screenshot-saved-path shot) (studio-save-png app)))))
                                       (when p
                                         (copy-text-to-clipboard (sb-ext:native-namestring p))
                                         (ui-play-sound :click)
                                         (setf (ui-label-text (studio-status-label app))
                                               (format nil "Copied path: ~A" (sb-ext:native-namestring p)))))))
                                 (action-btn "Viewer"
                                   (lambda ()
                                     (when (studio-current-shot app)
                                       (view-image (bake-image-annotations (studio-current-shot app)
                                                                           (viewport-annotations vp))))))
                                 (action-btn "Inspect" (lambda () (inspect-target (studio-current-shot app))))
                                 (action-btn "Splice" (lambda () (splice-target (studio-current-shot app))))
                                 (action-btn "Agent" (lambda () (studio-send-to-agent app)))
                                 (action-btn "Switchyard" (lambda () (studio-publish-switchyard app))))))
         (side (make-instance 'ui-vstack :gap 6 :padding 4 :min-w 215
                 :children (list (studio-info-card app)
                                 (make-instance 'ui-hstack :gap 4 :padding 0
                                   :children (list (make-instance 'ui-label :text "Windows" :weight 1)
                                                   (action-btn "Refresh" (lambda () (studio-refresh-windows app)))))
                                 (scroller win-tbl :weight 1 :min-h 110)
                                 (make-instance 'ui-label :text "Session Captures")
                                 (scroller cap-tbl :weight 1 :min-h 90))))
         (split (make-instance 'ui-split-pane :orientation :horizontal :weight 1 :sash-position 440
                  :children (list vp side)))
         (layout (make-instance 'ui-vstack :gap 4 :padding 4
                   :children (list bar1 bar2 split (studio-status-label app)))))
    (setf (slot-value app 'viewport) vp
          (slot-value app 'windows-table) win-tbl
          (slot-value app 'captures-table) cap-tbl
          (ui-action cap-tbl) (lambda (n)
                                (let ((shot (ui-value n)))
                                  (when (typep shot 'generix-screenshot)
                                    (setf (studio-current-shot app) shot
                                          (viewport-image vp) shot
                                          (viewport-annotations vp) nil
                                          (viewport-crop-rect vp) nil)
                                    (viewport-fit vp)
                                    (studio-update-info app)))))
    (ui-attach (ui-app-root app) layout)
    (studio-refresh-windows app)
    (if initial-shot
        (studio-install-capture app initial-shot :mode (or initial-mode :pan))
        (studio-update-info app))))

(defmethod generix.windows:app-handle-key ((app screenshot-studio-app) win eng kc ks mods state)
  (when (= state 1)
    (cond
      ((and (logbitp 2 mods) (= ks #x73)) ; Ctrl+S -> Save PNG
       (studio-save-png app) (return-from generix.windows:app-handle-key t))
      ((zerop (logand mods #x4c))
       (case ks
         (#x66 (studio-capture-full app :tool-mode :pan) (return-from generix.windows:app-handle-key t))
         (#x77 (studio-capture-selected-window app) (return-from generix.windows:app-handle-key t))
         (#x63 (studio-set-mode app :crop) (return-from generix.windows:app-handle-key t))
         (#x62 (studio-set-mode app :box) (return-from generix.windows:app-handle-key t))
         (#x68 (studio-set-mode app :highlight) (return-from generix.windows:app-handle-key t))
         (#x61 (studio-set-mode app :arrow) (return-from generix.windows:app-handle-key t))
         (#x65 (studio-set-mode app :eyedropper) (return-from generix.windows:app-handle-key t))
         (#x75 (viewport-undo-annotation (studio-viewport app)) (ui-play-sound :click)
          (return-from generix.windows:app-handle-key t))
         (#xff0d (when (viewport-crop-rect (studio-viewport app))
                   (studio-apply-crop app)
                   (return-from generix.windows:app-handle-key t)))))))
  (call-next-method))

(define-application screenshot-studio (:title "Screenshot & Capture Studio" :default-activity :dev)
  "Capture compositor outputs, windows, or regions as typed generix-screenshot presentations."
  (make-instance 'screenshot-studio-app))

(defun open-screenshot-studio-with-capture (shot &key (mode :pan) (session generix.session:*active-session*))
  "Open Screenshot Studio preloaded with exact GENERIX-SCREENSHOT presentation SHOT."
  (when session
    (let* ((eng (generix.session:session-engine session))
           (win (generix.windows:launch-application 'screenshot-studio eng))
           (app (generix.windows:native-window-app win)))
      (push win (generix.session:session-native-windows session))
      (when shot
        (let ((s-obj (if (typep shot 'generix-screenshot)
                         shot
                         (make-instance 'generix-screenshot
                           :width (image-width shot) :height (image-height shot)
                           :rgba (image-rgba shot) :format :png
                           :mode :region :source-title (image-name shot)
                           :name (image-name shot)
                           :path (image-path shot)
                           :saved-path (image-path shot)))))
          (studio-install-capture app s-obj :mode mode)))
      (let ((entry (generix.windows:window-entry win)))
        (when entry
          (generix.protocol:invoke-command 'generix.protocol:focus-window entry)))
      win)))

(defun launch-studio-with-capture (capture-mode)
  (let ((s generix.session:*active-session*))
    (when s
      (let ((shot (case capture-mode
                    (:output (ignore-errors (capture-output-image s :mode :output)))
                    (:region (ignore-errors (capture-output-image s :mode :region)))
                    (:window
                     (let* ((eng (generix.session:session-engine s))
                            (focused (find (generix.tier1:engine-focused-surface-id eng)
                                           (generix.tier1:engine-list-all-active-surfaces eng)
                                           :key #'generix.tier1:surface-entry-id)))
                       (if focused
                           (ignore-errors (capture-window-image s focused))
                           (ignore-errors (capture-output-image s :mode :output)))))
                    (t nil))))
        (let* ((win (generix.windows:launch-application 'screenshot-studio (generix.session:session-engine s)))
               (app (generix.windows:native-window-app win)))
          (push win (generix.session:session-native-windows s))
          (when shot
            (studio-install-capture app shot :mode (if (eq capture-mode :region) :crop :pan)))
          win)))))

(define-command open-screenshot-studio ((object presentation-object)) ()
  "Open the Generix Screenshot & Capture Studio."
  (declare (ignore object))
  (launch-studio-with-capture nil))

(define-command capture-full-screen ((object presentation-object)) ()
  "Capture the active compositor output into Screenshot Studio."
  (declare (ignore object))
  (launch-studio-with-capture :output))

(define-command capture-active-window ((object presentation-object)) ()
  "Capture the currently focused compositor window into Screenshot Studio."
  (declare (ignore object))
  (launch-studio-with-capture :window))

(define-command capture-region ((object presentation-object)) ()
  "Capture the output and enter interactive region crop mode in Screenshot Studio."
  (declare (ignore object))
  (launch-studio-with-capture :region))

;; First-class generix.agentic context packet serializers
(defmethod generix.agentic:serialize-for-agent ((img generix-image) &key (detail-level :standard))
  (declare (ignore detail-level))
  (generix.agentic:make-context-packet
   (if (typep img 'generix-screenshot) :generix-screenshot :generix-image)
   (image-name img)
   :fields (generix.agentic:context-fields
            "Dimensions" (format nil "~Dx~D" (image-width img) (image-height img))
            "Format" (symbol-name (image-format img))
            "Path" (and (image-path img) (sb-ext:native-namestring (image-path img)))
            "Capture Mode" (and (typep img 'generix-screenshot) (symbol-name (screenshot-mode img)))
            "Source" (and (typep img 'generix-screenshot) (screenshot-source-title img)))))

(defmethod generix.agentic:serialize-for-agent ((sw color-swatch) &key (detail-level :standard))
  (declare (ignore detail-level))
  (generix.agentic:make-context-packet
   :color-swatch
   (swatch-hex sw)
   :fields (generix.agentic:context-fields
            "Hex" (swatch-hex sw)
            "ARGB" (format nil "#x~8,'0X" (swatch-argb32 sw))
            "RGBA" (format nil "rgb(~D, ~D, ~D, ~D)" (swatch-r sw) (swatch-g sw) (swatch-b sw) (swatch-a sw))
            "Pixel" (and (swatch-x sw) (swatch-y sw) (format nil "(~D, ~D)" (swatch-x sw) (swatch-y sw))))))

(defmethod generix.agentic:serialize-for-agent ((sel generix.screenshot-overlay:screenshot-selection)
                                                &key (detail-level :standard))
  (declare (ignore detail-level))
  (let ((shot (generix.screenshot-overlay:selection-screenshot sel))
        (path (generix.screenshot-overlay:selection-saved-path sel)))
    (generix.agentic:make-context-packet
     :screenshot-selection
     (format nil "Region (~D,~D ~Dx~D)"
             (generix.screenshot-overlay:selection-x sel)
             (generix.screenshot-overlay:selection-y sel)
             (generix.screenshot-overlay:selection-width sel)
             (generix.screenshot-overlay:selection-height sel))
     :fields (generix.agentic:context-fields
              "Origin" (format nil "(~D, ~D)"
                               (generix.screenshot-overlay:selection-x sel)
                               (generix.screenshot-overlay:selection-y sel))
              "Dimensions" (format nil "~Dx~D"
                                   (generix.screenshot-overlay:selection-width sel)
                                   (generix.screenshot-overlay:selection-height sel))
              "Copied" (if (generix.screenshot-overlay:selection-copied-p sel) "image/png" "no")
              "PNG Bytes" (when (generix.screenshot-overlay:selection-png-bytes sel)
                            (format nil "~:D B" (length (generix.screenshot-overlay:selection-png-bytes sel))))
              "Path" (and path (sb-ext:native-namestring path))
              "Screenshot" (and shot (nth-value 1 (present-object shot)))))))
