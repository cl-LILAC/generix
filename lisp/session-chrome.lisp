(in-package #:generix.session)

(defun draw-panel-text (canvas text x y color)
  ;; The built-in bitmap face avoids foreign string marshalling per repaint.
  (loop for c across text for cx from x by 8 do
    (generix.canvas::%draw-char-bitmap canvas c cx y 1 color)))

(defun %output-clamped-scale-fp (output)
  "Return OUTPUT's 16.16 scale-fp clamped to >= +OUTPUT-SCALE-FP-ONE+ (0 B GC)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((sfp (if output (output-entry-scale-fp (the output-entry output)) +output-scale-fp-one+)))
    (declare (type (unsigned-byte 32) sfp))
    (if (> sfp +output-scale-fp-one+) sfp +output-scale-fp-one+)))

(defun %output-scale-fp-at (eng x y)
  "Return the clamped 16.16 scale-fp of the active output covering logical (X, Y), or panel output."
  (let ((outputs (engine-outputs eng))
        (n (engine-output-count eng)))
    (dotimes (i n (%output-clamped-scale-fp (engine-panel-output eng)))
      (let ((o (the output-entry (svref outputs i))))
        (when (and (output-entry-active-p o)
                   (<= (output-entry-x o) x) (< x (+ (output-entry-x o) (output-entry-width o)))
                   (<= (output-entry-y o) y) (< y (+ (output-entry-y o) (output-entry-height o))))
          (return (%output-clamped-scale-fp o)))))))

(declaim (inline %surface-matches-p ensure-overlay-surface upload-overlay-surface))

(defun %surface-matches-p (canvas tex w h scale-fp)
  "True when CANVAS and HAL texture TEX match logical size (W, H) and clamped HiDPI SCALE-FP (0 B GC)."
  (declare (type fixnum w h)
           (type (unsigned-byte 32) scale-fp)
           (type (unsigned-byte 64) tex)
           (optimize (speed 3) (safety 1)))
  (and canvas
       (/= tex +hal-handle-null+)
       (= (the fixnum (canvas-width (the rgba-canvas canvas))) w)
       (= (the fixnum (canvas-height (the rgba-canvas canvas))) h)
       (= (the (unsigned-byte 32) (canvas-scale-fp (the rgba-canvas canvas))) scale-fp)))

(defun %recreate-overlay-surface (backend canvas tex w h scale-fp &key gpu-ui-p transparent-p)
  "Cold path for ENSURE-OVERLAY-SURFACE: destroy stale resources and allocate a matched canvas/texture pair."
  (when (/= tex +hal-handle-null+)
    (ignore-errors (backend-destroy-texture backend tex)))
  (when canvas
    (ignore-errors (destroy-rgba-canvas canvas)))
  (let* ((fresh-c (make-rgba-canvas w h :scale-fp scale-fp))
         (pw (canvas-pixel-width fresh-c))
         (ph (canvas-pixel-height fresh-c))
         (fresh-t +hal-handle-null+))
    (when gpu-ui-p
      (let ((t0-tex (generix.gpu-ui:gpu-ui-attach-overlay backend fresh-c pw ph
                                                          :transparent-p transparent-p)))
        (when (plusp t0-tex)
          (setf fresh-t t0-tex))))
    (when (= fresh-t +hal-handle-null+)
      (setf fresh-t (backend-create-texture backend pw ph)))
    (values fresh-c fresh-t t)))

(defun ensure-overlay-surface (backend canvas tex w h
                               &optional (scale-fp +canvas-scale-fp-one+) gpu-ui-p transparent-p)
  "Ensure off-heap RGBA canvas CANVAS and HAL texture TEX match logical size (W, H) and HiDPI SCALE-FP.
Returns (VALUES CANVAS TEX RECREATED-P). On steady-state hit, returns the existing pair with 0 B allocation;
on size/scale/GPU-mode mismatch or missing texture, destroys stale resources and allocates fresh ones."
  (let ((sfp (if (and (integerp scale-fp) (> scale-fp +canvas-scale-fp-one+))
                 scale-fp
                 +canvas-scale-fp-one+))
        (want-gpu-mode (when gpu-ui-p (generix.gpu-ui:gpu-ui-desired-mode backend))))
    (declare (type (unsigned-byte 32) sfp))
    (if (and (%surface-matches-p canvas tex w h sfp)
             (eq want-gpu-mode (generix.gpu-ui:gpu-ui-overlay-mode canvas)))
        (values canvas tex nil)
        (%recreate-overlay-surface backend canvas tex w h sfp
                                   :gpu-ui-p gpu-ui-p :transparent-p transparent-p))))

(defun upload-overlay-surface (backend tex canvas)
  "Upload CANVAS's full physical backing buffer into HAL texture TEX (or flush GPU-UI display list, 0 B GC)."
  (or (generix.gpu-ui:gpu-ui-flush-overlay backend tex canvas)
      (backend-upload-texture backend tex
                              0 0 (canvas-pixel-width canvas) (canvas-pixel-height canvas)
                              (canvas-sap canvas) (canvas-stride canvas))))

(defun upload-overlay-subrect (backend tex canvas dx dy dw dh)
  "Upload logical sub-rectangle (DX, DY, DW, DH) of CANVAS into HAL texture TEX, scaling to
physical coordinates when CANVAS is HiDPI. Returns T if a non-empty region was uploaded."
  (let* ((pw (canvas-pixel-width canvas))
         (ph (canvas-pixel-height canvas))
         (stride (canvas-stride canvas))
         (sfp (canvas-scale-fp canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (px (max 0 (min pw (if hi-p (canvas-scale-px dx sfp) dx))))
         (py (max 0 (min ph (if hi-p (canvas-scale-px dy sfp) dy))))
         (px1 (max px (min pw (if hi-p (canvas-scale-px (+ dx dw) sfp) (+ dx dw)))))
         (py1 (max py (min ph (if hi-p (canvas-scale-px (+ dy dh) sfp) (+ dy dh)))))
         (upw (- px1 px))
         (uph (- py1 py)))
    (when (and (plusp upw) (plusp uph))
      (backend-upload-texture backend tex
                              px py upw uph
                              (sb-sys:sap+ (canvas-sap canvas)
                                           (+ (* py stride) (* 4 px)))
                              stride)
      t)))

(defun paint-workspace-popup (session w h x y painter)
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (sfp (%output-scale-fp-at eng x y)))
    (multiple-value-bind (canvas tex recreated-p)
        (ensure-overlay-surface backend (session-canvas session) (session-overlay-tex session)
                                w h sfp t t)
      (when recreated-p
        (setf (session-canvas session) canvas
              (session-overlay-tex session) tex))
      (funcall painter canvas)
      (upload-overlay-surface backend tex canvas)
      (let ((was-hidden (= (engine-overlay-texture eng) +hal-handle-null+)))
        (let ((r (engine-overlay-rect eng)))
          (setf (aref r 0) (float x 1f0)
                (aref r 1) (float y 1f0)
                (aref r 2) (float w 1f0) (aref r 3) (float h 1f0)))
        (setf (engine-overlay-texture eng) tex
              (getf (engine-ext eng) :switcher) t)
        (when (and was-hidden (not generix.theme:*minimal-session-p*))
          (generix.motion:motion-start :overlay-reveal 10.0f0 0.0f0 :duration-ms 130)))
      (engine-mark-dirty eng))))

(defun customizer-zone-rows (zone)
  "Keep the legacy expansion editable in its own stable order. Explicit
widget placements use the unified zone ordering, including multi-zone items."
  (let* ((specs (setting-value (ecase zone (:front-panel :front-panel-widgets)
                                          (:top-strip :top-bar-widgets))))
         (shown (generix.bar-widgets:list-bar-widgets zone))
         (legacy (when (find :legacy-items specs)
                   (loop for item in (list-bar-items :bar zone)
                         for id = (generix.bar-widgets:bar-widget-id item)
                         when (and (eq item (generix.bar-widgets:find-bar-widget id))
                                   (not (find id specs :test #'equal))
                                   (not (find (vector :hidden id) specs :test #'equalp)))
                           collect item)))
         (others (remove-if-not
                  (lambda (w) (member (generix.bar-widgets:bar-widget-zones w) (list :both zone)))
                  (generix.bar-widgets:list-bar-widgets))))
    (cons
     (make-instance 'generix.ui:ui-label :label (if (eq zone :front-panel) "Front Panel" "Top Strip"))
     (append
      (loop for (item . tail) on legacy
            collect (generix.front-panel::customizer-row item (eq item (first legacy)) (null tail)))
      (loop for item in (append shown (set-difference others shown))
            unless (member item legacy)
              collect (let ((id (generix.bar-widgets:bar-widget-id item))
                            (enabled (member item shown)))
                        (generix.front-panel::customizer-row
                         item (or (not enabled) (eq item (first shown)))
                         (or (not enabled) (null (cdr enabled)))
                         :name id :enabled (not (null enabled)) :label (string id)
                         :move (lambda (dir) (generix.bar-widgets:move-bar-widget zone id (if (eq dir :left) -1 1)))
                         :toggle (lambda (on) (unless (eq on (not (null enabled)))
                                                (generix.bar-widgets:toggle-bar-widget zone id))))))))))

(defun session-customizer-rows ()
  (append (customizer-zone-rows :front-panel) (customizer-zone-rows :top-strip)))

(setf generix.front-panel::*widget-customizer-rows* 'session-customizer-rows)

(defun attach-session-bars (session)
  ;; Own input routing here so lock screens and modal menus get first refusal.
  ;; Register the panel before its first paint (standalone panels attach lazily).
  (let ((panel (session-front-panel session)))
    (setf (generix.front-panel::panel-session panel) session
          (generix.front-panel::widget-engine panel) (session-engine session)
          (gethash panel generix.front-panel::*bar-panels*) t
          (gethash (session-backend session) generix.front-panel::*backend-panels*) panel)))

(defun detach-session-bars (session)
  (let ((panel (session-front-panel session)))
    (when panel
      (remhash panel generix.front-panel::*bar-panels*)
      (remhash (session-backend session) generix.front-panel::*backend-panels*)
      (setf (generix.front-panel::panel-session panel) nil))))

(defun free-desktop-menu-canvas (session)
  (when (session-menu-canvas session)
    (destroy-rgba-canvas (session-menu-canvas session))
    (backend-destroy-texture (session-backend session) (session-menu-texture session))
    (setf (session-menu-canvas session) nil (session-menu-texture session) +hal-handle-null+)))

(defun sync-desktop-menu (session &optional force)
  (let ((menu (session-desktop-menu session)) (eng (session-engine session)))
    (cond
      ((generix.desktop-menu:desktop-menu-open-p menu)
       (when (or force (generix.desktop-menu:desktop-menu-dirty-p menu))
         (multiple-value-bind (x y w h) (generix.desktop-menu:desktop-menu-bounds menu)
           (let ((backend (session-backend session))
                 (sfp (%output-scale-fp-at eng x y)))
             (multiple-value-bind (canvas tex recreated-p)
                 (ensure-overlay-surface backend
                                         (session-menu-canvas session)
                                         (session-menu-texture session)
                                         w h sfp t t)
               (when recreated-p
                 (setf (session-menu-canvas session) canvas
                       (session-menu-texture session) tex))
               (generix.desktop-menu:desktop-menu-render menu canvas (active-theme))
               (upload-overlay-surface backend tex canvas)
               (let ((r (engine-overlay-rect eng)))
                 (setf (aref r 0) (float x 1f0) (aref r 1) (float y 1f0)
                       (aref r 2) (float w 1f0) (aref r 3) (float h 1f0)))
               (setf (engine-overlay-texture eng) tex
                     (getf (engine-ext eng) :switcher) t)
               (engine-mark-dirty eng))))))
      ((and (plusp (session-menu-texture session)) (= (engine-overlay-texture eng) (session-menu-texture session)))
       (setf (engine-overlay-texture eng) +hal-handle-null+ (getf (engine-ext eng) :switcher) nil)
       (engine-mark-dirty eng)))))

(defun close-desktop-menu (session)
  (when (generix.desktop-menu:desktop-menu-close (session-desktop-menu session))
    (sync-desktop-menu session)
    (sync-input-grab session)))

(defun free-presentation-menu-canvas (session)
  (when (session-presentation-menu-canvas session)
    (destroy-rgba-canvas (session-presentation-menu-canvas session))
    (backend-destroy-texture (session-backend session) (session-presentation-menu-texture session))
    (setf (session-presentation-menu-canvas session) nil
          (session-presentation-menu-texture session) +hal-handle-null+)))

(defun sync-presentation-menu (session &optional force)
  "Render or clear the compositor overlay surface for the Presentation Action Menu (0 B when closed)."
  (let ((menu (session-presentation-menu session))
        (eng (session-engine session)))
    (cond
      ((generix.presentation-menu:presentation-menu-open-p menu)
       (when (or force (generix.presentation-menu:presentation-menu-dirty-p menu))
         (multiple-value-bind (x y w h) (generix.presentation-menu:presentation-menu-bounds menu)
           (let ((backend (session-backend session))
                 (sfp (%output-scale-fp-at eng x y)))
             (multiple-value-bind (canvas tex recreated-p)
                 (ensure-overlay-surface backend
                                         (session-presentation-menu-canvas session)
                                         (session-presentation-menu-texture session)
                                         w h sfp t t)
               (when recreated-p
                 (setf (session-presentation-menu-canvas session) canvas
                       (session-presentation-menu-texture session) tex))
               (generix.presentation-menu:presentation-menu-render menu canvas (active-theme))
               (upload-overlay-surface backend tex canvas)
               (let ((r (engine-overlay-rect eng)))
                 (setf (aref r 0) (float x 1f0) (aref r 1) (float y 1f0)
                       (aref r 2) (float w 1f0) (aref r 3) (float h 1f0)))
               (setf (engine-overlay-texture eng) tex
                     (getf (engine-ext eng) :switcher) t)
               (engine-mark-dirty eng))))))
      ((and (plusp (session-presentation-menu-texture session))
            (= (engine-overlay-texture eng) (session-presentation-menu-texture session)))
       (setf (engine-overlay-texture eng) +hal-handle-null+
             (getf (engine-ext eng) :switcher) nil)
       (engine-mark-dirty eng)))))

(defun close-presentation-menu (session)
  "Close SESSION's Presentation Action Menu overlay if open and reconcile input grabs."
  (when (generix.presentation-menu:presentation-menu-close (session-presentation-menu session))
    (sync-presentation-menu session)
    (sync-input-grab session)
    t))

(defun open-presentation-menu (session x y object ptype &key label validate shelf-entry actions)
  "Open the compositor Presentation Action Menu at screen (X, Y) for live CLOS OBJECT of type PTYPE.
Pass ACTIONS to supply explicit menu items. VALIDATE runs before dispatch."
  (let* ((engine (session-engine session))
         (output (or (find-if (lambda (o)
                                (and (<= (output-entry-x o) x)
                                     (< x (+ (output-entry-x o) (output-entry-width o)))
                                     (<= (output-entry-y o) y)
                                     (< y (+ (output-entry-y o) (output-entry-height o)))))
                              (engine-list-outputs engine))
                     (engine-panel-output engine))))
    (when (and output (not (engine-locked-p engine)) (not (quit-confirmation-p session)))
      (close-desktop-menu session)
      (close-keymap-overlay session)
      (when (session-front-panel session)
        (front-panel-close-drawers (session-front-panel session)))
      (%disarm-key-repeat session)
      (generix.presentation-menu:presentation-menu-open-at
       (session-presentation-menu session) x y object ptype
       :validate validate :actions actions
       :label label
       :screen-w (output-entry-width output)
       :screen-h (output-entry-height output)
       :screen-x (output-entry-x output)
       :screen-y (output-entry-y output)
       :on-inspect (lambda (obj pt lbl)
                     ;; Keep a text preview tied to its Shelf row. Removing
                     ;; the row must also forget the preview, including on lock.
                     (if (and shelf-entry (stringp obj))
                         (let* ((*active-session* session)
                                (win (invoke-command 'open-inspector nil)))
                           (when win
                             (generix.apps::select-shelf-entry (native-window-app win) shelf-entry)))
                         (%presentation-action session obj pt lbl :inspect)))
       :on-splice (lambda (obj pt lbl)
                    (%presentation-action session obj pt lbl :splice))
       :on-copy (lambda (text obj pt lbl)
                  (declare (ignore pt lbl))
                  ;; Keep typed items once, without a second lossy text row.
                  (when (copy-clipboard-text (session-backend session) text
                                             :history (when (stringp obj) :native))
                    (generix.shelf:record-use obj session))
                  (let ((fp (session-front-panel session)))
                    (when fp
                      (front-panel-set-mouse-doc fp (format nil "Copied: ~A" (truncate-text text 48))
                                                 nil nil nil nil)
                      (%invalidate-mouse-doc-cache session))))
       :on-stage (lambda (obj pt lbl)
                   (declare (ignore pt))
                   (let* ((pkg (find-package :generix.agentic))
                          (sym (and pkg (find-symbol "STAGE-FOR-AGENT" pkg))))
                     (when (and sym (fboundp sym))
                       (funcall (fdefinition sym) obj)
                       (let ((fp (session-front-panel session)))
                         (when fp
                           (front-panel-set-mouse-doc fp (format nil "Staged for Agent: ~A" (truncate-text (or lbl "") 42))
                                                      nil nil nil nil)
                           (%invalidate-mouse-doc-cache session)))))))
      (sync-input-grab session)
      (sync-presentation-menu session t)
      (session-presentation-menu session))))

(defun free-keymap-overlay-canvas (session)
  (when (session-keymap-overlay-canvas session)
    (destroy-rgba-canvas (session-keymap-overlay-canvas session))
    (backend-destroy-texture (session-backend session) (session-keymap-overlay-texture session))
    (setf (session-keymap-overlay-canvas session) nil
          (session-keymap-overlay-texture session) +hal-handle-null+)))

(defun sync-keymap-overlay (session &optional force)
  "Render or clear the compositor overlay surface for the Super+/ Keymap Cheat-Sheet (0 B when closed)."
  (let ((ov (session-keymap-overlay session))
        (eng (session-engine session)))
    (cond
      ((generix.keymap-overlay:keymap-overlay-open-p ov)
       (when (or force (generix.keymap-overlay:keymap-overlay-dirty-p ov))
         (multiple-value-bind (x y w h) (generix.keymap-overlay:keymap-overlay-bounds ov)
           (let ((backend (session-backend session))
                 (sfp (%output-scale-fp-at eng x y)))
             (multiple-value-bind (canvas tex recreated-p)
                 (ensure-overlay-surface backend
                                         (session-keymap-overlay-canvas session)
                                         (session-keymap-overlay-texture session)
                                         w h sfp t t)
               (when recreated-p
                 (setf (session-keymap-overlay-canvas session) canvas
                       (session-keymap-overlay-texture session) tex))
               (generix.keymap-overlay:keymap-overlay-render ov canvas (active-theme))
               (upload-overlay-surface backend tex canvas)
               (let ((r (engine-overlay-rect eng)))
                 (setf (aref r 0) (float x 1f0) (aref r 1) (float y 1f0)
                       (aref r 2) (float w 1f0) (aref r 3) (float h 1f0)))
               (setf (engine-overlay-texture eng) tex
                     (getf (engine-ext eng) :switcher) t)
               (engine-mark-dirty eng))))))
      ((and (plusp (session-keymap-overlay-texture session))
            (= (engine-overlay-texture eng) (session-keymap-overlay-texture session)))
       (setf (engine-overlay-texture eng) +hal-handle-null+
             (getf (engine-ext eng) :switcher) nil)
       (engine-mark-dirty eng)))))

(defun close-keymap-overlay (session)
  "Close SESSION's Super+/ Contextual Keymap Cheat-Sheet overlay if open."
  (when (generix.keymap-overlay:keymap-overlay-close (session-keymap-overlay session))
    (sync-keymap-overlay session)
    (sync-input-grab session)
    t))

(defun open-keymap-overlay (&optional (session *active-session*))
  "Open SESSION's Contextual Keymap Cheat-Sheet overlay (Super+/) live-reading active window and global keymaps."
  (when session
    (let* ((eng (session-engine session))
           (out (or (engine-find-output eng (engine-focused-output-id eng))
                    (engine-panel-output eng))))
      (when (and out (not (engine-locked-p eng)) (not (quit-confirmation-p session)))
        (close-desktop-menu session)
        (close-presentation-menu session)
        (generix.palette:meta-run-cancel-target-pick eng)
        (let ((mr (generix.palette:meta-run-window)))
          (when mr (generix.palette:meta-run-close-if-open (native-window-app mr))))
        (when (session-front-panel session)
          (front-panel-close-drawers (session-front-panel session)))
        (%disarm-key-repeat session)
        (generix.keymap-overlay:keymap-overlay-open
         (session-keymap-overlay session)
         :focused-entry (focused-entry eng)
         :screen-w (output-entry-width out)
         :screen-h (output-entry-height out)
         :screen-x (output-entry-x out)
         :screen-y (output-entry-y out)
         :global-keymap *global-keymap*)
        (sync-input-grab session)
        (sync-keymap-overlay session t)
        (session-keymap-overlay session)))))

(defun open-desktop-menu (session x y &optional panel-top)
  (let* ((engine (session-engine session))
         (output (find-if (lambda (o)
                            (and (<= (output-entry-x o) x) (< x (+ (output-entry-x o) (output-entry-width o)))
                                 (<= (output-entry-y o) y) (< y (+ (output-entry-y o) (output-entry-height o)))))
                          (engine-list-outputs engine))))
    (when (and output (not (engine-locked-p engine)) (not (quit-confirmation-p session)))
      (close-presentation-menu session)
      (close-keymap-overlay session)
      (front-panel-close-drawers (session-front-panel session))
      (%disarm-key-repeat session)
      (generix.desktop-menu:desktop-menu-open-at (session-desktop-menu session) x y
        (output-entry-width output) (if panel-top (max 1 (- panel-top (output-entry-y output)))
                                       (output-entry-height output))
        :screen-x (output-entry-x output) :screen-y (output-entry-y output) :engine engine)
      (sync-input-grab session)
      (sync-desktop-menu session))))

(defun open-panel-desktop-menu (session x y)
  (open-desktop-menu session x y (floor (aref (engine-front-panel-rect (session-engine session)) 1))))

(setf generix.bar-widgets:*desktop-menu-trigger-fn* 'open-panel-desktop-menu)

(defun draw-switcher (session)
  (let* ((eng (session-engine session))
         (ids (switcher-ids session)) (selected (switcher-index session))
         (rows (min 6 (length ids))) (start (max 0 (- (1+ selected) rows)))
         (w (min 440 (engine-output-width eng))) (h (+ 10 (* 28 rows)))
         (theme (active-theme)))
    (paint-workspace-popup session w h (floor (- (engine-output-width eng) w) 2)
                           (floor (- (engine-output-height eng) h) 2)
     (lambda (canvas)
       (let ((chrome (theme-chrome-ramp theme))
             (litho-p (litho-theme-p theme)))
         (if litho-p
             (progn
               (canvas-fill-rect canvas 0 0 w h (theme-surface-2 theme))
               (canvas-stroke-rect canvas 0 0 w h 2 (theme-hairline theme)))
             (theme-paint-bevel canvas 0 0 w h (bevel-ramp-base chrome)
                                (bevel-ramp-hi chrome) (bevel-ramp-lo chrome) :bevel 2))
         (loop for id in (nthcdr start ids) for i from start for row below rows
               for entry = (generix.tier1::%find-surface-entry eng id)
               for active-p = (= i selected)
               for ramp = (if active-p (theme-active-ramp theme) chrome)
               for y = (+ 5 (* 28 row)) when entry do
                 (if litho-p
                     (progn
                       (when active-p
                         (canvas-fill-rect canvas 5 y (- w 10) 26 (theme-active-base theme))
                         (canvas-fill-rect canvas 5 y 3 26 (theme-signal-accent theme)))
                       (when (and (not active-p) (< row (1- rows)))
                         (canvas-fill-rect canvas 5 (+ y 26) (- w 10) 1 (theme-rule-muted theme)))
                       (with-canvas-clip (canvas 11 y (max 0 (- w 18)) 26)
                         (canvas-draw-text canvas
                                           (format nil "~A   ~A" (surface-entry-activity entry) (surface-entry-title entry))
                                           13 (+ y 5) (bevel-ramp-fg ramp)
                                           :font (if active-p :ui-bold :ui))))
                     (progn
                       (theme-paint-bevel canvas 5 y (- w 10) 26 (bevel-ramp-base ramp)
                                          (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                          :bevel 2
                                          :accent-top-rgba (when active-p
                                                             (theme-jewel-color (surface-entry-activity entry) theme)))
                       (canvas-draw-text canvas (format nil "~A   ~A" (surface-entry-activity entry) (surface-entry-title entry))
                                         11 (+ y 4) (bevel-ramp-fg ramp))))))))))

(defun draw-quit-confirmation (session)
  (let* ((eng (session-engine session))
         (out (or (engine-find-output eng (engine-focused-output-id eng)) (engine-panel-output eng)))
         (ow (if out (output-entry-width out) (engine-output-width eng)))
         (oh (if out (output-entry-height out) (engine-output-height eng)))
         (w (min ow 300)) (h 92)
         (th (active-theme))
         (r (theme-chrome-ramp th))
         (litho-p (litho-theme-p th)))
    (paint-workspace-popup
     session w h (+ (if out (output-entry-x out) 0) (floor (- ow w) 2))
     (+ (if out (output-entry-y out) 0) (max 0 (floor (- oh h) 2)))
     (lambda (canvas)
       (if litho-p
           (let ((ar (theme-active-ramp th)))
             (canvas-fill-rect canvas 0 0 w h (theme-surface-2 th))
             (canvas-stroke-rect canvas 0 0 w h 2 (theme-hairline th))
             (canvas-fill-rect canvas 2 38 (max 0 (- w 4)) 1 (theme-rule-muted th))
             (canvas-draw-text canvas "Quit Generix session?" 14 14 (bevel-ramp-fg r) :font :ui-bold)
             (loop for label in '("YES, EXIT" "CANCEL") for i from 0
                   for x = (+ 8 (* i (floor w 2)))
                   for bw = (- (floor w 2) 16)
                   for primary-p = (zerop i) do
                     (canvas-fill-rect canvas x 48 bw 32
                                       (if primary-p (theme-active-base th) (theme-surface-0 th)))
                     (canvas-stroke-rect canvas x 48 bw 32 1 (theme-hairline th))
                     (when primary-p
                       (canvas-fill-rect canvas x 48 3 32 (theme-signal-accent th)))
                     (canvas-draw-text canvas label (+ x 10) 56
                                       (if primary-p (bevel-ramp-fg ar) (bevel-ramp-fg r))
                                       :font (if primary-p :ui-bold :ui))))
           (flet ((bevel (x y width height &optional accent)
                    (theme-paint-bevel canvas x y width height
                                       (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                       :bevel 2 :accent-top-rgba accent)))
             (bevel 0 0 w h)
             (canvas-draw-text canvas "Quit Generix session?" 14 14 (bevel-ramp-fg r) :font :ui-bold)
             (loop for label in '("YES, EXIT" "CANCEL") for i from 0
                   for x = (+ 8 (* i (floor w 2))) do
                     (bevel x 48 (- (floor w 2) 16) 32
                            (when (zerop i) (theme-semantic-fg th :err :surface :chrome)))
                     (canvas-draw-text canvas label (+ x 8) 55
                                       (if (zerop i)
                                           (theme-semantic-fg th :err :surface :chrome)
                                           (bevel-ramp-fg r))
                                       :font (if (zerop i) :ui-bold :ui)))))))))

(defun dismiss-quit-confirmation (session)
  (let ((eng (session-engine session)))
    (setf (quit-confirmation-p session) nil
          (engine-overlay-texture eng) +hal-handle-null+ (getf (engine-ext eng) :switcher) nil)
    (let ((rect (shiftf (saved-hud-rect session) nil)))
      (when rect
        (paint-workspace-popup
         session (round (aref rect 2)) (round (aref rect 3)) (aref rect 0) (aref rect 1)
         (lambda (canvas)
           (render-genera-hud canvas eng :display-name (session-display-name session) :hud (session-hud session))))
        (setf (getf (engine-ext eng) :switcher) nil)))
    (engine-mark-dirty eng)
    (sync-input-grab session)))

(defun %resize-extra-strips (session enabled)
  "Reconcile secondary strip textures and widget trees by HAL output handle."
  (let* ((backend (session-backend session)) (engine (session-engine session))
         (fp (session-front-panel session)) (old (fp::extra-strips fp))
         (next nil) (quads nil))
    (when (and enabled (eq :all (setting-value :top-bar-outputs)))
      (dolist (output (engine-list-outputs engine))
        (unless (eq output (engine-panel-output engine))
          (let* ((id (output-entry-id output))
                 (strip (or (find id old :key #'fp::extra-strip-output-id)
                            (fp::make-extra-strip :output-id id)))
                 (r (fp::extra-strip-rect strip))
                 (w (max 1 (output-entry-width output))))
            (multiple-value-bind (canvas texture)
                (ensure-overlay-surface backend (fp::extra-strip-canvas strip) (fp::extra-strip-texture strip)
                                        w 24 (%output-clamped-scale-fp output) t)
              (setf (fp::extra-strip-canvas strip) canvas (fp::extra-strip-texture strip) texture
                    (fp::extra-strip-cache strip) nil (fp::extra-strip-boxes strip) nil
                    (aref r 0) (float (output-entry-x output) 1f0)
                    (aref r 1) (float (output-entry-y output) 1f0)
                    (aref r 2) (float w 1f0) (aref r 3) 24f0)
              (push strip next)
              (push (list id texture r) quads))))))
    (dolist (strip old)
      (unless (member strip next)
        (fp::forget-strip-mounts fp strip)
        (backend-destroy-texture backend (fp::extra-strip-texture strip))
        (destroy-rgba-canvas (fp::extra-strip-canvas strip))))
    (setf (fp::extra-strips fp) next (getf (engine-ext engine) :extra-top-quads) quads)))

(defun %cadrlet-surface-p (entry app-id)
  "Return T when active surface ENTRY matches CADRLET APP-ID (case-insensitive, 0 B GC)."
  (declare (optimize (speed 3) (safety 1)))
  (let ((aid (and entry (surface-entry-app-id entry))))
    (and (stringp aid)
         (stringp app-id)
         (plusp (length app-id))
         (= (length aid) (length app-id))
         (string-equal aid app-id))))

(defun %minimal-cadrlet-solo-p (session eng)
  "True when Wayland --minimal mode should hide Generix bars: either cadrlet is fullscreen,
or cadrlet is the sole visible window on Activity 1 (0 B GC).
In Pure KMS Minimal (no Wayland display), always returns NIL so the slim 24px monochrome
top bar stays visible (true edge-to-edge fullscreen still covers it in Tier 1)."
  (declare (optimize (speed 3) (safety 1)))
  (when (session-pure-kms-p session)
    (return-from %minimal-cadrlet-solo-p nil))
  (let* ((app-id (session-cadrlet-app-id session))
         (fs-id (engine-fullscreen-surface-id eng))
         (act (engine-active-activity eng))
         (home-act (first (engine-activities eng)))
         (n (engine-surface-count eng))
         (vis-count 0)
         (cadrlet-vis-p nil))
    (declare (type fixnum n vis-count))
    (dotimes (i n)
      (let ((e (engine-surface-at eng i)))
        (when (and (surface-entry-active-p e)
                   (not (surface-parked-p e)))
          (when (and (/= fs-id +hal-handle-null+)
                     (= (surface-entry-id e) fs-id)
                     (%cadrlet-surface-p e app-id))
            (return-from %minimal-cadrlet-solo-p t))
          (when (eq (surface-entry-activity e) act)
            (incf vis-count)
            (when (%cadrlet-surface-p e app-id)
              (setf cadrlet-vis-p t))))))
    (and (eq act home-act)
         (= vis-count 1)
         cadrlet-vis-p)))

(defun %sync-minimal-top-bar (session)
  "Conditionally show or hide the slim 24px Generix top strip in --minimal mode.
Hidden (zero canvases/polling) when cadrlet is solo/fullscreen on Activity 1;
shown when viewing foreign Activities or tiled companion windows (0 B GC steady state)."
  (let* ((eng (session-engine session))
         (want-top-p (not (%minimal-cadrlet-solo-p session eng))))
    (unless (eq want-top-p (%session-minimal-top-strip-visible-p session))
      (setf (%session-minimal-top-strip-visible-p session) want-top-p)
      (%resize-top-bar session (engine-output-width eng))
      (engine-reconfigure-surfaces eng)
      (engine-mark-dirty eng)
      t)))

(defun %resize-top-bar (session new-w)
  (let* ((backend (session-backend session))
         (eng (session-engine session))
         (output (engine-panel-output eng))
         (w (max 1 (if output (output-entry-width output) new-w)))
         (bar-h 24)
         (sfp (%output-clamped-scale-fp output))
         (show-top-p (if (session-minimal-p session)
                         (%session-minimal-top-strip-visible-p session)
                         (eq (setting-value :chrome-mode) :front-panel+top-strip))))
    (when (session-front-panel session)
      (let ((fp (session-front-panel session)))
        (setf (fp::top-cache fp) nil (fp::top-widget-boxes fp) nil
              *top-bar-hit-boxes* nil)
        (unless show-top-p (fp::forget-strip-mounts fp nil))
        (%resize-extra-strips session (and show-top-p (not (session-minimal-p session))))))
    (cond
      ((and (session-minimal-p session) (not show-top-p))
       (setf (engine-top-bar-texture eng) +hal-handle-null+
             (session-top-bar-dirty-p session) nil))
      (t
       (multiple-value-bind (bar-canvas bar-tex recreated-p)
           (ensure-overlay-surface backend
                                   (session-top-bar-canvas session)
                                   (session-top-bar-tex session)
                                   w bar-h sfp t)
         (when recreated-p
           (setf (session-top-bar-canvas session) bar-canvas
                 (session-top-bar-tex session) bar-tex))
         (setf (engine-top-bar-texture eng) (if show-top-p bar-tex +hal-handle-null+)
               (session-top-bar-dirty-p session) t)
         (let ((r (engine-top-bar-rect eng)))
           (setf (aref r 0) (if output (float (output-entry-x output) 1f0) 0f0)
                 (aref r 1) (if output (float (output-entry-y output) 1f0) 0f0)
                 (aref r 2) (float w 1.0f0)
                 (aref r 3) (float bar-h 1.0f0))))))))

(defun %sync-chrome-mode (session)
  "Update top strips and work areas for the live chrome settings."
  (let ((eng (session-engine session)))
    (%resize-top-bar session (engine-output-width eng))
    (engine-reconfigure-surfaces eng)
    (%mark-all-native-dirty session)))

(defun paint-session-strip (session strip)
  "Paint one strip. Preserve canvas-local protocol boxes and return global presentation boxes."
  (let* ((fp (session-front-panel session))
         (fp::*extra-strip* strip)
         (fp::*compose-top-widgets* #'generix.bar-widgets:render-top-bar-widgets)
         (*top-bar-hit-boxes* nil)
         (r (fp::strip-rect (session-engine session)))
         (dx (round (aref r 0))) (dy (round (aref r 1)))
         (strip-tex (if strip (fp::extra-strip-texture strip) (session-top-bar-tex session)))
         (strip-canvas (if strip (fp::extra-strip-canvas strip) (session-top-bar-canvas session))))
    (when (and strip-canvas (generix.canvas::%canvas-gpu-dl strip-canvas))
      (fp::paint-top-items strip-canvas fp (list-bar-items :bar :top-strip :enabled-only t)))
    (upload-overlay-surface (session-backend session) strip-tex strip-canvas)
    (dolist (box *top-bar-hit-boxes*)
      (incf (presentation-box-x box) dx) (incf (presentation-box-y box) dy))
    (dolist (m (fp::panel-mounts fp))
      (when (fp::same-bar-p m :top-strip)
        (incf (fp::mount-x m) dx) (incf (fp::mount-y m) dy)))
    *top-bar-hit-boxes*))

(defun %active-activity-empty-p (eng)
  "True when the active Activity has zero visible windows (0 B GC)."
  (let ((act (engine-active-activity eng)))
    (dotimes (i (engine-surface-count eng) t)
      (let ((e (engine-surface-at eng i)))
        (when (and (surface-entry-active-p e)
                   (eq (surface-entry-activity e) act))
          (return nil))))))

(defun %etch-empty-desktop-crest (canvas theme)
  "Render a subtle etched LILAC crest + 3 shortcut hints onto the cached empty-desktop backdrop."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas)))
    (when (and (>= w 420) (>= h 260))
      (let* ((base (theme-backdrop-base theme))
             ;; Gentle lifted etched ink relative to backdrop base (high-craft subtle watermark)
             (r (min 255 (+ (ldb (byte 8 24) base) 58)))
             (g (min 255 (+ (ldb (byte 8 16) base) 56)))
             (b (min 255 (+ (ldb (byte 8 8) base) 66)))
             (title-ink (logior (ash r 24) (ash g 16) (ash b 8) #xFF))
             (hint-ink (logior (ash (max 0 (- r 14)) 24)
                               (ash (max 0 (- g 14)) 16)
                               (ash (max 0 (- b 12)) 8) #xFF))
             (cx (floor w 2))
             (cy (max 96 (floor (- h 104) 2)))
             (icon-size 48)
             (title "L I L A C  ·  G E N E R I X")
             (hints "Super+Space Meta-Run  ·  Super+e Workbench  ·  Right-Click Menu")
             (tw (measure-text title :font :ui-bold))
             (hw (measure-text hints :font :mono-small)))
        (let ((icon (generix.icons:find-icon :lambda)))
          (when icon
            (generix.icons:canvas-draw-icon canvas icon
                                            (- cx (floor icon-size 2))
                                            (- cy 44)
                                            :size icon-size :alpha 145)))
        (canvas-draw-text canvas title (- cx (floor tw 2)) (+ cy 14) title-ink :font :ui-bold)
        (canvas-draw-text canvas hints (- cx (floor hw 2)) (+ cy 36) hint-ink :font :mono-small)))))

(declaim (inline %find-output-backing %first-active-output))

(defun %find-output-backing (backings oid)
  (declare (type list backings)
           (type (unsigned-byte 64) oid)
           (optimize (speed 3) (safety 1)))
  (dolist (ob backings nil)
    (when (= (ob-output-id (the output-backing ob)) oid)
      (return ob))))

(defun %first-active-output (eng)
  (declare (type tier1-engine eng) (optimize (speed 3) (safety 1)))
  (let ((outputs (engine-outputs eng))
        (n (engine-output-count eng)))
    (declare (type simple-vector outputs) (type fixnum n))
    (dotimes (i n nil)
      (let ((o (the output-entry (svref outputs i))))
        (when (output-entry-active-p o)
          (return o))))))

(defun %reap-unseen-backings (backend backings)
  "Destroy and remove every OUTPUT-BACKING in BACKINGS whose SEEN-P is NIL.
Returns (VALUES KEPT REAPED-P)."
  (let ((kept nil)
        (reaped-p nil))
    (dolist (ob backings)
      (if (ob-seen-p ob)
          (push ob kept)
          (progn
            (%free-output-backing backend ob)
            (setf reaped-p t))))
    (values (nreverse kept) reaped-p)))

;;; ---------------------------------------------------------------------------
;;; Live Desktop Procedural Shader Backdrop Pipeline (Tier 0 GPU / EGL / CPU)
;;; ---------------------------------------------------------------------------

(defvar *shader-backdrop-backend* :auto
  "Execution backend policy for live desktop shader backdrops: :AUTO (Tier 0 GPU -> EGL -> CPU), :HAL, :EGL, or :CPU.")

(defvar *shader-backdrop-animate-p* t
  "When T, animated desktop backdrop shaders tick at ~30 Hz; when NIL, animated backdrops pause at 0 B idle.")

(defparameter *backdrop-shader-cycle-list*
  '(nil :litho-archival :motif-woven-sheen :aurora-wave :cadr-blueprint)
  "Ordered desktop backdrop shader presets cycled by CYCLE-BACKDROP-SHADER.")

(defun %release-session-shader-caches (session)
  "Destroy all cached Tier 0 GPU shader handles and standalone EGL shader programs owned by SESSION."
  (when session
    (let ((backend (session-backend session))
          (hal-cache (%session-hal-shader-cache session))
          (egl-cache (%session-egl-shader-cache session)))
      (when (hash-table-p hal-cache)
        (maphash (lambda (k entry)
                   (declare (ignore k))
                   (let ((h (and (consp entry) (fourth entry))))
                     (when (and backend (integerp h) (plusp h))
                       (ignore-errors (gx.shader-hal:hal-shader-destroy backend h)))))
                 hal-cache)
        (clrhash hal-cache)
        (setf (%session-hal-shader-cache session) nil))
      (when (hash-table-p egl-cache)
        (maphash (lambda (k entry)
                   (declare (ignore k))
                   (let ((pid (and (consp entry) (fourth entry))))
                     (when (and (integerp pid) (plusp pid))
                       (ignore-errors (gx.shader-hal:egl-shader-destroy-program pid)))))
                 egl-cache)
        (clrhash egl-cache)
        (setf (%session-egl-shader-cache session) nil))
      (setf (%session-backdrop-uniform-key session) nil
            (%session-backdrop-uniform-cpu session) nil
            (%session-backdrop-uniform-gpu session) nil)))
  (values))

(defun %shader-resolve-precision (glsl-version)
  "Resolve :SHADER-PRECISION setting (:auto | :mediump | :highp) for GLSL-VERSION."
  (let ((pref (setting-value :shader-precision)))
    (case pref
      (:mediump :mediump)
      (:highp   :highp)
      (otherwise
       (if (or (eq glsl-version :es100)
               #+arm64 t #-arm64 nil)
           :mediump
           :highp)))))

(defun %backdrop-render-scale ()
  "Return the active :BACKDROP-SHADER-SCALE as a clamped single-float in [0.25, 1.0] (0 B when already single-float)."
  (let ((raw (setting-value :backdrop-shader-scale)))
    (cond
      ((typep raw 'single-float)
       (if (< raw 0.25f0) 0.25f0 (if (> raw 1.0f0) 1.0f0 raw)))
      ((realp raw)
       (max 0.25f0 (min 1.0f0 (float raw 1.0f0))))
      (t 1.0f0))))

(defun %shader-build-backdrop-uniforms (sh theme)
  "Build theme-synced uniform bindings for shader SH on THEME.
Returns (VALUES CPU-ALIST GPU-UNIFORM-VECTOR)."
  (let* ((surface (if (eq (gx.shader:shader-kind sh) :finish) :chrome :backdrop))
         (theme-alist (gx.shader:shader-theme-uniforms theme :surface surface))
         (cpu-alist nil)
         (gpu-list nil))
    (dolist (spec (gx.shader:shader-uniform-specs sh))
      (let* ((uname (gx.shader:shader-uniform-name spec))
             (gname (gx.shader:shader-uniform-glsl-name spec))
             (utype (gx.shader:shader-uniform-type spec))
             (tpair (assoc uname theme-alist :test #'eq))
             (val (if tpair (cdr tpair) (gx.shader:shader-uniform-default spec))))
        (push (cons uname val) cpu-alist)
        (push (list gname utype val) gpu-list)))
    (values (nreverse cpu-alist) (coerce (nreverse gpu-list) 'simple-vector))))

(defun %session-backdrop-uniforms (session sh theme tgen)
  "Retrieve or rebuild cached backdrop uniforms for (SH, REV, TGEN) with 0 B allocation on animated frames."
  (let* ((name (gx.shader:shader-name sh))
         (rev (gx.shader:shader-revision sh))
         (key (%session-backdrop-uniform-key session)))
    (if (and (consp key)
             (eq (first key) name)
             (= (the fixnum (second key)) (the fixnum rev))
             (= (the fixnum (third key)) (the fixnum tgen)))
        (values (%session-backdrop-uniform-cpu session)
                (%session-backdrop-uniform-gpu session))
        (multiple-value-bind (cpu-alist gpu-vec) (%shader-build-backdrop-uniforms sh theme)
          (setf (%session-backdrop-uniform-key session) (list name rev tgen)
                (%session-backdrop-uniform-cpu session) cpu-alist
                (%session-backdrop-uniform-gpu session) gpu-vec)
          (values cpu-alist gpu-vec)))))

(defun %session-get-hal-shader (session backend sh)
  "Compile or retrieve the cached Tier 0 GPU shader handle for SH on SESSION,
auto-selecting GLSL ES 3.00 vs ES 1.00 and precision, preserving last-good on error."
  (let* ((cache (or (%session-hal-shader-cache session)
                    (setf (%session-hal-shader-cache session) (make-hash-table :test #'eq))))
         (key (gx.shader:shader-name sh))
         (rev (gx.shader:shader-revision sh))
         (ver (or (gx.shader-hal:hal-shader-glsl-version backend) :es300))
         (prec (%shader-resolve-precision ver))
         (entry (gethash key cache)))
    (if (and (consp entry)
             (= (the fixnum (first entry)) (the fixnum rev))
             (eq (second entry) ver)
             (eq (third entry) prec)
             (integerp (fourth entry)) (plusp (fourth entry)))
        (fourth entry)
        (progn
          (let ((glsl (handler-case
                          (gx.shader:shader-glsl-for sh :version ver :precision prec :premultiply t)
                        (error (e)
                          (format *error-output* "~&[generix] Tier 0 shader lowering (~S ~S) failed for ~S: ~A~%"
                                  ver prec key e)
                          nil))))
            (when glsl
              (multiple-value-bind (handle err)
                  (gx.shader-hal:hal-shader-compile backend glsl)
                (cond
                  ((and handle (plusp handle))
                   (when (and (consp entry) (integerp (fourth entry)) (plusp (fourth entry)))
                     (ignore-errors (gx.shader-hal:hal-shader-destroy backend (fourth entry))))
                   (setf (gethash key cache) (list rev ver prec handle))
                   (return-from %session-get-hal-shader handle))
                  (t
                   (format *error-output* "~&[generix] Tier 0 shader compile failed for ~S: ~A~%" key err))))))
          (and (consp entry) (integerp (fourth entry)) (plusp (fourth entry)) (fourth entry))))))

(defun %session-get-egl-shader (session sh)
  "Compile or retrieve the cached standalone EGL/GLES program handle for SH on SESSION,
auto-selecting GLSL ES 3.00 vs ES 1.00 and precision, preserving last-good on error."
  (let* ((cache (or (%session-egl-shader-cache session)
                    (setf (%session-egl-shader-cache session) (make-hash-table :test #'eq))))
         (key (gx.shader:shader-name sh))
         (rev (gx.shader:shader-revision sh))
         (ver (or (gx.shader-hal:egl-shader-glsl-version) :es300))
         (prec (%shader-resolve-precision ver))
         (entry (gethash key cache)))
    (if (and (consp entry)
             (= (the fixnum (first entry)) (the fixnum rev))
             (eq (second entry) ver)
             (eq (third entry) prec)
             (integerp (fourth entry)) (plusp (fourth entry)))
        (fourth entry)
        (progn
          (let ((glsl (handler-case
                          (gx.shader:shader-glsl-for sh :version ver :precision prec :premultiply t)
                        (error (e)
                          (format *error-output* "~&[generix] EGL shader lowering (~S ~S) failed for ~S: ~A~%"
                                  ver prec key e)
                          nil))))
            (when glsl
              (multiple-value-bind (prog-id err)
                  (gx.shader-hal:egl-shader-compile glsl)
                (cond
                  ((and prog-id (plusp prog-id))
                   (when (and (consp entry) (integerp (fourth entry)) (plusp (fourth entry)))
                     (ignore-errors (gx.shader-hal:egl-shader-destroy-program (fourth entry))))
                   (setf (gethash key cache) (list rev ver prec prog-id))
                   (return-from %session-get-egl-shader prog-id))
                  (t
                   (format *error-output* "~&[generix] EGL shader compile failed for ~S: ~A~%" key err))))))
          (and (consp entry) (integerp (fourth entry)) (plusp (fourth entry)) (fourth entry))))))

(defun %draw-output-shader (session backend ob sh rw rh scale time-sec cpu-alist gpu-vec
                            dim-changed-p &key etch-theme cpu-limit)
  "Render to an output-owned texture. Share cached programs with the desktop,
but keep the clock, uniforms, targets and software sample budget independent."
  (let ((want-hal (member *shader-backdrop-backend* '(:auto :hal)))
        (want-egl (member *shader-backdrop-backend* '(:auto :egl))))
    ;; Path 1: Tier 0 GPU-resident FBO (zero CPU pixel copy; GPU scales rw x rh -> output rect)
    (when (and want-hal (gx.shader-hal:hal-shader-supported-p backend))
      (let ((hal-prog (%session-get-hal-shader session backend sh)))
        (when hal-prog
          (when (plusp (ob-egl-target-id ob))
            (ignore-errors (gx.shader-hal:egl-shader-target-destroy (ob-egl-target-id ob)))
            (setf (ob-egl-target-id ob) 0
                  (ob-egl-target-w ob) 0
                  (ob-egl-target-h ob) 0
                  (ob-egl-pbo-prog ob) 0))
          (when (ob-canvas ob)
            (ignore-errors (destroy-rgba-canvas (ob-canvas ob)))
            (setf (ob-canvas ob) nil)
            (when (/= (ob-texture ob) +hal-handle-null+)
              (ignore-errors (backend-destroy-texture backend (ob-texture ob)))
              (setf (ob-texture ob) +hal-handle-null+))
            (setf (ob-gpu-target-p ob) nil))
          (when (or (not (ob-gpu-target-p ob))
                    (= (ob-texture ob) +hal-handle-null+)
                    dim-changed-p)
            (when (/= (ob-texture ob) +hal-handle-null+)
              (ignore-errors (backend-destroy-texture backend (ob-texture ob)))
              (setf (ob-texture ob) +hal-handle-null+))
            (let ((gpu-tex (gx.shader-hal:hal-shader-target-create backend rw rh)))
              (when (and gpu-tex (plusp gpu-tex))
                (setf (ob-texture ob) gpu-tex
                      (ob-gpu-target-p ob) t))))
          (when (and (ob-gpu-target-p ob) (/= (ob-texture ob) +hal-handle-null+))
            (if (gx.shader-hal:hal-shader-render backend hal-prog (ob-texture ob) time-sec scale gpu-vec)
                (return-from %draw-output-shader (values nil (ob-texture ob)))
                (progn
                  (ignore-errors (backend-destroy-texture backend (ob-texture ob)))
                  (setf (ob-texture ob) +hal-handle-null+
                        (ob-gpu-target-p ob) nil)))))))
    ;; Path 2 & 3: Off-heap RGBA canvas via headless EGL/GLES or pure-CL CPU fallback
    (when (ob-gpu-target-p ob)
      (when (/= (ob-texture ob) +hal-handle-null+)
        (ignore-errors (backend-destroy-texture backend (ob-texture ob)))
        (setf (ob-texture ob) +hal-handle-null+))
      (setf (ob-gpu-target-p ob) nil))
    (multiple-value-bind (cur-c btex recreated-p)
        (ensure-overlay-surface backend (ob-canvas ob) (ob-texture ob) rw rh)
      (when recreated-p
        (setf (ob-canvas ob) cur-c
              (ob-texture ob) btex))
      (let ((rendered-p nil)
            (use-async-p (and *shader-backdrop-animate-p*
                              (gx.shader:shader-animated-p sh)
                              (not dim-changed-p))))
        (when (and want-egl (gx.shader-hal:egl-shader-available-p))
          (let ((egl-prog (%session-get-egl-shader session sh)))
            (when egl-prog
              (if use-async-p
                  (gx.shader-hal:with-egl-shader-batch ()
                    (when (or (zerop (ob-egl-target-id ob))
                              (/= (ob-egl-target-w ob) rw)
                              (/= (ob-egl-target-h ob) rh))
                      (when (plusp (ob-egl-target-id ob))
                        (ignore-errors (gx.shader-hal:egl-shader-target-destroy (ob-egl-target-id ob))))
                      (let ((tid (gx.shader-hal:egl-shader-target-create rw rh :filter :linear)))
                        (setf (ob-egl-target-id ob) (if (and (integerp tid) (plusp tid)) tid 0)
                              (ob-egl-target-w ob) rw
                              (ob-egl-target-h ob) rh
                              (ob-egl-pbo-prog ob) 0)))
                    (let ((tid (ob-egl-target-id ob)))
                      (when (and (plusp tid)
                                 (gx.shader-hal:egl-shader-render-to-target
                                  egl-prog tid time-sec scale gpu-vec))
                        (let ((st (gx.shader-hal:egl-shader-readback-async-to-canvas tid cur-c)))
                          (cond
                            ((and (eq st :ready) (= (ob-egl-pbo-prog ob) egl-prog))
                             (setf rendered-p t))
                            ((or (eq st :primed) (eq st :ready))
                             (setf (ob-egl-pbo-prog ob) egl-prog
                                   rendered-p (gx.shader-hal:egl-shader-readback-to-canvas tid cur-c)))
                            (t
                             (setf (ob-egl-pbo-prog ob) 0
                                   rendered-p (gx.shader-hal:egl-shader-readback-to-canvas tid cur-c))))))))
                  (progn
                    (setf (ob-egl-pbo-prog ob) 0)
                    (setf rendered-p
                          (gx.shader-hal:egl-shader-render-to-canvas egl-prog cur-c time-sec scale gpu-vec)))))))
        (unless rendered-p
          (gx.shader:shader-render-to-canvas sh cur-c
                                             :time time-sec
                                             :uniforms cpu-alist
                                             :downsample (if cpu-limit
                                                             (ceiling (max rw rh) cpu-limit)
                                                             (if (gx.shader:shader-simd-p sh)
                                                                 (if (> rw 1280) 2 1)
                                                                 (if (> rw 640) 2 1)))))
        (when (and etch-theme (>= rw 320) (>= rh 200))
          (%etch-empty-desktop-crest cur-c etch-theme))
        (upload-overlay-surface backend btex cur-c)
        (values cur-c btex)))))

(defun %render-shader-to-output-backing (session backend ob sh th tgen pw ph sfp render-scale dim-changed-p empty-p is-primary)
  "Render procedural shader SH into output-backing OB via Tier 0 GPU FBO, standalone EGL/GLES,
or pure-CL CPU fallback according to *SHADER-BACKDROP-BACKEND* and RENDER-SCALE. Returns (VALUES CANVAS TEX)."
  (let* ((rscale (if (typep render-scale 'single-float) render-scale (float render-scale 1.0f0)))
         (rw (if (< rscale 0.999f0) (max 64 (round (* pw rscale))) pw))
         (rh (if (< rscale 0.999f0) (max 64 (round (* ph rscale))) ph))
         (scale (* (/ (float (if (> sfp +output-scale-fp-one+) sfp +output-scale-fp-one+) 1.0f0) 65536.0f0)
                   rscale)))
    (multiple-value-bind (cpu gpu) (%session-backdrop-uniforms session sh th tgen)
      (%draw-output-shader session backend ob sh rw rh scale (%session-backdrop-shader-time session)
                           cpu gpu dim-changed-p :etch-theme (and empty-p is-primary th)))))

(defun %backdrop-cache-current-p (session eng tgen ogen empty-p sh-name sh-rev sh-scale sh-prec)
  "True when every active output already has an up-to-date backdrop backing (0 B GC)."
  (declare (type tier1-engine eng)
           (type fixnum tgen ogen sh-rev)
           (type single-float sh-scale)
           (optimize (speed 3) (safety 1)))
  (let ((backings (%session-backdrop-outputs session)))
    (when (and backings
               (not (%session-backdrop-shader-dirty-p session))
               (= (%session-backdrop-output-gen session) ogen)
               (= (%session-backdrop-gen session) tgen)
               (eq (%session-backdrop-empty-p session) empty-p)
               (eq (%session-backdrop-shader-name session) sh-name)
               (= (%session-backdrop-shader-rev session) sh-rev)
               (= (the single-float (%session-backdrop-shader-scale session)) sh-scale)
               (eq (%session-backdrop-shader-prec session) sh-prec))
      (let ((outputs (engine-outputs eng))
            (btexs (engine-output-backdrop-textures eng))
            (n (engine-output-count eng))
            (primary-id (engine-output-id eng))
            (active-n 0))
        (declare (type simple-vector outputs)
                 (type (simple-array (unsigned-byte 64) (*)) btexs)
                 (type fixnum n active-n)
                 (type (unsigned-byte 64) primary-id))
        (dotimes (i n)
          (let ((o (the output-entry (svref outputs i))))
            (when (output-entry-active-p o)
              (incf active-n)
              (let* ((oid (output-entry-id o))
                     (ob (%find-output-backing backings oid)))
                (declare (type (unsigned-byte 64) oid))
                (unless (and ob
                             (/= (aref btexs i) +hal-handle-null+)
                             (= (ob-logical-w (the output-backing ob)) (max 64 (output-entry-width o)))
                             (= (ob-logical-h (the output-backing ob)) (max 64 (output-entry-height o)))
                             (= (ob-scale-fp (the output-backing ob)) (output-entry-scale-fp o))
                             (eq (ob-primary-p (the output-backing ob)) (= oid primary-id))
                             (eq (ob-shader-name (the output-backing ob)) sh-name)
                             (= (ob-shader-rev (the output-backing ob)) sh-rev)
                             (= (ob-shader-scale (the output-backing ob)) sh-scale))
                  (return-from %backdrop-cache-current-p nil))))))
        (and (> active-n 0)
             (= active-n (length backings)))))))

(defun %sync-backdrop (session &key force)
  "Render & cache per-output procedural BGRA or CL->GLSL shader backdrops at each output's native
physical resolution (logical size * HiDPI scale) once per output/scale/theme/shader/empty-desktop
transition (0 B GC steady state)."
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (th (active-theme)))
    (setf (engine-clear-rgba eng) (theme-backdrop-base th))
    (when (session-minimal-p session)
      (when (or (/= (engine-backdrop-texture eng) +hal-handle-null+)
                (%session-backdrop-outputs session))
        (setf (engine-backdrop-texture eng) +hal-handle-null+)
        (let ((btexs (engine-output-backdrop-textures eng)))
          (dotimes (i (length btexs))
            (setf (aref btexs i) +hal-handle-null+)))
        (when (%session-backdrop-outputs session)
          (%free-output-backing-list backend (%session-backdrop-outputs session))
          (setf (%session-backdrop-outputs session) nil
                (%session-backdrop-canvas session) nil
                (%session-backdrop-tex session) +hal-handle-null+))
        (engine-mark-dirty eng)
        (return-from %sync-backdrop t))
      (return-from %sync-backdrop nil))
    (let* ((tgen (theme-generation))
           (ogen (engine-output-generation eng))
           (empty-p (%active-activity-empty-p eng))
           (raw-sh-name (setting-value :backdrop-shader))
           (sh (and raw-sh-name (gx.shader:find-shader raw-sh-name)))
           (sh-name (and sh (gx.shader:shader-name sh)))
           (sh-rev (if sh (the fixnum (gx.shader:shader-revision sh)) -1))
           (sh-scale (if sh (%backdrop-render-scale) 1.0f0))
           (sh-prec (setting-value :shader-precision)))
      (when (and (not force)
                 (%backdrop-cache-current-p session eng tgen ogen empty-p sh-name sh-rev sh-scale sh-prec))
        (return-from %sync-backdrop nil))
    ;; Migrate away any pre-reload single-output backdrop backing cleanly.
    (when (null (%session-backdrop-outputs session))
      (when (/= (%session-backdrop-tex session) +hal-handle-null+)
        (ignore-errors (backend-destroy-texture backend (%session-backdrop-tex session)))
        (setf (%session-backdrop-tex session) +hal-handle-null+))
      (when (%session-backdrop-canvas session)
        (ignore-errors (destroy-rgba-canvas (%session-backdrop-canvas session)))
        (setf (%session-backdrop-canvas session) nil)))
    (let* ((backings (%session-backdrop-outputs session))
           (outputs (engine-outputs eng))
           (btexs (engine-output-backdrop-textures eng))
           (n (engine-output-count eng))
           (primary-id (engine-output-id eng))
           (primary-canvas nil)
           (primary-tex +hal-handle-null+)
           (shader-dirty (%session-backdrop-shader-dirty-p session))
           (active-n 0)
           (changed nil))
      (dolist (ob backings)
        (setf (ob-seen-p ob) nil))
      (dotimes (i n)
        (let ((o (the output-entry (svref outputs i))))
          (cond
            ((not (output-entry-active-p o))
             (setf (aref btexs i) +hal-handle-null+))
            (t
             (incf active-n)
             (let* ((oid (output-entry-id o))
                    (ow (max 64 (output-entry-width o)))
                    (oh (max 64 (output-entry-height o)))
                    (sfp (output-entry-scale-fp o))
                    (pw (scale-logical-px ow sfp))
                    (ph (scale-logical-px oh sfp))
                    (is-primary (= oid primary-id))
                    (ob (%find-output-backing backings oid)))
               (unless ob
                 (setf ob (make-output-backing :output-id oid))
                 (push ob backings))
               (setf (ob-seen-p ob) t)
               (let* ((dim-changed-p (or (/= (ob-logical-w ob) ow)
                                         (/= (ob-logical-h ob) oh)
                                         (/= (ob-scale-fp ob) sfp)
                                         (/= (ob-shader-scale ob) sh-scale)))
                      (need-render (or force shader-dirty dim-changed-p
                                       (= (ob-texture ob) +hal-handle-null+)
                                       (/= (ob-theme-gen ob) tgen)
                                       (not (eq (ob-empty-p ob) empty-p))
                                       (not (eq (ob-primary-p ob) is-primary))
                                       (not (eq (ob-shader-name ob) sh-name))
                                       (/= (ob-shader-rev ob) sh-rev)
                                       (not (eq (%session-backdrop-shader-prec session) sh-prec)))))
                 (cond
                   (sh
                    (multiple-value-bind (cur-c btex)
                        (if need-render
                            (%render-shader-to-output-backing session backend ob sh th tgen
                                                              pw ph sfp sh-scale dim-changed-p empty-p is-primary)
                            (values (ob-canvas ob) (ob-texture ob)))
                      (when need-render
                        (setf (ob-logical-w ob) ow
                              (ob-logical-h ob) oh
                              (ob-scale-fp ob) sfp
                              (ob-theme-gen ob) tgen
                              (ob-empty-p ob) empty-p
                              (ob-primary-p ob) is-primary
                              (ob-shader-name ob) sh-name
                              (ob-shader-rev ob) sh-rev
                              (ob-shader-scale ob) sh-scale
                              changed t))
                      (setf (aref btexs i) btex)
                      (when (or is-primary (= primary-tex +hal-handle-null+))
                        (setf primary-canvas cur-c
                              primary-tex btex))))
                   (t
                    (when (ob-gpu-target-p ob)
                      (when (/= (ob-texture ob) +hal-handle-null+)
                        (ignore-errors (backend-destroy-texture backend (ob-texture ob)))
                        (setf (ob-texture ob) +hal-handle-null+))
                      (setf (ob-gpu-target-p ob) nil))
                    (multiple-value-bind (cur-c btex recreated-p)
                        (ensure-overlay-surface backend (ob-canvas ob) (ob-texture ob) pw ph)
                      (when recreated-p
                        (setf (ob-canvas ob) cur-c
                              (ob-texture ob) btex))
                      (when (or need-render recreated-p)
                        (render-backdrop-canvas th cur-c)
                        (when (and empty-p is-primary)
                          (%etch-empty-desktop-crest cur-c th))
                        (upload-overlay-surface backend btex cur-c)
                        (setf (ob-logical-w ob) ow
                              (ob-logical-h ob) oh
                              (ob-scale-fp ob) sfp
                              (ob-theme-gen ob) tgen
                              (ob-empty-p ob) empty-p
                              (ob-primary-p ob) is-primary
                              (ob-shader-name ob) nil
                              (ob-shader-rev ob) -1
                              (ob-shader-scale ob) 1.0f0
                              changed t))
                      (setf (aref btexs i) btex)
                      (when (or is-primary (= primary-tex +hal-handle-null+))
                        (setf primary-canvas cur-c
                              primary-tex btex)))))))))))
      ;; Fallback when no output entries are registered yet.
      (when (zerop active-n)
        (let* ((ow (max 64 (engine-output-width eng)))
               (oh (max 64 (engine-output-height eng)))
               (ob (or (%find-output-backing backings primary-id)
                       (let ((fresh (make-output-backing :output-id primary-id)))
                         (push fresh backings)
                         fresh)))
               (dim-changed-p (or (/= (ob-logical-w ob) ow)
                                  (/= (ob-logical-h ob) oh)
                                  (/= (ob-shader-scale ob) sh-scale))))
          (setf (ob-seen-p ob) t)
          (if sh
              (multiple-value-bind (cur-c btex)
                  (%render-shader-to-output-backing session backend ob sh th tgen
                                                    ow oh +output-scale-fp-one+ sh-scale dim-changed-p empty-p t)
                (setf (ob-logical-w ob) ow
                      (ob-logical-h ob) oh
                      (ob-scale-fp ob) +output-scale-fp-one+
                      (ob-theme-gen ob) tgen
                      (ob-empty-p ob) empty-p
                      (ob-primary-p ob) t
                      (ob-shader-name ob) sh-name
                      (ob-shader-rev ob) sh-rev
                      (ob-shader-scale ob) sh-scale
                      primary-canvas cur-c
                      primary-tex btex
                      changed t))
              (progn
                (when (ob-gpu-target-p ob)
                  (when (/= (ob-texture ob) +hal-handle-null+)
                    (ignore-errors (backend-destroy-texture backend (ob-texture ob)))
                    (setf (ob-texture ob) +hal-handle-null+))
                  (setf (ob-gpu-target-p ob) nil))
                (multiple-value-bind (cur-c btex recreated-p)
                    (ensure-overlay-surface backend (ob-canvas ob) (ob-texture ob) ow oh)
                  (when recreated-p
                    (setf (ob-canvas ob) cur-c
                          (ob-texture ob) btex))
                  (render-backdrop-canvas th cur-c)
                  (when empty-p
                    (%etch-empty-desktop-crest cur-c th))
                  (upload-overlay-surface backend btex cur-c)
                  (setf (ob-logical-w ob) ow
                        (ob-logical-h ob) oh
                        (ob-scale-fp ob) +output-scale-fp-one+
                        (ob-theme-gen ob) tgen
                        (ob-empty-p ob) empty-p
                        (ob-primary-p ob) t
                        (ob-shader-name ob) nil
                        (ob-shader-rev ob) -1
                        (ob-shader-scale ob) 1.0f0
                        primary-canvas cur-c
                        primary-tex btex
                        changed t))))))
      (multiple-value-bind (kept reaped-p) (%reap-unseen-backings backend backings)
        (when reaped-p (setf changed t))
        (setf (%session-backdrop-outputs session) kept
              (%session-backdrop-canvas session) primary-canvas
              (%session-backdrop-tex session) primary-tex
              (engine-backdrop-texture eng) primary-tex
              (%session-backdrop-gen session) tgen
              (%session-backdrop-output-gen session) ogen
              (%session-backdrop-empty-p session) empty-p
              (%session-backdrop-shader-name session) sh-name
              (%session-backdrop-shader-rev session) sh-rev
              (%session-backdrop-shader-scale session) sh-scale
              (%session-backdrop-shader-prec session) sh-prec
              (%session-backdrop-shader-dirty-p session) nil))
      (when changed
        (engine-mark-dirty eng)
        t)))))

(define-command set-backdrop-shader ((shader presentation-object)) ()
  "Set the active CL->GLSL procedural desktop backdrop shader (keyword/shader-program or NIL for classic)."
  (let* ((key (cond
                ((null shader) nil)
                ((typep shader 'gx.shader:shader-program) (gx.shader:shader-name shader))
                ((keywordp shader) shader)
                ((symbolp shader) (intern (string-upcase (symbol-name shader)) :keyword))
                ((stringp shader)
                 (let ((trimmed (string-trim '(#\Space #\Tab #\:) shader)))
                   (unless (or (zerop (length trimmed))
                               (string-equal trimmed "nil")
                               (string-equal trimmed "none")
                               (string-equal trimmed "classic")
                               (string-equal trimmed "off"))
                     (let ((sym (find-symbol (string-upcase trimmed) :keyword)))
                       (or sym (error "Unknown backdrop shader ~S" shader))))))
                (t (error "Invalid backdrop shader specifier ~S" shader)))))
    (when (and key (not (gx.shader:find-shader key)))
      (error "Unknown backdrop shader ~S" key))
    (setf (setting-value :backdrop-shader :by :command) key)
    (when *active-session*
      (%sync-backdrop *active-session* :force t))
    key))

(define-command cycle-backdrop-shader ((ignored presentation-object)) ()
  "Cycle the live desktop procedural backdrop shader through built-in presets and classic canvas mode."
  (declare (ignore ignored))
  (let* ((cur (setting-value :backdrop-shader))
         (pos (position cur *backdrop-shader-cycle-list* :test #'eq))
         (next (nth (mod (1+ (or pos -1)) (length *backdrop-shader-cycle-list*))
                    *backdrop-shader-cycle-list*)))
    (set-backdrop-shader next)
    (when (and *active-session* (session-front-panel *active-session*))
      (let* ((sh (and next (gx.shader:find-shader next)))
             (lbl (if sh
                      (format nil "Backdrop Shader: ~A" (gx.shader:shader-title sh))
                      "Backdrop Shader: Classic Canvas")))
        (front-panel-set-mouse-doc (session-front-panel *active-session*)
                                   lbl "Cycle Shader" "—" "Settings" nil)))
    next))

(defvar *toast-painted-theme-gen* nil
  "Theme generation at which notification toasts were last painted.")

(defun %sync-notifications (session &key force)
  "Sync clickable Motif notification toast overlay in top-right corner (0 ops/GC when empty)."
  (poll-dbus-notifications)
  (expire-notifications)
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (tgen (theme-generation)))
    (cond
      ((not (notifications-present-p))
       (when generix.notifications::*toast-hit-boxes*
         (setf generix.notifications::*toast-hit-boxes* nil))
       (when (/= (engine-toast-texture eng) +hal-handle-null+)
         (setf (engine-toast-texture eng) +hal-handle-null+)
         (mark-notifications-clean)
         (engine-mark-dirty eng)
         t))
      ((or force (notifications-dirty-p)
           (not (eql *toast-painted-theme-gen* tgen))
           (= (engine-toast-texture eng) +hal-handle-null+))
       (let* ((notes (list-notifications))
              (out-w (max 400 (engine-output-width eng)))
              (tw 320)
              (th (min 300 (+ (* (length notes) 74) 4)))
              (tx (max 8 (- out-w tw 14)))
              (ty (if (/= (engine-top-bar-texture eng) +hal-handle-null+) 32 14))
              (sfp (%output-clamped-scale-fp (engine-panel-output eng))))
         (multiple-value-bind (cur-c ttex recreated-p)
             (ensure-overlay-surface backend
                                     (%session-toast-canvas session)
                                     (%session-toast-tex session)
                                     tw th sfp t t)
           (when recreated-p
             (setf (%session-toast-canvas session) cur-c
                   (%session-toast-tex session) ttex))
           (render-notification-toasts cur-c tx ty)
           (upload-overlay-surface backend ttex cur-c)
           (setf (engine-toast-texture eng) ttex
                 *toast-painted-theme-gen* tgen)
           (let ((r (engine-toast-rect eng)))
             (setf (aref r 0) (float tx 1.0f0)
                   (aref r 1) (float ty 1.0f0)
                   (aref r 2) (float tw 1.0f0)
                   (aref r 3) (float th 1.0f0)))
           (mark-notifications-clean)
           (engine-mark-dirty eng)
           t))))))

(defun %overview-emit-frame (session engine sap off)
  "Emit per-output Mission Control chrome/covers plus live thumbnails (0 B GC)."
  (declare (type tier1-engine engine)
           (type sb-sys:system-area-pointer sap)
           (type (unsigned-byte 32) off)
           (optimize (speed 3) (safety 1)))
  (let ((state (session-overview session)))
    (when (generix.overview:overview-visible-p state)
      (let ((emitted (engine-emit-overview-quads engine sap off)))
        (unless emitted
          (let ((tex (%session-overview-tex session)))
            (declare (type (unsigned-byte 64) tex))
            (when (/= tex +hal-handle-null+)
              (let ((rect (%session-overview-rect session)))
                (declare (type (simple-array single-float (4)) rect))
                (frame-buffer-emit-textured-quad sap off tex
                                                 (aref rect 0) (aref rect 1)
                                                 (aref rect 2) (aref rect 3))
                (setf emitted t)))))
        (when emitted
          (generix.overview:overview-emit-live-thumbnails state engine sap off)
          t)))))

(defun %overview-secondary-current-p (session eng primary-id ogen tgen sel-act shown)
  "True when all secondary Mission Control cover backings match active non-primary outputs (0 B GC)."
  (declare (type tier1-engine eng)
           (type (unsigned-byte 64) primary-id)
           (type fixnum ogen tgen)
           (type single-float shown)
           (optimize (speed 3) (safety 1)))
  (when (and (= (%session-overview-output-gen session) ogen)
             (= (%session-overview-secondary-theme-gen session) tgen)
             (eq (%session-overview-secondary-activity session) sel-act)
             (= (%session-overview-secondary-zoom session) shown))
    (let ((backings (%session-overview-outputs session))
          (outputs (engine-outputs eng))
          (otexs (engine-output-overview-textures eng))
          (n (engine-output-count eng))
          (sec-n 0))
      (declare (type simple-vector outputs)
               (type (simple-array (unsigned-byte 64) (*)) otexs)
               (type fixnum n sec-n))
      (dotimes (i n)
        (let ((o (the output-entry (svref outputs i))))
          (when (and (output-entry-active-p o) (/= (output-entry-id o) primary-id))
            (incf sec-n)
            (let* ((oid (output-entry-id o))
                   (ob (%find-output-backing backings oid)))
              (declare (type (unsigned-byte 64) oid))
              (unless (and ob
                           (/= (aref otexs i) +hal-handle-null+)
                           (= (ob-logical-w (the output-backing ob)) (max 64 (output-entry-width o)))
                           (= (ob-logical-h (the output-backing ob)) (max 64 (output-entry-height o)))
                           (= (ob-scale-fp (the output-backing ob)) (output-entry-scale-fp o)))
                (return-from %overview-secondary-current-p nil))))))
      (= sec-n (length backings)))))

(defun %sync-overview (session &key force)
  "Render & upload the Mission Control chrome overlay across primary + secondary outputs when visible;
clear Tier 1 hook and release per-output textures on close (0 B GC idle)."
  (let ((ov (session-overview session)))
    (cond
      ((generix.overview:overview-visible-p ov)
       (let* ((eng (session-engine session))
              (backend (session-backend session))
              (out (or (engine-find-output eng (engine-output-id eng))
                       (%first-active-output eng)))
              (primary-id (if out (output-entry-id out) (engine-output-id eng)))
              (primary-idx (when out (engine-output-index eng primary-id)))
              (ox (if out (output-entry-x out) 0))
              (oy (if out (output-entry-y out) 0))
              (ow (max 64 (if out (output-entry-width out) (engine-output-width eng))))
              (oh (max 64 (if out (output-entry-height out) (engine-output-height eng))))
              (primary-sfp (%output-clamped-scale-fp out))
              (r (%session-overview-rect session))
              (moved (or (/= (aref r 0) ox) (/= (aref r 1) oy)))
              (th (active-theme))
              (tgen (theme-generation))
              (ogen (engine-output-generation eng))
              (shown (max 0.0f0 (min 1.0f0 (generix.overview:overview-zoom))))
              (sel-act (generix.overview:overview-selected-activity ov))
              (changed nil))
         (multiple-value-bind (cur-c otex resized)
             (ensure-overlay-surface backend
                                     (%session-overview-canvas session)
                                     (%session-overview-tex session)
                                     ow oh primary-sfp)
           (when resized
             (setf (%session-overview-canvas session) cur-c
                   (%session-overview-tex session) otex)
             (generix.overview:overview-compute-layout ov eng ox oy ow oh))
           (when (and moved (not resized))
             (generix.overview:overview-compute-layout ov eng ox oy ow oh))
           (when (or resized moved
                     (/= (aref r 2) ow) (/= (aref r 3) oh))
             (setf (aref r 0) (float ox 1.0f0)
                   (aref r 1) (float oy 1.0f0)
                   (aref r 2) (float ow 1.0f0)
                   (aref r 3) (float oh 1.0f0)))
           (setf (engine-overview-texture eng) otex)
           (when primary-idx
             (setf (aref (engine-output-overview-textures eng) primary-idx) otex))
           ;; Reconcile per-output secondary Mission Control dim covers (HiDPI physical resolution).
           (unless (and (not force) (not resized)
                        (%overview-secondary-current-p session eng primary-id ogen tgen sel-act shown))
             (let* ((backings (%session-overview-outputs session))
                    (outputs (engine-outputs eng))
                    (otexs (engine-output-overview-textures eng))
                    (n (engine-output-count eng))
                    (visual-dirty (or force
                                      (/= (%session-overview-secondary-theme-gen session) tgen)
                                      (not (eq (%session-overview-secondary-activity session) sel-act))
                                      (/= (%session-overview-secondary-zoom session) shown))))
               (dolist (ob backings)
                 (setf (ob-seen-p ob) nil))
               (dotimes (i n)
                 (let ((o (the output-entry (svref outputs i))))
                   (cond
                     ((not (output-entry-active-p o))
                      (setf (aref otexs i) +hal-handle-null+))
                     ((= (output-entry-id o) primary-id)
                      (setf (aref otexs i) otex))
                     (t
                      (let* ((oid (output-entry-id o))
                             (sow (max 64 (output-entry-width o)))
                             (soh (max 64 (output-entry-height o)))
                             (sfp (output-entry-scale-fp o))
                             (clamped-sfp (%output-clamped-scale-fp o))
                             (ob (%find-output-backing backings oid)))
                        (unless ob
                          (setf ob (make-output-backing :output-id oid))
                          (push ob backings))
                        (setf (ob-seen-p ob) t)
                        (multiple-value-bind (sc stex recreated-p)
                            (ensure-overlay-surface backend (ob-canvas ob) (ob-texture ob)
                                                    sow soh clamped-sfp)
                          (when recreated-p
                            (setf (ob-canvas ob) sc
                                  (ob-texture ob) stex))
                          (let ((need-render (or visual-dirty recreated-p
                                                 (/= (ob-logical-w ob) sow)
                                                 (/= (ob-logical-h ob) soh)
                                                 (/= (ob-scale-fp ob) sfp)
                                                 (/= (ob-theme-gen ob) tgen))))
                            (when need-render
                              (generix.overview:overview-render-secondary-cover ov sc th)
                              (upload-overlay-surface backend stex sc)
                              (setf (ob-logical-w ob) sow
                                    (ob-logical-h ob) soh
                                    (ob-scale-fp ob) sfp
                                    (ob-theme-gen ob) tgen
                                    changed t)))
                          (setf (aref otexs i) stex)))))))
               (multiple-value-bind (kept reaped-p) (%reap-unseen-backings backend backings)
                 (when reaped-p (setf changed t))
                 (setf (%session-overview-outputs session) kept
                       (%session-overview-output-gen session) ogen
                       (%session-overview-secondary-zoom session) shown
                       (%session-overview-secondary-activity session) sel-act
                       (%session-overview-secondary-theme-gen session) tgen))))
           (unless (%session-overview-emit-closure session)
             (setf (%session-overview-emit-closure session)
                   (lambda (engine sap off)
                     (%overview-emit-frame session engine sap off))))
           (setf generix.tier1:*overview-emit-fn* (%session-overview-emit-closure session)
                 (%session-overview-was-visible-p session) t)
           (when (or force resized moved (generix.overview:overview-dirty-p ov))
             (multiple-value-bind (_c dx dy dw dh)
                 (generix.overview:overview-render-chrome ov eng cur-c th)
               (declare (ignore _c))
               (cond
                 ((and (not resized) dx dy dw dh (zerop dw) (zerop dh))
                  nil)
                 ((and (not resized) dx dy dw dh (plusp dw) (plusp dh))
                  (when (upload-overlay-subrect backend otex cur-c dx dy dw dh)
                    (setf changed t)))
                 (t
                  (upload-overlay-surface backend otex cur-c)
                  (setf changed t)))))
           (when changed
             (engine-mark-dirty eng)
             t))))
      ((or (%session-overview-was-visible-p session)
           (%session-overview-outputs session))
       (setf (%session-overview-was-visible-p session) nil)
       (when (eq generix.tier1:*overview-emit-fn* (%session-overview-emit-closure session))
         (setf generix.tier1:*overview-emit-fn* nil))
       (let* ((pkg (find-package "GENERIX.OVERVIEW"))
              (sym (and pkg (find-symbol "OVERVIEW-RELEASE-CACHES" pkg))))
         (when (and sym (fboundp sym))
           (funcall sym ov)))
       (%release-overview-resources session)
       (sync-input-grab session)
       (engine-mark-dirty (session-engine session))
       t)
      (t nil))))

(defun %sync-screenshot-overlay (session &key force)
  "Render & upload the compositor-native screenshot region overlay when active (0 B GC when idle)."
  (let ((ov (session-screenshot-overlay session)))
    (cond
      ((generix.screenshot-overlay:screenshot-overlay-active-p ov)
       (multiple-value-bind (ox oy ow oh)
           (generix.screenshot-overlay:screenshot-overlay-output-rect ov)
         (let* ((eng (session-engine session))
                (backend (session-backend session))
                (w (max 64 ow))
                (h (max 64 oh))
                (sfp (%output-scale-fp-at eng ox oy)))
           (multiple-value-bind (cur-c stex resized)
               (ensure-overlay-surface backend
                                       (%session-screenshot-overlay-canvas session)
                                       (%session-screenshot-overlay-tex session)
                                       w h sfp)
             (when resized
               (setf (%session-screenshot-overlay-canvas session) cur-c
                     (%session-screenshot-overlay-tex session) stex))
             (let ((r (%session-screenshot-overlay-rect session)))
               (when (or resized
                         (/= (aref r 0) ox) (/= (aref r 1) oy)
                         (/= (aref r 2) w) (/= (aref r 3) h))
                 (setf (aref r 0) (float ox 1.0f0)
                       (aref r 1) (float oy 1.0f0)
                       (aref r 2) (float w 1.0f0)
                       (aref r 3) (float h 1.0f0))))
             (unless (%session-screenshot-overlay-emit-closure session)
               (setf (%session-screenshot-overlay-emit-closure session)
                     (lambda (engine sap off)
                       (declare (ignore engine))
                       (let ((state (session-screenshot-overlay session))
                             (tex (%session-screenshot-overlay-tex session)))
                         (when (and (generix.screenshot-overlay:screenshot-overlay-active-p state)
                                    (/= tex +hal-handle-null+))
                           (let ((rect (%session-screenshot-overlay-rect session)))
                             (frame-buffer-emit-textured-quad sap off tex
                                                              (aref rect 0) (aref rect 1)
                                                              (aref rect 2) (aref rect 3)))
                           t)))))
             (setf generix.tier1:*screenshot-overlay-emit-fn* (%session-screenshot-overlay-emit-closure session)
                   (%session-screenshot-overlay-was-active-p session) t)
             (when (or force resized (generix.screenshot-overlay:screenshot-overlay-dirty-p ov))
               (generix.screenshot-overlay:screenshot-overlay-render ov cur-c (active-theme))
               (upload-overlay-surface backend stex cur-c)
               (engine-mark-dirty eng)
               t)))))
      ((%session-screenshot-overlay-was-active-p session)
       (setf (%session-screenshot-overlay-was-active-p session) nil)
       (when (eq generix.tier1:*screenshot-overlay-emit-fn* (%session-screenshot-overlay-emit-closure session))
         (setf generix.tier1:*screenshot-overlay-emit-fn* nil))
       (sync-input-grab session)
       (%set-cursor-shape-cached session +hal-cursor-default+)
       (engine-mark-dirty (session-engine session))
       t)
      (t nil))))

(defun %render-secondary-lock-cover (canvas theme)
  "Render a crisp native-resolution lock cover onto CANVAS for a secondary monitor."
  (let ((w (canvas-width canvas))
        (h (canvas-height canvas)))
    (render-backdrop-canvas theme canvas)
    (when (and (>= w 220) (>= h 96))
      (let* ((cr (theme-chrome-ramp theme))
             (ar (theme-active-ramp theme))
             (text "GENERIX :: SESSION LOCKED")
             (tw (measure-text text :font :mono-bold))
             (bw (min (- w 32) (+ tw 44)))
             (bh 44)
             (bx (floor (- w bw) 2))
             (by (floor (- h bh) 2)))
        (canvas-fill-rect canvas (+ bx 6) (+ by 6) bw bh #x06080CFF)
        (canvas-fill-rect canvas (- bx 1) (- by 1) (+ bw 2) (+ bh 2) (theme-hairline theme))
        (theme-paint-bevel canvas bx by bw bh
                           (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                           :bevel 2 :hairline-p nil)
        (theme-paint-bevel canvas (+ bx 4) (+ by 4) (- bw 8) (- bh 8)
                           (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                           :bevel 1 :accent-top-rgba (bevel-ramp-hi ar))
        (canvas-draw-text canvas text
                          (+ bx (max 12 (floor (- bw tw) 2)))
                          (+ by 14)
                          (bevel-ramp-fg ar)
                          :font :mono-bold)))))

(defun %lock-cache-current-p (session eng tgen ogen)
  "True when every active output already has an up-to-date lock backing (0 B GC)."
  (declare (type tier1-engine eng)
           (type fixnum tgen ogen)
           (optimize (speed 3) (safety 1)))
  (let ((backings (%session-lock-outputs session)))
    (when (and backings
               (not (%session-lock-dirty-p session))
               (= (%session-lock-output-gen session) ogen)
               (/= (engine-lock-texture eng) +hal-handle-null+))
      (let ((outputs (engine-outputs eng))
            (ltexs (engine-output-lock-textures eng))
            (n (engine-output-count eng))
            (primary-id (engine-output-id eng))
            (active-n 0))
        (declare (type simple-vector outputs)
                 (type (simple-array (unsigned-byte 64) (*)) ltexs)
                 (type fixnum n active-n)
                 (type (unsigned-byte 64) primary-id))
        (dotimes (i n)
          (let ((o (the output-entry (svref outputs i))))
            (when (output-entry-active-p o)
              (incf active-n)
              (let* ((oid (output-entry-id o))
                     (is-primary (= oid primary-id))
                     (lw (if is-primary (max 320 (output-entry-width o)) (max 64 (output-entry-width o))))
                     (lh (if is-primary (max 240 (output-entry-height o)) (max 64 (output-entry-height o))))
                     (ob (%find-output-backing backings oid)))
                (declare (type (unsigned-byte 64) oid) (type fixnum lw lh))
                (unless (and ob
                             (/= (aref ltexs i) +hal-handle-null+)
                             (= (ob-logical-w (the output-backing ob)) lw)
                             (= (ob-logical-h (the output-backing ob)) lh)
                             (= (ob-scale-fp (the output-backing ob)) (output-entry-scale-fp o))
                             (= (ob-theme-gen (the output-backing ob)) tgen)
                             (eq (ob-primary-p (the output-backing ob)) is-primary))
                  (return-from %lock-cache-current-p nil))))))
        (and (> active-n 0)
             (= active-n (length backings)))))))

(defun %sync-lock-screen (session &key force)
  "Render & upload per-output Motif session lock textures when locked; release on unlock/disconnect (0 B GC idle)."
  (let* ((eng (session-engine session))
         (backend (session-backend session)))
    (cond
      ((not (engine-locked-p eng))
       (when (or (%session-lock-was-active-p session)
                 (%session-lock-outputs session))
         (%release-lock-screen-resources session)
         (engine-mark-dirty eng)
         t))
      (t
       (let ((th (active-theme))
             (tgen (theme-generation))
             (ogen (engine-output-generation eng)))
         (when (and (not force) (%lock-cache-current-p session eng tgen ogen))
           (return-from %sync-lock-screen nil))
         ;; Migrate away any pre-reload single-output lock backing cleanly.
         (when (null (%session-lock-outputs session))
           (when (/= (%session-lock-tex session) +hal-handle-null+)
             (ignore-errors (backend-destroy-texture backend (%session-lock-tex session)))
             (setf (%session-lock-tex session) +hal-handle-null+))
           (when (%session-lock-canvas session)
             (ignore-errors (destroy-rgba-canvas (%session-lock-canvas session)))
             (setf (%session-lock-canvas session) nil)))
         (let* ((backings (%session-lock-outputs session))
                (outputs (engine-outputs eng))
                (ltexs (engine-output-lock-textures eng))
                (n (engine-output-count eng))
                (primary-id (engine-output-id eng))
                (lock-dirty (%session-lock-dirty-p session))
                (primary-canvas nil)
                (primary-tex +hal-handle-null+)
                (active-n 0)
                (changed nil))
           (dolist (ob backings)
             (setf (ob-seen-p ob) nil))
           (dotimes (i n)
             (let ((o (the output-entry (svref outputs i))))
               (cond
                 ((not (output-entry-active-p o))
                  (setf (aref ltexs i) +hal-handle-null+))
                 (t
                  (incf active-n)
                  (let* ((oid (output-entry-id o))
                         (is-primary (= oid primary-id))
                         (lw (if is-primary (max 320 (output-entry-width o)) (max 64 (output-entry-width o))))
                         (lh (if is-primary (max 240 (output-entry-height o)) (max 64 (output-entry-height o))))
                         (sfp (output-entry-scale-fp o))
                         (pw (scale-logical-px lw sfp))
                         (ph (scale-logical-px lh sfp))
                         (ob (%find-output-backing backings oid)))
                    (unless ob
                      (setf ob (make-output-backing :output-id oid))
                      (push ob backings))
                    (setf (ob-seen-p ob) t)
                    (multiple-value-bind (cur-c ltex recreated-p)
                        (ensure-overlay-surface backend (ob-canvas ob) (ob-texture ob) pw ph)
                      (when recreated-p
                        (setf (ob-canvas ob) cur-c
                              (ob-texture ob) ltex))
                      (let ((need-render (or force recreated-p
                                             (and is-primary lock-dirty)
                                             (/= (ob-logical-w ob) lw)
                                             (/= (ob-logical-h ob) lh)
                                             (/= (ob-scale-fp ob) sfp)
                                             (/= (ob-theme-gen ob) tgen)
                                             (not (eq (ob-primary-p ob) is-primary)))))
                        (when need-render
                          (if is-primary
                              (render-lock-screen cur-c (length (%session-lock-input session))
                                                  (%session-lock-status session))
                              (%render-secondary-lock-cover cur-c th))
                          (upload-overlay-surface backend ltex cur-c)
                          (setf (ob-logical-w ob) lw
                                (ob-logical-h ob) lh
                                (ob-scale-fp ob) sfp
                                (ob-theme-gen ob) tgen
                                (ob-primary-p ob) is-primary
                                changed t))
                        (setf (aref ltexs i) ltex)
                        (when (or is-primary (= primary-tex +hal-handle-null+))
                          (setf primary-canvas cur-c
                                primary-tex ltex)))))))))
           ;; Fallback when no output entries are registered yet.
           (when (zerop active-n)
             (let* ((lw (max 320 (engine-output-width eng)))
                    (lh (max 240 (engine-output-height eng)))
                    (ob (or (%find-output-backing backings primary-id)
                            (let ((fresh (make-output-backing :output-id primary-id)))
                              (push fresh backings)
                              fresh))))
               (setf (ob-seen-p ob) t)
               (multiple-value-bind (cur-c ltex recreated-p)
                   (ensure-overlay-surface backend (ob-canvas ob) (ob-texture ob) lw lh)
                 (when recreated-p
                   (setf (ob-canvas ob) cur-c
                         (ob-texture ob) ltex))
                 (render-lock-screen cur-c (length (%session-lock-input session))
                                     (%session-lock-status session))
                 (upload-overlay-surface backend ltex cur-c)
                 (setf (ob-logical-w ob) lw
                       (ob-logical-h ob) lh
                       (ob-scale-fp ob) +output-scale-fp-one+
                       (ob-theme-gen ob) tgen
                       (ob-primary-p ob) t
                       primary-canvas cur-c
                       primary-tex ltex
                       changed t))))
           (multiple-value-bind (kept reaped-p) (%reap-unseen-backings backend backings)
             (when reaped-p (setf changed t))
             (setf (%session-lock-outputs session) kept
                   (%session-lock-canvas session) primary-canvas
                   (%session-lock-tex session) primary-tex
                   (engine-lock-texture eng) primary-tex
                   (%session-lock-dirty-p session) nil
                   (%session-lock-was-active-p session) t
                   (%session-lock-output-gen session) ogen))
           (when changed
             (engine-mark-dirty eng)
             t)))))))

(defun drawer-height (drawer)
  (nth-value 1 (generix.front-panel:drawer-dimensions drawer)))

(defun panel-reveal-height (session fp left bottom width height)
  (let* ((eng (session-engine session)) (auto (setting-value :front-panel-auto-hide))
         (latched (generix.front-panel::dock-latched-p fp))
         (overlay (or auto latched))
         (x (engine-pointer-x eng)) (y (engine-pointer-y eng))
         (inside (and (<= left x) (< x (+ left width)) (< y bottom)))
         (edge (and inside (>= y (- bottom 4))))
         (drawer (and (eq :front-panel (generix.front-panel:front-panel-drawer-anchor-zone fp))
                      (front-panel-open-drawer fp)))
         (in-bay (and inside (>= y (- bottom height (if drawer (+ 2 (drawer-height drawer)) 0)))))
         (hover (and in-bay (or edge (generix.front-panel::edge-revealed-p fp)
                                (and drawer (generix.front-panel::panel-interactive-p fp)))))
         (show (or (not overlay) (and auto latched) hover (generix.front-panel::super-held-p fp)
                   (generix.front-panel::rename-target fp) (generix.front-panel::captured-mount fp)))
         (old (generix.front-panel::dock-height fp))
         (target (if show height 0))
         (visible
           (cond
             ((not overlay)
              (when (%session-panel-glide-target session)
                (setf (%session-panel-glide-target session) nil)
                (generix.motion:motion-cancel :front-panel-glide))
              height)
             (t
              (unless (eql target (%session-panel-glide-target session))
                (setf (%session-panel-glide-target session) target)
                (generix.motion:motion-start :front-panel-glide (float old 1.0f0) (float target 1.0f0)
                                             :profile :smooth :duration-ms 160))
              (if (generix.motion:motion-active-p :front-panel-glide)
                  (let ((mv (max 0 (min height (round (generix.motion:motion-value :front-panel-glide))))))
                    (if (or generix.settings:*auto-save-config-p*
                            (not (eq generix.motion:*motion-now-fn* 'generix.motion::motion-clock-ms)))
                        mv
                        (let ((step-v (if show (min height (max mv (+ old 16)))
                                          (max 0 (min mv (- old 16))))))
                          (when (= step-v target)
                            (generix.motion:motion-cancel :front-panel-glide :finish t))
                          step-v)))
                  target)))))
    (setf (generix.front-panel::edge-revealed-p fp) hover)
    (unless (eq overlay (getf (engine-ext eng) :front-panel-auto-hide))
      (setf (getf (engine-ext eng) :front-panel-auto-hide) overlay))
    (unless (= old visible)
      (setf (generix.front-panel::dock-height fp) visible
            (generix.front-panel::panel-interactive-p fp) (= visible height))
      (unless show
        (front-panel-close-drawers fp)
        (generix.front-panel::reconcile-bar-input fp))
      (engine-mark-dirty eng))
    visible))

(defun %sync-front-panel (session &key force)
  "Sync the full-width bottom CDE Front Panel, live hardware instruments, Genera Mouse-Doc strip,
and any open pop-up subpanel drawer."
  (when (session-minimal-p session)
    (let ((eng (session-engine session)))
      (when (or (/= (engine-front-panel-texture eng) +hal-handle-null+)
                (/= (engine-subpanel-texture eng) +hal-handle-null+))
        (setf (engine-front-panel-texture eng) +hal-handle-null+
              (engine-subpanel-texture eng) +hal-handle-null+)
        (engine-mark-dirty eng)
        (return-from %sync-front-panel t)))
    (return-from %sync-front-panel nil))
  (let* ((fp (session-front-panel session))
         (eng (session-engine session))
         (backend (session-backend session)))
    (when fp
      (let* ((output (engine-panel-output eng))
             (fp-w (max 1 (if output (output-entry-width output) (engine-output-width eng))))
             (out-h (max 1 (if output (output-entry-height output) (engine-output-height eng))))
             (fp-h (let ((fn (find-symbol "FRONT-PANEL-TARGET-HEIGHT" :generix.front-panel)))
                     (if (and fn (fboundp fn))
                         (funcall fn (active-theme))
                         (if (litho-theme-p (active-theme)) 64 94))))
             (fp-x (if output (output-entry-x output) 0))
             (fp-y (+ (if output (output-entry-y output) 0) (max 0 (- out-h fp-h))))
             (sfp (%output-clamped-scale-fp output))
             (previous-auto (getf (engine-ext eng) :front-panel-auto-hide))
             (visible (panel-reveal-height session fp fp-x (+ fp-y fp-h) fp-w fp-h))
             (rect (engine-front-panel-rect eng))
             (old-rect-h (truncate (aref rect 3)))
             (moved (or (/= (aref rect 0) fp-x) (/= (+ (aref rect 1) (aref rect 3)) (+ fp-y fp-h)))))
        (multiple-value-bind (cur-c fp-tex size-changed)
            (ensure-overlay-surface backend
                                    (%session-front-panel-canvas session)
                                    (%session-front-panel-tex session)
                                    fp-w fp-h sfp t t)
          (when size-changed
            (setf (%session-front-panel-canvas session) cur-c
                  (%session-front-panel-tex session) fp-tex
                  (engine-front-panel-texture eng) fp-tex
                  (generix.front-panel::front-cache fp) nil
                  (front-panel-dirty-p fp) t))
          (setf (engine-front-panel-texture eng)
                (if (zerop visible) +hal-handle-null+ fp-tex))
          (when (or size-changed moved (/= visible (aref rect 3)))
            (let ((r rect))
              (setf (aref r 0) (float fp-x 1.0f0)
                    (aref r 1) (float (+ fp-y (- fp-h visible)) 1.0f0)
                    (aref r 2) (float fp-w 1.0f0)
                    (aref r 3) (float visible 1.0f0))))
          (let ((now-auto (getf (engine-ext eng) :front-panel-auto-hide)))
            (when (or (not (eq previous-auto now-auto))
                      (and (not now-auto) (/= old-rect-h visible)))
              (engine-reconfigure-surfaces eng)))
          (when (and (plusp visible) (or force size-changed moved (generix.front-panel::panel-needs-paint-p fp)))
            (front-panel-sample-telemetry fp eng)
            (render-motif-front-panel cur-c eng fp fp-x fp-y)
            (upload-overlay-surface backend fp-tex cur-c)
            (engine-mark-dirty eng))
          ;; Pop-up / drop-down subpanel drawer (anchored to Top Strip or Front Panel)
          (let ((drawer (front-panel-open-drawer fp)))
            (if drawer
                (multiple-value-bind (sw sh) (generix.front-panel:drawer-dimensions drawer)
                  (let* ((out-x (if output (output-entry-x output) 0))
                         (out-y (if output (output-entry-y output) 0))
                         (top-p (eq :top-strip (generix.front-panel:front-panel-drawer-anchor-zone fp)))
                         (sx (max (+ out-x 8) (min (- (+ out-x fp-w) sw 8) (front-panel-drawer-anchor-x fp))))
                         (sy (if top-p
                                 (min (max (+ out-y 26)
                                           (+ (or (generix.front-panel:front-panel-drawer-anchor-y fp)
                                                  (+ out-y 24))
                                              2))
                                      (max (+ out-y 8) (- (+ out-y out-h) sh 8)))
                                 (max (+ out-y 8) (- fp-y sh 2)))))
                    (multiple-value-bind (sc stex sub-resized)
                        (ensure-overlay-surface backend
                                                (%session-subpanel-canvas session)
                                                (%session-subpanel-tex session)
                                                sw sh sfp t t)
                      (when sub-resized
                        (setf (%session-subpanel-canvas session) sc
                              (%session-subpanel-tex session) stex
                              (engine-subpanel-texture eng) +hal-handle-null+))
                      (when (or force size-changed sub-resized moved (generix.front-panel::panel-needs-paint-p fp)
                                (= (engine-subpanel-texture eng) +hal-handle-null+))
                        (let ((opening-p (= (engine-subpanel-texture eng) +hal-handle-null+)))
                          (render-front-panel-subpanel sc fp sx sy :editor-win (session-editor-win session))
                          (upload-overlay-surface backend stex sc)
                          (setf (engine-subpanel-texture eng) stex)
                          (when (and opening-p (not generix.theme:*minimal-session-p*))
                            (generix.motion:motion-start :subpanel-reveal (if top-p -12.0f0 12.0f0) 0.0f0
                                                         :duration-ms 140)))
                        (let ((r (engine-subpanel-rect eng)))
                          (setf (aref r 0) (float sx 1.0f0)
                                (aref r 1) (float sy 1.0f0)
                                (aref r 2) (float sw 1.0f0)
                                (aref r 3) (float sh 1.0f0)))
                        (engine-mark-dirty eng)))))
                (when (/= (engine-subpanel-texture eng) +hal-handle-null+)
                  (setf (engine-subpanel-texture eng) +hal-handle-null+
                        (front-panel-subpanel-hit-boxes fp) nil)
                  (engine-mark-dirty eng)))))))))

(defstruct tab-strip output-id canvas texture)

(defun free-tab-strip (session strip)
  (destroy-rgba-canvas (tab-strip-canvas strip))
  (backend-destroy-texture (session-backend session) (tab-strip-texture strip)))

(defun %sync-tab-bar (session &key force)
  "Cache a Motif tab strip per output; hit boxes are in global logical coordinates."
  (let* ((eng (session-engine session)) (backend (session-backend session))
         (generation (generix.tier1::engine-geometry-generation eng)))
    (unless (or force (%session-tab-bar-dirty-p session) (/= (session-tab-generation session) generation))
      (return-from %sync-tab-bar nil))
    (let ((cache (session-tab-strips session)) (next nil) (quads nil) (boxes nil))
      (dolist (output (engine-list-outputs eng))
        (when (eq (engine-output-layout-mode eng (output-entry-id output)) :tabbed)
          (let* ((id (output-entry-id output)) (generix.tier1::*listing-output* id)
                 (tiled (remove-if #'surface-entry-floating-p (engine-list-active-surfaces eng))))
            (when tiled
              (multiple-value-bind (x y width height) (generix.tier1::output-work-area eng output)
                (declare (ignore height))
                (let* ((tx (surface-entry-x (first tiled))) (gap (- tx x)) (ty (+ y gap))
                       (w (max 1 (- width gap gap))) (h +tab-bar-height+)
                       (sfp (%output-clamped-scale-fp output))
                       (old (find id cache :key #'tab-strip-output-id))
                       (strip (if old
                                  (multiple-value-bind (c tex recreated-p)
                                      (ensure-overlay-surface backend
                                                              (tab-strip-canvas old)
                                                              (tab-strip-texture old)
                                                              w h sfp t)
                                    (when recreated-p
                                      (setf (tab-strip-canvas old) c
                                            (tab-strip-texture old) tex))
                                    old)
                                  (multiple-value-bind (c tex)
                                      (ensure-overlay-surface backend nil +hal-handle-null+ w h sfp t)
                                    (make-tab-strip :output-id id :canvas c :texture tex))))
                       (canvas (tab-strip-canvas strip)) (texture (tab-strip-texture strip))
                       (view (generix.tier1::copy-tier1-engine eng)))
                  ;; The view shares Activity descriptors. Merely painting a
                  ;; tab must not update the real seat's remembered focus.
                  (funcall #'(setf engine-focused-surface-id)
                           (or (generix.tier1::selected-tile-id eng output (focused-entry eng)) 0) view)
                  (let ((*tab-bar-hit-boxes* nil))
                    (render-motif-tab-bar canvas view tx ty)
                    (setf boxes (nconc *tab-bar-hit-boxes* boxes)))
                  (upload-overlay-surface backend texture canvas)
                  (push strip next)
                  (push (list texture (float tx 1f0) (float ty 1f0) (float w 1f0) (float h 1f0)) quads)))))))
      (dolist (strip cache) (unless (member strip next) (free-tab-strip session strip)))
      (setf (session-tab-strips session) next *tab-bar-hit-boxes* boxes
            (session-tab-generation session) generation (%session-tab-bar-dirty-p session) nil
            (getf (engine-ext eng) :tab-quads) quads)
      (when (or cache next) (engine-mark-dirty eng) t))))

(defstruct foreign-strip-provider
  "Registered compositor bottom-strip provider attached to matching foreign windows."
  (name nil :type symbol)
  (sync-fn nil)
  (hit-test-fn nil)
  (hover-fn nil)
  (click-fn nil)
  (scroll-fn nil))

(defvar *foreign-strip-providers* nil
  "List of registered FOREIGN-STRIP-PROVIDER instances (0 B traversal when idle).")

(defun unregister-foreign-strip-provider (name)
  "Remove foreign bottom-strip provider NAME from the compositor registry."
  (setf *foreign-strip-providers*
        (delete name *foreign-strip-providers* :key #'foreign-strip-provider-name :test #'eq))
  t)

(defun register-foreign-strip-provider (name &key sync-fn hit-test-fn hover-fn click-fn scroll-fn)
  "Register a compositor foreign-window bottom-strip provider under keyword NAME.
SYNC-FN takes (session force) and returns T if quads changed.
HIT-TEST-FN takes (session surf lx ly) and returns a PRESENTATION-BOX or NIL.
HOVER-FN takes (session surf lx ly) and returns T if hover highlight changed.
CLICK-FN takes (session surf lx ly button mods) and returns T if handled.
SCROLL-FN takes (session surf lx ly delta) and returns T if handled."
  (unregister-foreign-strip-provider name)
  (let ((prov (make-foreign-strip-provider :name name
                                           :sync-fn sync-fn
                                           :hit-test-fn hit-test-fn
                                           :hover-fn hover-fn
                                           :click-fn click-fn
                                           :scroll-fn scroll-fn)))
    (setf *foreign-strip-providers* (nconc *foreign-strip-providers* (list prov)))
    prov))

(defun %foreign-strip-hit-test (session surf lx ly)
  "Hit-test registered foreign bottom-strip providers at surface-local (LX, LY) (0 B when absent)."
  (when (and *foreign-strip-providers*
             surf
             (eq (surface-entry-kind surf) :foreign)
             (not (surface-shaded-p surf))
             (plusp (surface-entry-extra-bottom-inset surf))
             (/= (engine-fullscreen-surface-id (session-engine session)) (surface-entry-id surf)))
    (dolist (p *foreign-strip-providers*)
      (let ((fn (foreign-strip-provider-hit-test-fn p)))
        (when fn
          (let ((hit (funcall fn session surf lx ly)))
            (when hit (return hit))))))))

(defun %foreign-strip-hover (session surf lx ly)
  "Notify registered foreign bottom-strip providers of pointer motion (0 B steady state)."
  (when *foreign-strip-providers*
    (let ((changed nil))
      (dolist (p *foreign-strip-providers*)
        (let ((fn (foreign-strip-provider-hover-fn p)))
          (when (and fn (funcall fn session surf lx ly))
            (setf changed t))))
      changed)))

(defun %foreign-strip-click (session surf lx ly button mods)
  "Dispatch a pointer button press to registered foreign bottom-strip providers."
  (when (and *foreign-strip-providers*
             surf
             (eq (surface-entry-kind surf) :foreign)
             (not (surface-shaded-p surf))
             (plusp (surface-entry-extra-bottom-inset surf))
             (/= (engine-fullscreen-surface-id (session-engine session)) (surface-entry-id surf)))
    (dolist (p *foreign-strip-providers*)
      (let ((fn (foreign-strip-provider-click-fn p)))
        (when (and fn (funcall fn session surf lx ly button mods))
          (return t))))))

(defun %foreign-strip-scroll (session surf lx ly delta)
  "Dispatch a pointer scroll event to registered foreign bottom-strip providers."
  (when (and *foreign-strip-providers*
             surf
             (eq (surface-entry-kind surf) :foreign)
             (not (surface-shaded-p surf))
             (plusp (surface-entry-extra-bottom-inset surf))
             (/= (engine-fullscreen-surface-id (session-engine session)) (surface-entry-id surf)))
    (dolist (p *foreign-strip-providers*)
      (let ((fn (foreign-strip-provider-scroll-fn p)))
        (when (and fn (funcall fn session surf lx ly delta))
          (return t))))))

(defun %sync-foreign-ssd-frames (session &key force)
  "Render unified 5px Motif SSD frames for active foreign Wayland surfaces (0 B GC steady state)."
  (when (session-minimal-p session)
    (return-from %sync-foreign-ssd-frames nil))
  (let* ((eng (session-engine session))
         (backend (session-backend session))
         (th (active-theme))
         (foc-id (engine-focused-surface-id eng))
         (hl-id (engine-highlighted-surface-id eng))
         (changed nil))
    (loop for i below (engine-surface-count eng) for entry = (engine-surface-at eng i) do
      (when (and (surface-entry-active-p entry) (eq (engine-active-activity eng) (surface-entry-activity entry))
                 (or (surface-shaded-p entry)
                     (and (eq (surface-entry-kind entry) :foreign) (not (surface-client-decorated-p entry)))))
        (let* ((w (max 64 (surface-entry-width entry)))
               (h (if (surface-shaded-p entry) (surface-visible-height entry) (max 48 (surface-entry-height entry))))
               (sfp (generix.windows::%output-scale-fp-for-id eng (surface-entry-output-id entry)))
               (cur-c (surface-entry-chrome-canvas entry))
               (cur-t (surface-entry-chrome-texture-id entry))
               (need-resize (or (not (%surface-matches-p cur-c cur-t w h sfp))
                                (/= (surface-entry-chrome-w entry) w)
                                (/= (surface-entry-chrome-h entry) h))))
          (when (or force need-resize (surface-entry-chrome-dirty-p entry))
            (multiple-value-bind (c ctex recreated-p)
                (ensure-overlay-surface backend cur-c cur-t w h sfp t t)
              (when (or recreated-p need-resize)
                (setf (getf (surface-entry-ext entry) :free-canvas) 'destroy-rgba-canvas
                      (surface-entry-chrome-canvas entry) c
                      (surface-entry-chrome-texture-id entry) ctex
                      (surface-entry-chrome-w entry) w
                      (surface-entry-chrome-h entry) h))
              (let ((sid (surface-entry-id entry))
                    (generix.theme:*force-draw-window-titlebar* (surface-shaded-p entry)))
                (multiple-value-bind (cx cy cw ch menu title zoom close)
                    (draw-window-frame th c w (max 48 (surface-entry-height entry))
                                   (let ((ttl (surface-entry-title entry)))
                                     (if (> (length ttl) 0) ttl (surface-entry-app-id entry)))
                                   :focused-p (= sid foc-id)
                                   :hovered-p (= sid hl-id)
                                   :floating-p (surface-entry-floating-p entry))
                  (declare (ignore cx cy cw ch title))
                  (setf (getf (surface-entry-ext entry) :gadgets)
                        (when (generix.theme:show-window-titlebars-p)
                          (list menu zoom close))))
                (upload-overlay-surface backend ctex c)
                (setf (surface-entry-chrome-dirty-p entry) nil
                      changed t)))))))
    (when changed (engine-mark-dirty eng))
    changed))

(defun %mouse-doc-cache-hit-p (session kind target subtarget probe-p title)
  (and (eq (%session-mouse-doc-kind session) kind)
       (eq (%session-mouse-doc-target session) target)
       (eq (%session-mouse-doc-subtarget session) subtarget)
       (eq (%session-mouse-doc-probe-p session) probe-p)
       (eq (%session-mouse-doc-title session) title)))

(defun %mouse-doc-cache-store (session kind target subtarget probe-p title)
  (setf (%session-mouse-doc-kind session) kind
        (%session-mouse-doc-target session) target
        (%session-mouse-doc-subtarget session) subtarget
        (%session-mouse-doc-probe-p session) probe-p
        (%session-mouse-doc-title session) title))

(defun %resolve-ui-node-tooltip (node)
  "Walk up at most 3 parent levels from NODE to find the nearest non-NIL UI-TOOLTIP (0 B GC).
Returns (VALUES OWNER SPEC)."
  (loop repeat 4
        for cur = node then (generix.ui:ui-parent cur)
        while cur
        do (let ((tip (generix.ui:ui-tooltip cur)))
             (when tip
               (return (values cur tip))))))

(defun %foreign-gadget-kind-at (surf lx ly w)
  "Return :FOREIGN-MENU, :FOREIGN-FLOAT, :FOREIGN-CLOSE, or NIL for surface-local (LX, LY) (0 B GC).
Reads actual drawn :GADGETS rects stored in SURFACE-ENTRY-EXT, falling back to legacy offsets when absent."
  (let ((gadgets (getf (surface-entry-ext surf) :gadgets)))
    (if gadgets
        (let ((menu  (first gadgets))
              (zoom  (second gadgets))
              (close (third gadgets)))
          (flet ((in-rect-p (r)
                   (and (consp r)
                        (let ((rx (first r)) (ry (second r))
                              (rw (third r)) (rh (fourth r)))
                          (and (<= rx lx) (< lx (+ rx rw))
                               (<= ry ly) (< ly (+ ry rh)))))))
            (cond
              ((in-rect-p close) :foreign-close)
              ((in-rect-p zoom)  :foreign-float)
              ((in-rect-p menu)  :foreign-menu)
              (t nil))))
        (cond
          ((and (< ly 31) (>= lx (- w 30))) :foreign-close)
          ((and (< ly 31) (>= lx (- w 54))) :foreign-float)
          ((and (< ly 31) (< lx 30)) :foreign-menu)
          (t nil)))))

(defun %set-mouse-doc-and-peek (fp label left mid right obj ptype sx sy &key (clear-tooltip-p t))
  (front-panel-set-mouse-doc fp label left mid right obj)
  (generix.litho-overlays:note-pointer-hover obj ptype label left mid right sx sy)
  (when clear-tooltip-p
    (generix.litho-overlays:note-widget-tooltip nil nil sx sy)))

(defun %update-mouse-doc-for-point (session sx sy)
  "Update the Front Panel's live Genera Mouse-Documentation Strip and pointer cursor shape.
Caches the resolved target tuple on SESSION so repeated motion over the same target allocates 0 B."
  (let ((fp (session-front-panel session))
        (eng (session-engine session))
        (hud (session-hud session)))
    (when fp
      (let* ((probe-p (not (null (and hud (hud-probe-mode-p hud)))))
             (covered (fullscreen-at-point eng sx sy))
             (sp-box (unless covered (front-panel-subpanel-hit-test fp sx sy)))
             (fp-box (unless (or covered sp-box) (front-panel-hit-test fp sx sy)))
             (tb-box (unless (or covered sp-box fp-box) (%hit-test-boxes *top-bar-hit-boxes* sx sy)))
             (tab-box (unless (or covered sp-box fp-box tb-box) (%hit-test-boxes *tab-bar-hit-boxes* sx sy))))
        (cond
          (probe-p
           (%set-cursor-shape-cached session +hal-cursor-probe+))
          ((or sp-box fp-box tb-box tab-box)
           (%set-cursor-shape-cached session +hal-cursor-pointer+)))
        (cond
          (tab-box
           (let* ((obj (presentation-box-object tab-box))
                  (title (cond
                           ((and (consp obj) (eq (car obj) :tab-close)) (surface-entry-title (cdr obj)))
                           ((typep obj 'surface-entry) (surface-entry-title obj))
                           (t nil))))
             (when (%mouse-doc-cache-hit-p session :tab-box tab-box obj probe-p title)
               (generix.litho-overlays:note-pointer-motion sx sy)
               (return-from %update-mouse-doc-for-point nil))
             (%mouse-doc-cache-store session :tab-box tab-box obj probe-p title)
             (cond
               ((and (consp obj) (eq (car obj) :tab-close))
                (%set-mouse-doc-and-peek fp (format nil "#<CLOSE-TAB ~S>" title)
                                         "Close Window" "Pop Out (Float)" "Super+Right: inspect"
                                         (cdr obj) 'desktop-window sx sy))
               ((typep obj 'surface-entry)
                (%set-mouse-doc-and-peek fp (format nil "#<TAB ~S>" title)
                                         "Switch to Tab" "Pop Out (Float)" "Super+Right: inspect"
                                         obj 'desktop-window sx sy))
               (t
                (%set-mouse-doc-and-peek fp (presentation-box-label tab-box)
                                         "Cycle Layout Mode" "Toggle Tabbed" "Super+Right: inspect"
                                         obj (or (presentation-box-ptype tab-box) 'presentation-object) sx sy)))))
          (sp-box
           (when (%mouse-doc-cache-hit-p session :sp-box sp-box nil probe-p nil)
             (generix.litho-overlays:note-pointer-motion sx sy)
             (return-from %update-mouse-doc-for-point nil))
           (%mouse-doc-cache-store session :sp-box sp-box nil probe-p nil)
           (%set-mouse-doc-and-peek fp (format nil "#<SUBPANEL ~A>" (presentation-box-label sp-box))
                                    "Execute Drawer Item" "Close Drawer" "Super+Right: inspect"
                                    (or (presentation-box-object sp-box) sp-box)
                                    (or (presentation-box-ptype sp-box) 'presentation-object) sx sy))
          (fp-box
           (let ((obj (presentation-box-object fp-box)))
             (when (%mouse-doc-cache-hit-p session :fp-box fp-box obj probe-p nil)
               (generix.litho-overlays:note-pointer-motion sx sy)
               (return-from %update-mouse-doc-for-point nil))
             (%mouse-doc-cache-store session :fp-box fp-box obj probe-p nil)
             (cond
               ((and (consp obj) (eq (first obj) :drawer))
                (%set-mouse-doc-and-peek fp (format nil "#<SUBPANEL ~S>" (second obj))
                                         "Toggle Pop-Up Drawer" "—" "Super+Right: inspect"
                                         obj :drawer sx sy))
               ((eq (presentation-box-ptype fp-box) 'desktop-activity)
                (let ((act (or (engine-find-activity eng obj) obj)))
                  (%set-mouse-doc-and-peek fp (format nil "#<ACTIVITY ~S>" obj)
                                           (format nil "Switch to ~S" obj) "Splice Activity" "Rename / Super+Right: inspect"
                                           act 'desktop-activity sx sy)))
               (t
                (multiple-value-bind (ol l m r) (describe-pointer-actions obj)
                  (%set-mouse-doc-and-peek fp ol l m r obj
                                           (or (presentation-box-ptype fp-box)
                                               (when obj (nth-value 0 (present-object obj))))
                                           sx sy))))))
          (tb-box
           (when (%mouse-doc-cache-hit-p session :tb-box tb-box nil probe-p nil)
             (generix.litho-overlays:note-pointer-motion sx sy)
             (return-from %update-mouse-doc-for-point nil))
           (%mouse-doc-cache-store session :tb-box tb-box nil probe-p nil)
           (%set-mouse-doc-and-peek fp (presentation-box-label tb-box)
                                    "Activate Top Strip Control" "—" "Super+Right: inspect"
                                    (or (presentation-box-object tb-box) tb-box)
                                    (or (presentation-box-ptype tb-box) 'presentation-object) sx sy))
          (t
           (let ((surf (engine-surface-at-point eng sx sy)))
             (if (null surf)
                 (let ((pat (theme-backdrop-pattern (active-theme))))
                   (unless probe-p
                     (%set-cursor-shape-cached session +hal-cursor-default+))
                   (when (%mouse-doc-cache-hit-p session :backdrop pat nil probe-p nil)
                     (return-from %update-mouse-doc-for-point nil))
                   (%mouse-doc-cache-store session :backdrop pat nil probe-p nil)
                   (%set-mouse-doc-and-peek fp (format nil "#<BACKDROP ~S>" pat)
                                            "Desktop Backdrop" "—" "Super+Right: inspect theme"
                                            nil nil sx sy))
                 (let* ((nw (and (eq (surface-entry-kind surf) :native)
                                 (typep (surface-entry-peer surf) 'native-lisp-window)
                                 (surface-entry-peer surf)))
                        (lx (- (the fixnum (truncate sx)) (surface-entry-x surf)))
                        (ly (- (the fixnum (truncate sy)) (surface-entry-y surf))))
                   (when (and nw (typep (native-window-app nw) 'generix.ui:ui-window-app)
                              (not probe-p)
                              (not (generix.windows::native-window-motion-throttled-p nw)))
                     (let ((node (with-native-window-input-guard (session nw :phase :input-hover :motion-p t)
                                   (let ((hit (generix.ui::window-node-at nw sx sy)))
                                     (when hit
                                       (%set-cursor-shape-cached session
                                         (if (typep hit 'generix.ui:ui-text-input) +hal-cursor-text+ +hal-cursor-pointer+))
                                       (let ((sub (when (and (typep hit 'generix.ui::data-row)
                                                             (generix.ui:ui-object-bound-p hit))
                                                    (generix.ui:ui-object hit))))
                                         (when (%mouse-doc-cache-hit-p session :ui-node surf hit probe-p sub)
                                           (generix.litho-overlays:note-pointer-motion sx sy)
                                           (return-from %update-mouse-doc-for-point hit))
                                         (%mouse-doc-cache-store session :ui-node surf hit probe-p sub))
                                       (multiple-value-bind (label left mid right) (generix.ui:ui-mouse-doc hit)
                                         (let* ((uobj (generix.ui:ui-object hit))
                                                (uptype (or (generix.ui:ui-ptype hit)
                                                            (when uobj (nth-value 0 (present-object uobj))))))
                                           (%set-mouse-doc-and-peek fp label left mid right uobj uptype sx sy
                                                                    :clear-tooltip-p nil)))
                                       (multiple-value-bind (tip-owner tip) (%resolve-ui-node-tooltip hit)
                                         (generix.litho-overlays:note-widget-tooltip (or tip-owner hit) tip sx sy)))
                                     hit))))
                       (when node
                         (return-from %update-mouse-doc-for-point node))))
                   (let* ((box (or (when nw (native-window-hit-test nw sx sy))
                                   (%foreign-strip-hit-test session surf lx ly)))
                          (foreign-ssd-p (and (eq (surface-entry-kind surf) :foreign)
                                              (not (surface-client-decorated-p surf))))
                          (w (surface-entry-width surf))
                          (h (surface-entry-height surf))
                          (title (surface-entry-title surf))
                          (fg-kind (when foreign-ssd-p (%foreign-gadget-kind-at surf lx ly w))))
                     (unless probe-p
                       (%set-cursor-shape-cached
                        session
                        (cond
                          ((and box (eq (presentation-box-object box) :code-viewport)) +hal-cursor-text+)
                          (box +hal-cursor-pointer+)
                          ((and nw (< ly 31)) +hal-cursor-pointer+)
                          ((or fg-kind (and foreign-ssd-p (< ly 31))) +hal-cursor-pointer+)
                          (t +hal-cursor-default+))))
                     (multiple-value-bind (kind subtarget)
                         (cond
                           ((and box (eq (presentation-box-object box) :code-viewport)) (values :code-viewport box))
                           ((and box (presentation-box-object box)) (values :box box))
                           (fg-kind (values fg-kind nil))
                           ((and (< ly 30) (not (surface-client-decorated-p surf))) (values :titlebar nil))
                           ((or (< lx 6) (< ly 6) (> lx (- w 7)) (> ly (- h 7))) (values :motif-frame nil))
                           (t (values :surface-body nil)))
                       (when (%mouse-doc-cache-hit-p session kind surf subtarget probe-p title)
                         (generix.litho-overlays:note-pointer-motion sx sy)
                         (return-from %update-mouse-doc-for-point nil))
                       (%mouse-doc-cache-store session kind surf subtarget probe-p title)
                       (case kind
                         (:code-viewport
                          (front-panel-set-mouse-doc fp (format nil "#<EDITOR ~S>" title)
                                                     "Click to Position Cursor" "Paste Clipboard" "Visual / Search" box)
                          (generix.litho-overlays:note-pointer-hover nil nil nil nil nil nil sx sy)
                          (generix.litho-overlays:note-widget-tooltip nil nil sx sy))
                         (:box
                          (let* ((bobj (presentation-box-object box))
                                 (bptype (or (presentation-box-ptype box)
                                             (when bobj (nth-value 0 (present-object bobj))))))
                            (multiple-value-bind (ol l m r) (describe-pointer-actions bobj)
                              (%set-mouse-doc-and-peek fp ol l m r bobj bptype sx sy))))
                         (:foreign-close
                          (%set-mouse-doc-and-peek fp (format nil "#<CLOSE-BTN ~S>" title)
                                                   "Close Window" "Toggle Float" "Super+Right: inspect"
                                                   surf 'desktop-window sx sy))
                         (:foreign-float
                          (%set-mouse-doc-and-peek fp (format nil "#<FLOAT-BTN ~S>" title)
                                                   "Toggle Float / Tile" "Snap Maximize (Super+Up)" "Super+Right: inspect"
                                                   surf 'desktop-window sx sy))
                         (:foreign-menu
                          (%set-mouse-doc-and-peek fp (format nil "#<MENU-BTN ~S>" title)
                                                   "Open Window Menu" "—" "Super+Right: inspect"
                                                   surf 'desktop-window sx sy))
                         (:titlebar
                          (%set-mouse-doc-and-peek fp (format nil "#<TITLEBAR ~S>" title)
                                                   "Focus / Drag to Float & Move" "Toggle Float" "Super+Right: inspect"
                                                   surf 'desktop-window sx sy))
                         (:motif-frame
                          (%set-mouse-doc-and-peek fp (format nil "#<MOTIF-FRAME ~S>" title)
                                                   "Super+Left Drag Move" "Super+Right Drag Resize" "Toggle Float"
                                                   surf 'desktop-window sx sy))
                         (t
                          (multiple-value-bind (ol l m r) (describe-pointer-actions surf)
                            (%set-mouse-doc-and-peek fp ol l m r surf 'desktop-window sx sy)))))))))))))))

(defun workspace-focus-changed-p (eng old-focus old-highlight)
  ;; Native IDs have bit 63 set. Compare machine words; materializing either
  ;; accessor as a generic Lisp integer allocates a bignum on every idle step.
  (declare (type tier1-engine eng) (type (unsigned-byte 64) old-focus old-highlight)
           (optimize (speed 3)))
  (or (/= (engine-focused-surface-id eng) old-focus)
      (/= (engine-highlighted-surface-id eng) old-highlight)))

(defun %sync-side2 (session)
  "Apply side2d events on the compositor thread without allocating when idle."
  (when (generix.side2:side2-poll)
    (generix.side2-ui:side2-flush-attention))
  (let ((win (session-side2-win session)))
    (when win (generix.side2-ui:mission-control-sync (native-window-app win))))
  (dolist (dwin (session-side2-detached-windows session))
    (when (native-window-live-p dwin)
      (generix.side2-ui:mission-control-sync (native-window-app dwin)))))

(defun %sync-native-window-guarded (session nw eng &key force)
  "Sync a single NATIVE-LISP-WINDOW with per-window fault isolation (0 B healthy path).
If rendering signals an error, quarantines NW until reload or FORCE, paints a safe
fallback frame keeping titlebar gadgets live, and returns T so the fallback composites."
  (let ((faulted-cond nil))
    (block done
      (flet ((on-error (c)
               (unless (typep c 'sb-sys:interactive-interrupt)
                 (when (%session-fault-recordable-p session)
                   (ignore-errors (record-compositor-incident session c :render)))
                 (setf faulted-cond c)
                 (return-from done nil))))
        (declare (dynamic-extent #'on-error))
        (handler-bind ((error #'on-error))
          (let ((painted (native-window-sync nw eng :force force)))
            (when (native-window-render-faulted-p nw)
              (setf (native-window-render-faulted-p nw) nil))
            (return-from %sync-native-window-guarded painted)))))
    (when faulted-cond
      (let ((msg (%safe-condition-message faulted-cond)))
        (generix.windows::note-native-window-render-fault nw msg)
        (setf (native-window-dirty-p nw) nil
              (generix.windows::window-painted-theme nw) (theme-generation))
        (%report-session-fault session faulted-cond :phase :render :window nw)
        (ignore-errors (generix.windows::render-native-window-fault-fallback nw eng msg)))
      t)))

(defun session-sync-workspace (session &key force)
  "Re-render only dirty Motif surfaces: cached backdrop, optional top strip, bottom Front Panel,
unified foreign Wayland SSD frames, and native Lisp windows."
  (when (menu-target session)
    (let* ((eng (session-engine session)) (entry (generix.tier1::%find-surface-entry eng (menu-target session))))
      (unless (and entry (eq (engine-active-activity eng) (surface-entry-activity entry)))
        (close-window-menu session))))
  (sync-desktop-menu session force)
  (sync-presentation-menu session force)
  (sync-keymap-overlay session force)
  (validate-input-owners session)
  (%poll-workers session)
  (%sync-side2 session)
  (let ((win (session-workbench-win session)))
    (when win (generix.workbench:workbench-sync (native-window-app win) (session-incidents session))))
  (let* ((eng (session-engine session))
         (changed nil)
         (active-n (loop for i below (engine-surface-count eng) for entry = (engine-surface-at eng i)
                         count (and (surface-entry-active-p entry)
                                    (not (surface-entry-hidden-p entry))
                                    (surface-entry-activity entry))))
         (tgen (theme-generation)))
    (let* ((activities-changed (not (eq (engine-activities eng) (session-last-activities session))))
           (activity-changed (not (eq (engine-active-activity eng) (session-last-activity session))))
           (count-changed (/= active-n (session-last-surface-count session)))
           (theme-changed (/= tgen (%session-last-theme-gen session)))
           (focus-changed (workspace-focus-changed-p eng (%session-last-focused-id session) (%session-last-hl-id session))))
      (when (or activities-changed activity-changed count-changed theme-changed focus-changed)
        (let ((old-foc (%session-last-focused-id session))
              (old-hl (%session-last-hl-id session)))
          (let ((ids (switcher-ids session)))
            (when ids
              (let* ((old (nth (switcher-index session) ids))
                     (live (remove-if-not (lambda (id)
                                            (let ((entry (generix.tier1::%find-surface-entry eng id)))
                                              (and entry (not (surface-parked-p entry))))) ids)))
                (if live
                    (progn (setf (switcher-ids session) live
                                 (switcher-index session) (or (position old live) 0))
                           (draw-switcher session))
                    (finish-switcher session nil)))))
          (let ((focus (focused-entry eng))) (when focus (remember-focus session focus)))
          (when theme-changed (invalidate-ui-layouts session))
          (let ((new-foc (engine-focused-surface-id eng))
                (new-hl (engine-highlighted-surface-id eng)))
            (setf (session-last-activities session) (engine-activities eng)
                  (session-last-activity session) (engine-active-activity eng)
                  (session-last-surface-count session) active-n
                  (%session-last-theme-gen session) tgen
                  (%session-last-focused-id session) new-foc
                  (%session-last-hl-id session) new-hl
                  (engine-chrome-jewel-p eng) (eq (theme-chrome-finish) :jewel-hybrid)
                  (engine-jewel-accent-rgba eng) (theme-jewel-color (engine-active-activity eng)))
            (%invalidate-mouse-doc-cache session)
            (cond
              ((or activity-changed count-changed theme-changed)
               (%mark-all-native-dirty session))
              (t
               (when activities-changed
                 (%mark-bar-dirty session))
               (when (/= old-foc new-foc)
                 (%mark-focus-transition-dirty session old-foc new-foc))
               (when (/= old-hl new-hl)
                 (%mark-focus-transition-dirty session old-hl new-hl))))))))
    (when (%sync-backdrop session :force force)
      (setf changed t))
    (when (and (session-minimal-p session)
               (%sync-minimal-top-bar session))
      (setf changed t))
    (when (/= (engine-top-bar-texture eng) +hal-handle-null+)
      (let* ((tc (session-top-bar-canvas session))
             (panel-out (engine-panel-output eng))
             (tw (if panel-out (output-entry-width panel-out) (if tc (canvas-width tc) (engine-output-width eng))))
             (sfp (%output-clamped-scale-fp panel-out)))
        (unless (%surface-matches-p tc (session-top-bar-tex session) (max 1 tw) 24 sfp)
          (%resize-top-bar session tw)))
      (let ((text (generix.front-panel::sample-top-bar-segments)))
        (unless (eq text (session-segment-text session))
          (setf (session-segment-text session) text (session-top-bar-dirty-p session) t))))
    (when (and (/= (engine-top-bar-texture eng) +hal-handle-null+)
               (or force (session-top-bar-dirty-p session)))
      ;; Share widget polling and status providers, not caches or input geometry.
      (let ((boxes (paint-session-strip session nil)))
        (dolist (strip (fp::extra-strips (session-front-panel session)))
          (setf boxes (nconc boxes (paint-session-strip session strip))))
        (setf *top-bar-hit-boxes* boxes (session-top-bar-dirty-p session) nil changed t)))
    (when (%sync-front-panel session :force force)
      (setf changed t))
    (when (%sync-tab-bar session :force force)
      (setf changed t))
    (when (%sync-notifications session :force force)
      (setf changed t))
    (when (%sync-lock-screen session :force force)
      (setf changed t))
    (when (%sync-overview session :force force)
      (setf changed t))
    (when (%sync-screenshot-overlay session :force force)
      (setf changed t))
    (when (%sync-foreign-ssd-frames session :force force)
      (setf changed t))
    (dolist (p *foreign-strip-providers*)
      (let ((fn (foreign-strip-provider-sync-fn p)))
        (when (and fn (funcall fn session force))
          (setf changed t))))
    (dolist (nw (session-native-windows session))
      (when (and (native-window-live-p nw)
                 (not (surface-entry-hidden-p (window-entry nw)))
                 (not (surface-shaded-p (window-entry nw)))
                 (eq (surface-entry-activity (window-entry nw))
                     (engine-active-activity eng)))
        (unless (or (and (not force) (native-window-render-faulted-p nw))
                    (and (not force) (eq nw (session-workbench-win session))
                         (native-window-dirty-p nw)
                         (generix.side2-ui::defer-workbench-terminal-paint-p nw)))
          (when (%sync-native-window-guarded session nw eng :force force)
            (setf changed t)))))
    changed))

(defun session-sync-hud (session &key force)
  "Re-render and upload the HUD (or unified workspace panes in :WORKSPACE mode)."
  (if (eq (session-workspace-mode session) :workspace)
      (session-sync-workspace session :force force)
      (progn
        (%poll-workers session)
        (let* ((eng (session-engine session))
               (hud (session-hud session))
               (canvas (session-canvas session))
               (active-n (length (engine-list-active-surfaces eng))))
          (when (/= active-n (session-last-surface-count session))
            (setf (session-last-surface-count session) active-n
                  (hud-dirty-p hud) t))
          (when (and (not (quit-confirmation-p session)) (or force (hud-dirty-p hud)))
            (let* ((backend (session-backend session))
                   (r (engine-overlay-rect eng))
                   (w (if canvas (canvas-width canvas) (max 64 (round (aref r 2)))))
                   (h (if canvas (canvas-height canvas) (max 64 (round (aref r 3)))))
                   (sfp (%output-scale-fp-at eng (round (aref r 0)) (round (aref r 1)))))
              (multiple-value-bind (c otex recreated-p)
                  (ensure-overlay-surface backend canvas (session-overlay-tex session) w h sfp t t)
                (when recreated-p
                  (setf (session-canvas session) c
                        (session-overlay-tex session) otex
                        (engine-overlay-texture eng) otex))
                (render-genera-hud c eng
                                   :display-name (session-display-name session)
                                   :hud hud)
                (upload-overlay-surface backend otex c)
                t)))))))

(defmethod generix.shelf:show-actions ((session desktop-session) item &optional x y)
  ;; Resolve again on dispatch. A file can be replaced while the menu is open.
  (labels ((current ()
             (when (and (generix.shelf:available-p session)
                        (member item (generix.shelf:shelf-items (generix.shelf:session-shelf session))))
               (multiple-value-bind (object reason) (generix.shelf:resolve-item item)
                 (unless object
                   (push-notification :app-name "Object Shelf" :summary reason))
                 object))))
    (let ((object (current)) (out (engine-panel-output (session-engine session))))
      (when (and object out)
        (open-presentation-menu session
                                (or x (+ (output-entry-x out) (floor (output-entry-width out) 2)))
                                (or y (+ (output-entry-y out) (floor (output-entry-height out) 2)))
                                object (or (present-object object) 'presentation-object)
                                :label (generix.shelf:item-label item) :shelf-entry item :validate #'current)))))
