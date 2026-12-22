(in-package #:generix.screensaver)

(define-setting :screensaver-scene keyword :horizon
  "GLisp screensaver name. Unavailable user scenes fall back to Horizon.")
(define-setting :screensaver-speed (member :slow :normal :fast) :normal
  "Playback speed for all screensaver scenes.")
(define-setting :screensaver-uniforms simple-vector #()
  "Saved (scene uniform value) triples for the controls in Screensaver.")

(defparameter *classics* '(:horizon :starfield :ribbons :plasma))

(defun scene-program (name)
  (let ((prog (sh:find-shader name)))
    (if (and prog (eq :screensaver (sh:shader-kind prog)))
        prog
        (sh:find-shader :horizon))))

(defun seconds (ms speed)
  (* (float ms 1f0) (ecase speed (:slow 0.0005) (:normal 0.001) (:fast 0.002))))

(defun adjustable-p (spec)
  (or (eq :bool (sh:shader-uniform-type spec))
      (and (member (sh:shader-uniform-type spec) '(:int :float))
           (realp (sh:shader-uniform-min spec)) (realp (sh:shader-uniform-max spec))
           (< (sh:shader-uniform-min spec) (sh:shader-uniform-max spec)))))

(defun uniform-value (scene spec settings)
  ;; Revalidate against live edits before supplying either renderer.
  (let* ((name (sh:shader-uniform-name spec))
         (saved (find-if (lambda (item)
                           (and (typep item '(cons keyword (cons keyword (cons t null))))
                                (eq (first item) scene) (eq (second item) name)))
                         settings))
         (value (third saved)))
    (cond ((or (null saved) (not (adjustable-p spec))) (sh:shader-uniform-default spec))
          ((eq :bool (sh:shader-uniform-type spec)) (not (null value)))
          ((realp value)
           (let ((n (max (sh:shader-uniform-min spec) (min (sh:shader-uniform-max spec) value))))
             (if (eq :int (sh:shader-uniform-type spec)) (round n) (float n 1f0))))
          (t (sh:shader-uniform-default spec)))))

(defun save-uniform (scene name value)
  (setf (setting-value :screensaver-uniforms)
        (concatenate 'simple-vector (list (list scene name value))
                     (remove-if (lambda (item)
                                  (or (not (typep item '(cons keyword (cons keyword (cons t null)))))
                                      (and (eq (first item) scene) (eq (second item) name))))
                                (setting-value :screensaver-uniforms)))))

;; Keep the two representations paired through live compiles and config reloads.
(defvar *bindings* nil)
(defun scene-bindings (program)
  (let ((settings (setting-value :screensaver-uniforms)) (rev (sh:shader-revision program)))
    (unless (and (eq program (first *bindings*)) (eql rev (second *bindings*))
                 (eq settings (third *bindings*)))
      (let ((cpu nil) (gpu nil))
        (dolist (spec (sh:shader-uniform-specs program))
          (let ((value (uniform-value (sh:shader-name program) spec settings)))
            (push (cons (sh:shader-uniform-name spec) value) cpu)
            (push (list (sh:shader-uniform-glsl-name spec) (sh:shader-uniform-type spec) value) gpu)))
        (setf *bindings* (list program rev settings cpu gpu))))
    (values (fourth *bindings*) (fifth *bindings*))))

(defun render-output (elapsed)
  (let ((prog (scene-program (setting-value :screensaver-scene))))
    (multiple-value-bind (cpu gpu) (scene-bindings prog)
      (values prog (seconds elapsed (setting-value :screensaver-speed)) cpu gpu))))

(setf session:*screensaver-renderer* 'render-output)

(defun render-scene (canvas x y w h elapsed-ms &key (scene (setting-value :screensaver-scene))
                                                   (speed (setting-value :screensaver-speed)))
  "Evaluate the same GLisp shader on CPU in the visible part of CANVAS's rectangle."
  (when (and (plusp w) (plusp h))
    (with-widget-clip (canvas x y w h)
      (multiple-value-bind (left top right bottom) (generix.canvas::%physical-clip-bounds canvas)
        (when (and (< left right) (< top bottom))
          (let* ((prog (scene-program scene)) (stride (canvas-stride canvas))
                 (offset (+ (* top stride) (* 4 left))))
            (sh:render-to-sap prog (canvas-sap canvas) (- right left) (- bottom top) stride
                              :byte-offset offset
                              :format :bgra-premul :time (seconds elapsed-ms speed)
                              :uniforms (scene-bindings prog)
                              :scale (/ (float (canvas-scale-fp canvas) 1f0) 65536f0))))))))

(defclass screensaver-app (ui-window-app)
  ((preview :reader preview :initform
            (make-instance 'ui-shader-view :id :preview :weight 1 :min-h 132
              :max-width 768 :max-height 480 :mouse-enabled-p nil
              :uniform-fn (lambda (node prog theme)
                            (declare (ignore node theme)) (scene-bindings prog))))
   (start :initform (get-internal-real-time) :reader preview-start)
   (backend-label :reader backend-label :initform
                  (make-instance 'ui-badge :text "GLisp" :led-role :ok :surface :sunken-well))
   (next-frame :initform 0 :accessor preview-next-frame)
   (controls :accessor controls)
   (custom :reader custom :initform (make-instance 'ui-vstack :padding 0 :gap 5))
   (sliders :reader sliders :initform (make-instance 'ui-vstack :padding 0 :gap 5))
   (revision :accessor revision :initform -1)
   (registry-size :accessor registry-size :initform -1)
   (settings :accessor settings :initform nil))
  (:default-initargs :title "Screensaver"))

(defmethod win:app-window-closing :before ((app screensaver-app) window)
  (declare (ignore window))
  (destroy-shader-view (preview app)))

(defun setting-row (title control)
  (make-instance 'ui-hstack :padding 0 :gap 8
    :children (list (make-instance 'ui-label :text title :font :ui-bold :min-w 88)
                    control)))

(defun scene-control (name options)
  (make-instance 'ui-segmented-bar :id name :weight 1 :options options
    :value (setting-value name)
    :on-change (lambda (control value)
                 (declare (ignore control))
                 (setf (setting-value name) value))))

(defun uniform-row (app scene spec)
  (let* ((name (sh:shader-uniform-name spec))
         (raw (symbol-name name))
         (title (string-capitalize (substitute #\Space #\- (if (eql 0 (search "U-" raw))
                                                                (subseq raw 2) raw))))
         (value (uniform-value scene spec (setting-value :screensaver-uniforms))))
    (flet ((save (val)
             (save-uniform scene name val)
             ;; Keep the active slider mounted during pointer capture.
             (setf (settings app) (setting-value :screensaver-uniforms))
             (shader-view-mark-dirty (preview app))))
      (setting-row
       title
       (if (eq (sh:shader-uniform-type spec) :bool)
           (make-instance 'ui-segmented-bar :id name :weight 1 :options '((nil "Off") (t "On"))
                          :value value :on-change (lambda (node val) (declare (ignore node)) (save val)))
           (let* ((lo (sh:shader-uniform-min spec)) (hi (sh:shader-uniform-max spec))
                  (integer (eq (sh:shader-uniform-type spec) :int))
                  (step (sh:shader-uniform-step spec))
                  (delta (if (and (realp step) (plusp step)) step
                             (if integer 1 (/ (- hi lo) 100.0))))
                  (n (max 1 (min 1000 (round (- hi lo) delta))))
                  (label (make-instance 'ui-badge :text (princ-to-string value) :min-w 54))
                  (slider (make-instance 'ui-slider :id name :weight 1 :min 0 :max n
                            :value (round (* n (- value lo)) (- hi lo))
                            :action
                            (lambda (node)
                              (let* ((v (+ lo (/ (* (- hi lo) (ui-value node)) n)))
                                     (val (if integer (round v) (float v 1f0))))
                                (setf (ui-label-text label) (format nil (if integer "~D" "~,2F") val))
                                (save val))))))
             (make-instance 'ui-hstack :padding 0 :gap 6 :weight 1 :children (list slider label))))))))

(defun refresh-gallery (app)
  (let ((extra (loop for sh in (sh:shaders-by-kind :screensaver)
                     unless (member (sh:shader-name sh) *classics*)
                       collect (list (sh:shader-name sh) (sh:shader-title sh)))))
    (ui-rebuild-children (custom app)
      (loop while extra collect
        (setting-row "Custom"
          (make-instance 'ui-segmented-bar :weight 1
            :options (loop repeat 4 while extra collect (pop extra))
            :value (setting-value :screensaver-scene)
            :on-change (lambda (node val) (declare (ignore node))
                         (setf (setting-value :screensaver-scene) val))))))
    (setf (registry-size app) (hash-table-count sh:*shaders*))))

(defun sync-preview (app)
  (let* ((node (preview app)) (prog (scene-program (setting-value :screensaver-scene)))
         (scene (sh:shader-name prog)) (rev (sh:shader-revision prog)))
    (when (or (not (eq prog (shader-view-shader node))) (/= (revision app) rev)
              (/= (registry-size app) (hash-table-count sh:*shaders*)))
      (refresh-gallery app)
      (setf (shader-view-shader node) prog (revision app) rev (settings app) nil))
    (unless (eq (settings app) (setting-value :screensaver-uniforms))
      (setf (settings app) (setting-value :screensaver-uniforms))
      (ui-rebuild-children (sliders app)
        (loop for spec in (sh:shader-uniform-specs prog) when (adjustable-p spec)
              collect (uniform-row app scene spec))))
    (dolist (control (controls app))
      (let ((val (if (eq :screensaver-scene (ui-id control)) scene (setting-value (ui-id control)))))
        (unless (eql val (ui-value control)) (setf (ui-value control) val))))))

(defun edit-scene ()
  (invoke-command 'generix.workbench:open-shader-playground
                  (sh:shader-name (scene-program (setting-value :screensaver-scene)))))

(defun remix-scene ()
  ;; Keep the four named originals intact. The copy is live in this image.
  (let* ((prog (scene-program (setting-value :screensaver-scene)))
         (source (sh:shader-source-form prog))
         ;; Workbench also accepts a bare fragment body when editing a preset.
         (form (if (and (consp source) (symbolp (first source))
                        (string-equal (first source) "DEFINE-SHADER"))
                   (copy-tree source)
                   `(sh:define-shader nil
                        (:kind :screensaver :animated-p t
                         :uniforms ,(loop for u in (sh:shader-uniform-specs prog)
                                          collect (list (sh:shader-uniform-name u)
                                                        (sh:shader-uniform-type u)
                                                        :default (sh:shader-uniform-default u)
                                                        :min (sh:shader-uniform-min u)
                                                        :max (sh:shader-uniform-max u)
                                                        :step (sh:shader-uniform-step u))))
                      ,source)))
         (key (loop for i from 1 for candidate = (intern (format nil "REMIX-~D" i) :keyword)
                    unless (sh:find-shader candidate) return candidate))
         (*package* (find-package :glisp))
         (*print-pretty* t) (*print-level* nil) (*print-length* nil) (*print-right-margin* 80))
    (setf (second form) key (getf (third form) :kind) :screensaver
          (getf (third form) :title) (string-capitalize (symbol-name key)))
    (multiple-value-bind (copy ok err) (sh:compile-shader-from-string (write-to-string form :case :downcase))
      (declare (ignore copy))
      (unless ok (error "~A" err)))
    (setf (setting-value :screensaver-scene) key)
    (edit-scene)))

(defmethod initialize-instance :after ((app screensaver-app) &key)
  (let* ((root (ui-app-root app))
         (scene (scene-control :screensaver-scene
                  '((:horizon "Horizon") (:starfield "Starfield") (:ribbons "Ribbons") (:plasma "Plasma"))))
         (speed (scene-control :screensaver-speed '((:slow "Slow") (:normal "Normal") (:fast "Fast"))))
         (delay (scene-control :screensaver-minutes
                  '((0 "Off") (1 "1") (5 "5") (10 "10") (15 "15") (30 "30") (60 "60"))))
         (header (make-instance 'ui-hstack :padding 0 :gap 6
                   :children
                   (list (backend-label app)
                         (make-instance 'ui-button :id :edit-shader :label "Edit Lisp" :on-click #'edit-scene)
                         (make-instance 'ui-button :id :remix :label "Remix" :on-click #'remix-scene)
                         (make-instance 'ui-label :text "" :weight 1)
                         (make-instance 'ui-button :id :full-screen :label "Full screen" :align :center
                                        :min-w 114 :primary t
                                        :on-click (lambda () (invoke-command 'session:start-screensaver nil))))))
         (panel (make-instance 'ui-vstack :padding 10 :gap 8
                  :children (list header (preview app)
                                  (setting-row "Scene" scene) (custom app) (sliders app)
                                  (setting-row "Speed" speed)
                                  (setting-row "Idle (min)" delay)
                                  (make-instance 'ui-label :color-role :muted :align :center
                                    :text "Any key returns. Use Lock Session for privacy.")))))
    (setf (controls app) (list scene speed delay))
    (ui-attach root (make-instance 'ui-scroll-view :auto-hide-p t :children (list panel)))
    (sync-preview app)
    (ui-focus root scene)))

(defun poll-preview (session)
  ;; Only animate the focused preview. Closing or leaving it restores the normal
  ;; desktop wait, and the full-screen path never drives a second preview.
  (let ((eng (session:session-engine session)))
    (unless (or (tier:engine-locked-p eng) (session:session-screensaver-active-p session))
      (dolist (window (session:session-native-windows session))
        (let ((app (win:native-window-app window)))
          (when (and (typep app 'screensaver-app) (win:native-window-live-p window)
                     (eq (win:window-activity window) (tier:engine-active-activity eng))
                     (= (tier:surface-entry-id (win:window-entry window)) (tier:engine-focused-surface-id eng))
                     (not (tier:surface-shaded-p (win:window-entry window))))
            (let ((node (preview app)) (now (get-internal-real-time)))
              (session:limit-session-wait session 50)
              (when (>= now (preview-next-frame app))
                (setf (preview-next-frame app) (+ now (floor internal-time-units-per-second 20))
                      (shader-view-time node) (seconds (floor (* (- now (preview-start app)) 1000)
                                                             internal-time-units-per-second)
                                                      (setting-value :screensaver-speed)))
                (let* ((backend (shader-view-backend node))
                       (label (case backend (:tier0-gpu "GLisp / GPU") (:gles3 "GLisp / ES3")
                                            (:gles2 "GLisp / ES2") (t "GLisp / CPU"))))
                  (unless (equal label (ui-label-text (backend-label app)))
                    (setf (ui-label-text (backend-label app)) label))
                  ;; Keep software previews responsive on large windows.
                  (setf (shader-view-max-width node) (if (eq backend :cpu) 240 768)
                        (shader-view-max-height node) (if (eq backend :cpu) 160 480)))
                (sync-preview app)
                (shader-view-mark-dirty node)))))))))

(session:register-session-poller :screensaver-preview 'poll-preview)

(define-application screensaver (:title "Screensaver")
  "Preview GLisp shaders and choose how long the desktop waits before showing one."
  (make-instance 'screensaver-app))

(define-command open-screensaver ((ignored presentation-object)) ()
  "Open or focus Screensaver settings and the animated preview."
  (declare (ignore ignored))
  (when session:*active-session*
    (session:open-session-tool 'screensaver
      :existing (find-if (lambda (win) (typep (win:native-window-app win) 'screensaver-app))
                         (session:session-native-windows session:*active-session*)))))

(defun screensaver-package-version ()
  "Return the version of the installed Screensaver app."
  "0.2.0")

(defun screensaver-package-self-check ()
  "Check that the settings panel and screen renderer are available without starting the saver."
  (list :app :screensaver :version (screensaver-package-version)
        :ok (and (fboundp 'render-output)
                 (every (lambda (name)
                          (let ((prog (sh:find-shader name)))
                            (and prog (eq :screensaver (sh:shader-kind prog)))))
                        *classics*)
                 (= 3 (length (controls (make-instance 'screensaver-app)))))))
