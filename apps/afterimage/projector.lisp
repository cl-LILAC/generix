;;;; Render the editor, projector and recorder from a single 16:9 output.
;;;; Even a feedback patch advances exactly once for each produced frame.
(in-package #:generix.afterimage)

(defconstant +stage-width+ 1280)
(defconstant +stage-height+ 720)
(defstruct projection window)

(defclass projector (ui-window-app)
  ((app :initarg :app :reader owner))
  (:default-initargs :title "Afterimage | Projector"))

(defclass projection-screen (ui-node)
  ((app :initarg :app :reader owner))
  (:default-initargs :weight 1 :min-w 32 :min-h 18))

(declaim (ftype function record-frame toggle-record save-still export-program))

(defun clear-history-frames (app)
  (when (last-frame (preview app))
    (canvas-clear (last-frame (preview app)) #x000000ff)
    (shader-view-mark-dirty (preview app))))

(defun draw-output (view c x y w h)
  (with-widget-clip (c x y w h)
    (canvas-fill-rect c x y w h #x000000ff)
    (let ((image (shader-view-canvas view)))
      (when (and image (plusp w) (plusp h))
        (let* ((dw (min w (round (* 16 h) 9))) (dh (min h (round (* 9 w) 16)))
               (dx (+ x (floor (- w dw) 2))) (dy (+ y (floor (- h dh) 2))))
          (blit-bgra-canvas-scaled c image dx dy dw dh))))))

(defmethod ui-render :around ((node display-view) c theme root)
  (if (mirror node)
      (draw-output node c (ui-draw-x node root) (ui-draw-y node root) (ui-w node) (ui-h node))
      (call-next-method)))

(defmethod ui-render ((node projection-screen) c theme root)
  (draw-output (preview (owner node)) c (ui-draw-x node root) (ui-draw-y node root)
               (ui-w node) (ui-h node)))

(defun projection-window-of (app)
  (and (stage app) (projection-window (stage app))))

(defun sync-stage (app)
  ;; A hidden editor need not be laid out to drive an external display.
  ;; Use the same canvas path as UI-SHADER-VIEW and fan out the result.
  (let ((v (preview app)) (win (projection-window-of app)))
    (when (and (stage app) (or (shader-view-dirty-p v) (not (shader-view-canvas v))))
      (let ((prog (shader-view-shader v)) (gpu (gx.shader-hal:egl-shader-available-p)))
        (setf (shader-view-prefer-tier0-p v) nil
              (shader-view-max-width v) (if gpu +stage-width+ 160)
              (shader-view-max-height v) (if gpu +stage-height+ 90))
        (generix.ui::%sv-render-canvas-now v prog +stage-width+ +stage-height+
                                          +canvas-scale-fp-one+ (active-theme))
        (remember-frame v prog (shader-view-backend v) (shader-view-last-error v))
        (ui-invalidate v)
        (when (win:native-window-live-p win)
          (ui-invalidate (ui-app-root (win:native-window-app win))))
        (when (recording app) (record-frame app (shader-view-canvas v))))))
  (shader-view-canvas (preview app)))

(defun start-stage (app)
  (unless (stage app)
    (let ((v (preview app)))
      (generix.ui::%sv-release-tier0 v)
      (setf (stage app) (make-projection) (mirror v) t)
      (shader-view-mark-dirty v)))
  (sync-stage app))

(defun retire-stage (app)
  (when (and (stage app) (not (recording app)) (not (projection-window-of app)))
    (let* ((v (preview app)) (gpu (gx.shader-hal:egl-shader-available-p)))
      (setf (stage app) nil (mirror v) nil
            (shader-view-prefer-tier0-p v)
            (not (find :sampler2d (gx.shader:shader-uniform-specs (shader-view-shader v))
                       :key #'gx.shader:shader-uniform-type))
            (shader-view-max-width v) (if gpu 960 160)
            (shader-view-max-height v) (if gpu 640 100))
      (shader-view-mark-dirty v))))

(defun close-stage (app)
  (let ((win (projection-window-of app)))
    (when (win:native-window-live-p win)
      (invoke-command 'close-window-without-parking (win:window-entry win)))
    (retire-stage app)))

(defmethod win:app-window-closing :before ((screen projector) win)
  (let ((app (owner screen)))
    (when (and win (eq win (projection-window-of app)))
      (setf (projection-window (stage app)) nil)
      (retire-stage app)
      (unless (closed-p app) (rebuild-performance app)))))

(defun full-projector-p (win engine)
  (= (wm:engine-fullscreen-surface-id engine) (wm:surface-entry-id (win:window-entry win))))

(defmethod win:app-render ((screen projector) pane)
  (if (full-projector-p (win:pane-ctx-window pane) (win:pane-ctx-engine pane))
      (progn
        (draw-output (preview (owner screen)) (win:pane-ctx-canvas pane)
                     0 0 (win:pane-ctx-width pane) (win:pane-ctx-height pane))
        (incf (ui-paint-count (ui-app-root screen))))
      (call-next-method)))

(defun move-projector (app &optional initial)
  (let* ((engine (session:session-engine session:*active-session*))
         (win (projection-window-of app)) (entry (win:window-entry win))
         (desk (when initial (find app (session:session-native-windows session:*active-session*)
                                   :key #'win:native-window-app)))
         (from (wm:surface-entry-output-id (if desk (win:window-entry desk) entry)))
         (outputs (wm:engine-list-outputs engine))
         (dest (or (second (member from outputs :key #'wm:output-entry-id)) (first outputs))))
    (cond ((and dest (/= (wm:output-entry-id dest) from))
           (wm:engine-move-to-output engine entry dest)
           (message-line app (format nil "Projector on output ~D | F toggles fullscreen. M moves screens."
                                     (wm:output-entry-id dest))))
          ((not initial) (message-line app "One screen connected. Connect another display and try again.")))))

(defun projector-full (app)
  (let ((win (projection-window-of app)))
    (when win
      (invoke-command 'toggle-fullscreen (win:window-entry win))
      (ui-invalidate (ui-app-root (win:native-window-app win)) :layout t))))

(defmethod win:app-handle-key ((screen projector) win engine kc ks mods state)
  (cond ((or (/= state 1) (logtest mods #x4c)) (call-next-method))
        ((or (= ks #x66) (and (= ks #xff1b) (full-projector-p win engine)))
         (projector-full (owner screen)) t)
        ((= ks #x6d) (move-projector (owner screen)) t)
        ((= ks #x20) (toggle-pause (owner screen)) t)
        (t (call-next-method))))

(defun open-projector (app &key full)
  (let* ((s (or session:*active-session* (error "Projector needs a desktop session")))
         (engine (session:session-engine s)))
    (unwind-protect
         (progn
           (unless (win:native-window-live-p (projection-window-of app))
             (start-stage app)
             (let* ((screen (make-instance 'projector :app app))
                    (win (win:make-native-lisp-window engine screen :title "Afterimage | Projector"
                           :app-id "afterimage-projector" :activity (wm:engine-active-activity engine))))
               (setf (projection-window (stage app)) win)
               (push win (session:session-native-windows s))
               (ui-attach (ui-app-root screen) (make-instance 'projection-screen :app app))
               (wm:engine-set-floating engine (wm:surface-entry-id (win:window-entry win)) t
                                       :width (min 900 (wm:engine-output-width engine))
                                       :height (min 536 (wm:engine-output-height engine)))
               (move-projector app t)))
           (let ((win (projection-window-of app)))
             (session:reveal-window win)
             (when full (projector-full app))
             (rebuild-performance app)
             (message-line app "Projector | F toggles fullscreen. Esc leaves it. M moves screens. Space pauses.")
             win))
      (retire-stage app))))

(defun output-controls (app)
  (let ((open (projection-window-of app)))
    (list
     (row (ui-btn (if open "Close projector" "Projector")
                  (lambda () (with-board-errors ((board app))
                               (if open (close-stage app) (open-projector app))))
                  :primary t :id :projector :hint "Open a clean window, preferring a second screen")
          (ui-btn "Full" (lambda () (with-board-errors ((board app)) (open-projector app :full t)))
                  :id :full :hint "F switches. Escape returns to a window.")
          (ui-btn "Next screen" (lambda () (with-board-errors ((board app))
                                             (if open (move-projector app) (open-projector app))))
                  :id :move-screen)
          (ui-btn (if (recording app) "Stop REC" "Record")
                  (lambda () (with-board-errors ((board app)) (toggle-record app)))
                  :active-fn (lambda () (recording app)) :id :record :hint "Capture the clean picture without audio")
          (ui-btn "Still" (lambda () (with-board-errors ((board app)) (save-still app)))
                  :id :still :hint "Save a PNG of the clean picture")
          (ui-btn "Export" (lambda () (with-board-errors ((board app)) (export-program app)))
                  :id :export :hint "Write GLisp, GLSL and a list of live uniform values")))))
