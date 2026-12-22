(in-package #:generix.screensaver)

(defclass scene-preview (ui-node)
  ((elapsed :initform 0 :accessor preview-elapsed)
   (next-frame :initform 0 :accessor preview-next-frame))
  (:default-initargs :id :preview :weight 1 :min-h 132))

(defmethod ui-render ((node scene-preview) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root))
        (w (ui-w node)) (h (ui-h node)))
    (canvas-stroke-rect canvas x y w h 2 (theme-hairline theme))
    (render-scene canvas (+ x 2) (+ y 2) (- w 4) (- h 4) (preview-elapsed node))))

(defclass screensaver-app (ui-window-app)
  ((preview :initform (make-instance 'scene-preview) :reader preview)
   (controls :accessor controls))
  (:default-initargs :title "Screensaver"))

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

(defmethod initialize-instance :after ((app screensaver-app) &key)
  (let* ((root (ui-app-root app))
         (scene (scene-control :screensaver-scene
                  '((:horizon "Horizon") (:starfield "Starfield") (:ribbons "Ribbons") (:plasma "Plasma"))))
         (speed (scene-control :screensaver-speed '((:slow "Slow") (:normal "Normal") (:fast "Fast"))))
         (delay (scene-control :screensaver-minutes
                  '((0 "Off") (1 "1") (5 "5") (10 "10") (15 "15") (30 "30") (60 "60"))))
         (header (make-instance 'ui-hstack :padding 0 :gap 6
                   :children
                   (list (make-instance 'ui-badge :text "PREVIEW" :led-role :ok :surface :sunken-well)
                         (make-instance 'ui-label :text "Press any key to return."
                                        :weight 1 :color-role :muted)
                         (make-instance 'ui-button :id :full-screen :label "Full screen" :align :center
                                        :min-w 114 :primary t
                                        :on-click (lambda () (invoke-command 'session:start-screensaver nil))))))
         (panel (make-instance 'ui-vstack :padding 10 :gap 8
                  :children (list header (preview app)
                                  (setting-row "Scene" scene)
                                  (setting-row "Speed" speed)
                                  (setting-row "Idle (min)" delay)
                                  (make-instance 'ui-label :color-role :muted :align :center
                                    :text "Use Lock Session for privacy.")))))
    (setf (controls app) (list scene speed delay))
    (ui-attach root (make-instance 'ui-scroll-view :auto-hide-p t :children (list panel)))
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
              (when (>= now (preview-next-frame node))
                (setf (preview-next-frame node) (+ now (floor internal-time-units-per-second 20))
                      (preview-elapsed node) (floor (* now 1000) internal-time-units-per-second))
                ;; Reflect settings changed from the Listener or Settings Studio.
                (dolist (control (controls app))
                  (let ((val (setting-value (ui-id control))))
                    (unless (eql val (ui-value control)) (setf (ui-value control) val))))
                (ui-invalidate node)))))))))

(session:register-session-poller :screensaver-preview 'poll-preview)

(define-application screensaver (:title "Screensaver")
  "Preview classic Lisp animations and choose how long the desktop waits before showing one."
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
  "0.1.0")

(defun screensaver-package-self-check ()
  "Check that the settings panel and screen renderer are available without starting the saver."
  (list :app :screensaver :version (screensaver-package-version)
        :ok (and (fboundp 'render-output)
                 (= 3 (length (controls (make-instance 'screensaver-app)))))))
