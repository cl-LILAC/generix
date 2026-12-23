;;;; Window lifetime is the permission boundary. Opening a patch never arms
;;;; it, and the runner doesn't retain an object or resolve a pin.
(in-package #:generix.conductor)

(defclass conductor-app (ui-window-app)
  ((parts :initform (play-a-color) :accessor parts)
   (board :accessor board)
   (selected :initform 3 :accessor selected)
   (undo :initform nil :accessor past) (redo :initform nil :accessor future)
   (confirm :initform nil :accessor confirm)
   (target :initform nil :accessor target)
   (meter :initform nil :accessor meter)
   (editors :initform nil :accessor editors)
   (armed :initform nil :accessor armed)
   (run :initform nil :accessor current-run)
   (busy :initform nil :accessor dispatching-p)
   (closed :initform nil :accessor closed-p))
  (:default-initargs :title "Conductor")
  (:documentation "A visual desktop patch with its own trace and explicit Arm switch."))

(declaim (ftype function refresh clear-gesture fit-board prepare-instruments
                release-instruments detach-editors check-editors drive-instrument
                editor-for-control))

(defun widget (app id) (ui-find-node (ui-app-root app) id))

(defun reveal-board (app)
  (let ((window (find app (session:session-native-windows session:*active-session*)
                      :key #'win:native-window-app)))
    (when window
      (session:reveal-window window)
      (ui-focus (ui-app-root app) (board app)))))

(defun message-line (app text)
  (setf (ui-label-text (widget app :message)) text))

(defmacro with-feedback ((app) &body body)
  `(handler-case (progn ,@body)
     (error (condition) (message-line ,app (princ-to-string condition)) nil)))

(defun studio-call (name &rest args)
  ;; Resolve at use time. Conductor can run standalone, including with an
  ;; older Afterimage package active in the session.
  (let* ((pkg (find-package :generix.afterimage))
         (fn (and pkg (find-symbol name pkg))))
    (unless (and fn (fboundp fn))
      (error "Live controls unavailable. Open Afterimage on a compatible desktop."))
    (apply fn args)))

(defun valid-target-p (descriptor)
  (and descriptor (ignore-errors
                    (studio-call "LIVE-TARGET-VALID-P" (getf descriptor :handle)))))

(defmacro do-studios ((app session &optional (window (gensym "WINDOW"))) &body body)
  `(dolist (,window (session:session-native-windows ,session))
     (let ((,app (win:native-window-app ,window)))
       (when (and (typep ,app 'conductor-app) (not (closed-p ,app))) ,@body))))

(defun same-control-p (a b)
  (and a b (eql (getf a :window-id) (getf b :window-id)) (eql (getf a :id) (getf b :id))))

(defun bound-window (descriptor &key active-only)
  ;; Match a newly enumerated descriptor only to a still-valid handle.
  ;; If two boards have selected the same knob, prefer the one in control.
  (let (candidate)
    (do-studios (app session:*active-session* window)
      (let ((other (target app)))
        (when (and (armed app)
                   (or (and (same-control-p descriptor other) (valid-target-p other))
                       (editor-for-control app descriptor t)))
          (return-from bound-window window))
        (unless active-only
          (when (or (and (same-control-p descriptor other) (valid-target-p other))
                    (editor-for-control app descriptor nil))
            (setf candidate window)))))
    candidate))

(defun target-text (descriptor)
  (if descriptor
      ;; Omit Tier 1's native-surface bit for display only.
      (format nil "~A / ~A  [window ~D]" (getf descriptor :patch)
              (getf descriptor :label) (ldb (byte 63 0) (getf descriptor :window-id)))
      "Choose an Afterimage control"))

(defun require-stopped (app)
  (when (armed app) (error "Click Stop before changing or testing this patch.")))

(defun disarm (app)
  (when (armed app)
    (setf (armed app) nil (meter app) nil)
    (release-instruments app)
    (when (target app)
      (ignore-errors (studio-call "RELEASE-LIVE-TARGET" (getf (target app) :handle))))))

(defun stop-patch (app &key forget)
  (disarm app)
  (when forget (setf (target app) nil) (detach-editors app))
  (setf (current-run app) nil (confirm app) nil)
  (clear-gesture (board app))
  (refresh app))

(defun bind-target (app descriptor)
  (require-stopped app)
  (unless (and (not (closed-p app)) (sh:available-p session:*active-session*)
               (valid-target-p descriptor))
    (error "That patch is no longer open. Choose a live control."))
  (setf (target app) descriptor)
  (refresh app)
  (message-line app "Target selected. Arm to accept new pins."))

(defun reveal-target (app)
  (with-feedback (app)
    (unless (valid-target-p (target app)) (error "Choose a live Afterimage control first."))
    (multiple-value-bind (ok reason)
        (studio-call "REVEAL-LIVE-TARGET" (getf (target app) :handle))
      (unless ok (error "~A" (or reason "Afterimage could not reveal this control."))))))

(defun arm-patch (app)
  (require-stopped app)
  (unless (and (not (closed-p app)) (sh:available-p session:*active-session*))
    (error "The Shelf is unavailable."))
  (let ((plan (graph-order (parts app) :complete t)))
    (when (by-op plan :afterimage)
      (unless (valid-target-p (target app))
        (error "Choose a live control before arming Afterimage."))
      (when (bound-window (target app) :active-only t)
        (error "Another board is listening for this knob. Stop that board first.")))
    ;; Keep the Stop switch in reach even when Arm creates several windows
    ;; or one of the requested instruments could not be opened.
    (when (by-op plan :instrument)
      (unwind-protect (prepare-instruments app plan) (reveal-board app)))
    (stop-patch app)
    (setf (armed app) plan)
    (refresh app)
    (message-line app "Listening for new pins. Pin a swatch on the Shelf to play it.")))

(defun act (app record)
  (case (part-op (reading-node record))
    (:instrument (drive-instrument app record))
    (:notify
     (generix.notifications:push-notification :app-name "Conductor"
       :summary (format nil "Pinned swatch ~A" (reading-label record))))
    (:afterimage
     (multiple-value-bind (ok why)
         (studio-call "DRIVE-LIVE-TARGET" (getf (target app) :handle)
                      (reading-value record) :glide-ms (reading-ms record))
       (unless ok (error "~A" (or why "The target is no longer available.")))))))

(defun trace-status (run live)
  (let* ((last (first (run-records run)))
         (mode (if live "Live" "Test")))
    (cond
      ((null last) "No event.")
      ((filtered-p last)
       (format nil "~A / ~A blocked this branch. ~A.~A" mode (title (reading-node last))
               (reading-label last) (if (run-remaining run) " Step to continue." "")))
      ((run-remaining run)
       (format nil "~A / ~A   ~A    Step to continue." mode (title (reading-node last)) (reading-label last)))
      (live "Pin delivered. Listening for the next one.")
      (t "Test finished. No actions sent."))))

(defun preview-patch (app sample &key single)
  (require-stopped app)
  (unless (and single (current-run app) (run-remaining (current-run app))
               (eql sample (run-sample (current-run app))))
    (setf (current-run app) (start-run (graph-order (parts app) :complete t) sample)))
  (let ((run (current-run app)))
    (if single
        (let ((r (step-run run))) (when r (setf (selected app) (part-id (reading-node r)))))
        (loop while (step-run run)))
    (refresh app)
    (message-line app (trace-status run nil))))

(defun dispatch-pin (app item)
  (when (and (armed app) (not (dispatching-p app)) (not (closed-p app)))
    (setf (dispatching-p app) t)
    (unwind-protect
         (handler-case
             (let* ((rgba (sh:item-color item))
                    (sample (if (typep rgba '(unsigned-byte 32)) rgba :other))
                    (run (start-run (armed app) sample)))
               (setf (current-run app) run)
               (loop for record = (step-run run) while record do (act app record))
               (refresh app)
               (message-line app (trace-status run t)))
           (error (e)
             ;; A stale or occupied target stops only this board. Never route
             ;; to a replacement window or let a receiver break pinning.
             (stop-patch app :forget t)
             (message-line app (format nil "Stopped. ~A" e))))
      (setf (dispatching-p app) nil))))

(defmethod sh:item-pinned :after ((session session:desktop-session) item)
  (do-studios (app session) (dispatch-pin app item)))

(defun clear-private-state (session)
  (do-studios (app session)
    (stop-patch app :forget t)
    (message-line app "Stopped. Choose a target again after unlocking.")))

(defun check-targets (session)
  ;; Only validate already bound handles. Never poll the Shelf or enumerate
  ;; new controls on idle ticks.
  (do-studios (app session)
    (when (editors app) (check-editors app))
    (when (target app)
      (cond ((not (valid-target-p (target app)))
             (stop-patch app :forget t)
             (message-line app "Target closed or replaced. Choose a control again."))
            ((armed app)
             ;; Afterimage alone advances the glide. Repaint only when the
             ;; measured knob changes by a visible fraction of the scale.
             (let* ((level (ignore-errors
                             (studio-call "LIVE-TARGET-LEVEL" (getf (target app) :handle))))
                    (mark (when level (round (* 100 level)))))
               (unless (eql mark (meter app))
                 (setf (meter app) mark)
                 (ui-invalidate (board app)))))))))

(defmethod win:app-window-closing :before ((app conductor-app) window)
  (declare (ignore window))
  (setf (closed-p app) t)
  (disarm app)
  (detach-editors app)
  (setf (current-run app) nil (target app) nil))

(pushnew 'clear-private-state session::*privacy-hooks*)
(session:register-session-poller :conductor 'check-targets)
