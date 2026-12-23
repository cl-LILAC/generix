;;;; Window lifetime is the default permission boundary. Opening a patch never
;;;; arms it, and a live run retains only the event snapshot, never a Shelf item.
;;;; Opt-in resident rules are owned by the session and may be attached live.
(in-package #:generix.conductor)

(defstruct module-scope
  mode module-id name inputs outputs parts past future run
  parent-selected parent-selection)

(defstruct lisp-editor-scope
  node-id name input output last-good preview-in preview-out preview-steps preview-error)

(defclass conductor-app (ui-window-app)
  ((parts :initform (play-a-color) :accessor parts)
   (board :accessor board)
   (selected :initform 3 :accessor selected)
   (selection :initform nil :accessor selection)
   (module-view :initform nil :accessor module-view)
   (lisp-edit :initform nil :accessor lisp-edit)
   (lisp-editor :initform nil :accessor lisp-editor)
   (attached-rule :initform nil :accessor attached-rule)
   (show-resident :initform nil :accessor showing-resident-p)
   (selected-rule :initform nil :accessor selected-rule)
   (undo :initform nil :accessor past) (redo :initform nil :accessor future)
   (confirm :initform nil :accessor confirm)
   (target :initform nil :accessor target)
   (meter :initform nil :accessor meter)
   (editors :initform nil :accessor editors)
   (armed :initform nil :accessor armed)
   (listener :initform nil :accessor event-listener)
   (run :initform nil :accessor current-run)
   (runs :initform nil :accessor recent-runs)
   (counter :initform 0 :accessor run-counter)
   (review :initform nil :accessor reviewing)
   (show-runs :initform nil :accessor showing-runs-p)
   (pulses :initform nil :accessor pulses)
   (busy :initform nil :accessor dispatching-p)
   (closed :initform nil :accessor closed-p))
  (:default-initargs :title "Conductor")
  (:documentation "A visual desktop patch with its own trace and explicit Arm switch."))

(declaim (ftype function refresh clear-gesture fit-board prepare-instruments
                release-instruments detach-editors check-editors drive-instrument
                editor-for-control clear-runs remember-run notify-build notify-event
                start-listener activate-listener close-listener poll-listener event-summary
                resident-rules-for-session resident-editor-for-control
                bootstrap-resident-rules dispatch-resident-pin
                pause-resident-rules teardown-resident-session
                check-resident-rules stop-resident-rule detach-window-from-rule
                sync-resident-ui dispatch-resident-event handle-resident-listener-error))

(defun live-owner (app)
  (or (attached-rule app) app))

(defun live-armed (app)
  (armed (live-owner app)))

(defun live-current-run (app)
  (current-run (live-owner app)))

(defun live-recent-runs (app)
  (recent-runs (live-owner app)))

(defun editing-module-p (app)
  (and (module-view app) (eq :edit (module-scope-mode (module-view app)))))

(defun editing-lisp-p (app)
  (not (null (lisp-edit app))))

(defun tracing-module-p (app)
  (and (module-view app) (eq :trace (module-scope-mode (module-view app)))))

(defun active-parts (app)
  (if (module-view app) (module-scope-parts (module-view app)) (parts app)))

(defun selected-ids (app)
  (or (selection app) (when (selected app) (list (selected app)))))

(defun node-selected-p (app node)
  (when node
    (let ((sel (selection app)))
      (if sel
          (member (part-id node) sel)
          (eql (part-id node) (selected app))))))

(defun displayed-run (app)
  (cond ((editing-module-p app) nil)
        ((tracing-module-p app) (module-scope-run (module-view app)))
        (t (or (reviewing app) (live-current-run app)))))

(defun parent-displayed-run (app)
  (or (reviewing app) (live-current-run app)))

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
  (declare (dynamic-extent args))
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
  ;; Also check active resident rules so no second rule can seize their knobs.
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
    (or (resident-editor-for-control session:*active-session* descriptor active-only)
        candidate)))

(defun target-text (descriptor)
  (if descriptor
      ;; Omit Tier 1's native-surface bit for display only.
      (format nil "~A / ~A  [window ~D]" (getf descriptor :patch)
              (getf descriptor :label) (ldb (byte 63 0) (getf descriptor :window-id)))
      "Choose an Afterimage control"))

(defun require-stopped (app)
  (when (live-armed app) (error "Click Stop before changing or testing this patch.")))

(defun require-not-editing-module (app)
  (when (editing-lisp-p app)
    (error "Apply or cancel your Live Lisp edit before continuing."))
  (when (editing-module-p app)
    (error "Apply or cancel your module edits before continuing.")))

(defun drive-level (host descriptor input)
  (let ((handle (getf descriptor :handle)) (hold (reading-hold-ms input)))
    (multiple-value-bind (ok why)
        (studio-call "DRIVE-LIVE-TARGET" handle (reading-value input) :glide-ms (reading-ms input))
      (unless ok (error "~A" (or why "Control unavailable."))))
    (when hold
      ;; Retrigger this handle in place, leaving other branches alone.
      ;; Hold time starts after a glide. Keep the nearest deadline first.
      (let ((end (+ (get-internal-real-time)
                    (round (* (+ (reading-ms input) hold) internal-time-units-per-second) 1000))))
        (setf (pulses host)
              (merge 'list (list (cons end handle))
                     (delete handle (pulses host) :key #'cdr :test #'eq) #'< :key #'car))))))

(defun expire-pulses (host &optional now)
  ;; NIL clears the previous build's indication before its replacement.
  (loop while (and (pulses host) (or (not now) (<= (caar (pulses host)) now)))
        do (ignore-errors (studio-call "RELEASE-LIVE-TARGET" (cdr (pop (pulses host)))))))

(defun disarm (app)
  (when (event-listener app)
    (close-listener (event-listener app))
    (setf (event-listener app) nil))
  (when (armed app)
    (setf (armed app) nil (meter app) nil (pulses app) nil)
    (release-instruments app)
    (when (target app)
      (ignore-errors (studio-call "RELEASE-LIVE-TARGET" (getf (target app) :handle))))))

(defun stop-patch (app &key forget)
  (when (attached-rule app)
    (let ((rule (attached-rule app)))
      (stop-resident-rule session:*active-session* rule :detach-studios t)
      (detach-window-from-rule app :keep-runs (not forget))))
  (disarm app)
  (when forget
    (setf (target app) nil (ui-value (widget app :folder-path)) ""
          (module-view app) nil (lisp-edit app) nil (selection app) nil (showing-resident-p app) nil)
    (detach-editors app)
    (clear-runs app))
  (when (tracing-module-p app)
    (setf (module-view app) nil))
  (setf (current-run app) nil (confirm app) nil)
  (clear-gesture (board app))
  (refresh app))

(defun bind-target (app descriptor)
  (require-stopped app)
  (require-not-editing-module app)
  (unless (and (not (closed-p app)) (sh:available-p session:*active-session*)
               (valid-target-p descriptor))
    (error "That patch is no longer open. Choose a live control."))
  (setf (target app) descriptor)
  (refresh app)
  (message-line app "Target selected. Arm to listen for new events."))

(defun reveal-target (app)
  (with-feedback (app)
    (unless (valid-target-p (target app)) (error "Choose a live Afterimage control first."))
    (multiple-value-bind (ok reason)
        (studio-call "REVEAL-LIVE-TARGET" (getf (target app) :handle))
      (unless ok (error "~A" (or reason "Afterimage could not reveal this control."))))))

(defun arm-patch (app)
  (require-stopped app)
  (require-not-editing-module app)
  (unless (and (not (closed-p app)) (sh:available-p session:*active-session*))
    (error "The desktop is unavailable."))
  (when (attached-rule app)
    (detach-window-from-rule app))
  (let ((plan (graph-order (parts app) :complete t)))
    (when (by-op plan :afterimage)
      (unless (valid-target-p (target app))
        (error "Choose a live control before arming Afterimage."))
      (when (bound-window (target app) :active-only t)
        (error "Another board is listening for this knob. Stop that board first.")))
    (let* ((source (source-node plan))
           (listener (start-listener app source)))
      ;; Validate the selected directory before opening any instruments.
      ;; Failed setup must not leak a descriptor or record helper windows.
      (unwind-protect
           (progn
             (when (by-op plan :instrument)
               (unwind-protect (prepare-instruments app plan) (reveal-board app)))
             (stop-patch app)
             (setf (armed app) plan (reviewing app) nil (showing-runs-p app) nil
                   (showing-resident-p app) nil (module-view app) nil
                   (event-listener app) (activate-listener listener)
                   listener nil))
        (when listener (close-listener listener)))
      (refresh app)
      (message-line app
        (case (part-op source)
          (:build "Listening for MicroBench builds. Run Build in MicroBench.")
          (:pin "Listening for new pins. Pin a swatch on the Shelf to play it.")
          (:folder "Watching this folder. Save or move a file into it. Subfolders stay private.")
          (:timer (format nil "Ticking every ~A. Stop cancels the timer." (param-label source)))
          (t (spec-help (description source))))))))

(defun act (host record)
  (case (part-op (reading-node record))
    (:instrument (drive-instrument host record))
    ((:announce :offer-log) (notify-build host record))
    (:notice (notify-event host record))
    (:notify
     (let ((note (generix.notifications:push-notification
                  :app-name "Conductor" :summary (format nil "Pinned swatch ~A" (reading-label record)))))
       (push (generix.notifications:notification-id note) (run-notifications (current-run host)))))
    (:afterimage (drive-level host (target host) record))))

(defun trace-status (run live)
  (let* ((last (first (run-records run)))
         (mode (if live "Live" "Test")))
    (cond
      ((null last) "No event.")
      ((and (build-result-p (run-sample run)) (not (run-remaining run)))
       (let ((result (run-sample run)))
         (format nil "~A / ~A / ~A   ~A" mode (build-result-project result) (result-label result)
                 (if live "See Runs for the trace and log." "No actions sent."))))
      ((filtered-p last)
       (format nil "~A / ~A blocked this branch. ~A.~A" mode (title (reading-node last))
               (reading-label last) (if (run-remaining run) " Step to continue." "")))
      ((run-remaining run)
       (format nil "~A / ~A   ~A    Step to continue." mode (title (reading-node last)) (reading-label last)))
      ((observation-p (run-sample run))
       (format nil "~A / ~A   ~A" mode (event-summary (run-sample run))
               (if live "See Runs for the trace." "No actions sent.")))
      (live "Pin delivered. Listening for the next one.")
      (t "Test finished. No actions sent."))))

(defun preview-patch (app sample &key single)
  (require-stopped app)
  (require-not-editing-module app)
  (when (tracing-module-p app)
    (setf (module-view app) nil))
  (setf (reviewing app) nil (showing-runs-p app) nil (showing-resident-p app) nil)
  (unless (and single (current-run app) (run-remaining (current-run app))
               (eql sample (run-sample (current-run app))))
    (setf (current-run app) (start-run (graph-order (parts app) :complete t) sample)))
  (let ((run (current-run app)))
    (if single
        (let ((r (step-run run)))
          (when r (setf (selected app) (part-id (reading-node r)) (selection app) nil)))
        (loop while (step-run run)))
    (refresh app)
    (message-line app (trace-status run nil))))

(defun dispatch-event (app sample)
  (when (and (armed app) (not (dispatching-p app)) (not (closed-p app)))
    (setf (dispatching-p app) t)
    (unwind-protect
         (handler-case
             (let ((run (start-run (armed app) sample)))
               ;; Only the most recent build result should light Beacon.
               ;; Desktop pulses instead have independent deadlines per knob.
               (when (build-result-p sample) (expire-pulses app))
               (setf (current-run app) run (run-number run) (incf (run-counter app))
                     (run-time run) (get-universal-time))
               (remember-run app run)
               (loop for record = (step-run run) while record do (act app record))
               (refresh app)
               (unless (or (reviewing app) (tracing-module-p app))
                 (message-line app (trace-status run t))))
           (error (e)
             ;; A stale or occupied target stops only this board. Never route
             ;; to a replacement window or let a receiver break the producer.
             (stop-patch app :forget t)
             (message-line app (format nil "Stopped. ~A" e))))
      (setf (dispatching-p app) nil))))

(defun dispatch-host-event (host sample)
  (if (typep host 'conductor-app)
      (dispatch-event host sample)
      (dispatch-resident-event host sample)))

(defun handle-host-listener-error (host err)
  (if (typep host 'conductor-app)
      (progn (stop-patch host) (message-line host (format nil "Stopped. ~A" err)))
      (handle-resident-listener-error host err)))

(defun dispatch-pin (app item)
  (when (by-op (armed app) :pin)
    (let ((rgba (sh:item-color item)))
      (dispatch-event app (if (typep rgba '(unsigned-byte 32)) rgba :other)))))

(defmethod sh:item-pinned :after ((session session:desktop-session) item)
  (do-studios (app session) (dispatch-pin app item))
  (dispatch-resident-pin session item))

(defun clear-private-state (session)
  (let* ((eng (session:session-engine session))
         (locked (and eng (wm:engine-locked-p eng))))
    (do-studios (app session)
      (cond ((and locked (attached-rule app))
             ;; Keep window attached to the paused resident rule; clear local review state.
             (setf (reviewing app) nil (showing-runs-p app) nil (module-view app) nil)
             (clear-gesture (board app))
             (refresh app)
             (message-line app "Resident rule paused while locked. Logs cleared."))
            (t
             (when (attached-rule app) (detach-window-from-rule app))
             (stop-patch app :forget t)
             (message-line app "Stopped. Choose live controls and folders again after unlocking."))))
    (if locked
        (pause-resident-rules session)
        (teardown-resident-session session))))

(defun check-targets (session)
  ;; Only validate already bound handles. Never poll the Shelf or enumerate
  ;; new controls on idle ticks.
  (bootstrap-resident-rules session)
  (check-resident-rules session)
  (do-studios (app session)
    (when (pulses app) (expire-pulses app (get-internal-real-time)))
    (when (event-listener app)
      (if (sh:available-p session)
          (poll-listener app (event-listener app) (get-internal-real-time))
          (stop-patch app :forget t)))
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
  (if (attached-rule app)
      ;; Closing a window attached to a resident rule leaves the rule running.
      (setf (attached-rule app) nil (reviewing app) nil (module-view app) nil
            (lisp-edit app) nil (selection app) nil)
      (progn
        (disarm app)
        (clear-runs app)
        (detach-editors app)
        (setf (current-run app) nil (target app) nil (module-view app) nil
              (lisp-edit app) nil (selection app) nil (ui-value (widget app :folder-path)) ""))))

(pushnew 'clear-private-state session::*privacy-hooks*)
(session:register-session-poller :conductor 'check-targets)
