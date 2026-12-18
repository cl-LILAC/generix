(in-package #:generix.workbench-eval)

(defstruct (evaluator (:constructor %make-evaluator))
  (lock (sb-thread:make-mutex)) current sandbox (sandbox-mode :bare) closed-p (commands nil))
(defvar *evaluators* (make-hash-table :test #'eq :weakness :key))
(defvar *evaluators-lock* (sb-thread:make-mutex))

(defun make-evaluator (&key (sandbox-mode :bare))
  (check-type sandbox-mode (member :bare :generix))
  (let ((owner (%make-evaluator :sandbox-mode sandbox-mode)))
    (sb-thread:with-mutex (*evaluators-lock*) (setf (gethash owner *evaluators*) t))
    owner))

(defstruct (job (:constructor %make-job))
  owner id target revision (state :running) (generation 0) stop value
  timer deadline remaining thread (wake (sb-thread:make-semaphore)) decision)
(defstruct (desktop-command (:constructor %make-command))
  job function (state :queued) value)

(defvar *live-job* nil "Bound exclusively inside a trusted evaluation.")
(defvar *live-definitions* (make-hash-table :test #'eq :weakness :key :synchronized t))

(defun job-changed-p (job state generation)
  "Cheap observation for the compositor. Construct a snapshot only on change."
  (sb-thread:with-mutex ((evaluator-lock (job-owner job)))
    (or (not (eq state (job-state job))) (/= generation (job-generation job)))))

(defun desktop-commands-pending-p (owner)
  (sb-thread:with-mutex ((evaluator-lock owner)) (not (null (evaluator-commands owner)))))

(defun job-snapshot (job)
  "A consistent read-only model. :OK may contain NIL. Values from :SANDBOX
are printed proxies; :LIVE preserves identity. REVISION is caller supplied."
  (sb-thread:with-mutex ((evaluator-lock (job-owner job)))
    (list :id (job-id job) :target (job-target job) :revision (job-revision job)
          :state (job-state job) :generation (job-generation job)
          :stop (job-stop job) :value (job-value job))))

(defun capture-incident (condition owner phase)
  (worker::capture-incident condition owner phase))

(defmacro with-incident-capture ((sink owner phase) &body body)
  "Place INSIDE the protected form of the compositor's existing unwind guard.
SINK records the snapshot. Ordinary error propagation continues immediately."
  (let ((condition (gensym "CONDITION")))
    `(handler-bind ((error (lambda (,condition)
                             (ignore-errors
                               (funcall ,sink (capture-incident ,condition ,owner ,phase))))))
       ,@body)))

(defun %active-p (job)
  (member (job-state job) '(:running :stopped)))

(defun %receive (job message)
  (let ((owner (job-owner job)) (timer nil))
    (sb-thread:with-mutex ((evaluator-lock owner))
      (when (and (%active-p job) (eql (second message) (job-id job)))
        (case (first message)
          (:stop
           (destructuring-bind (op id generation text incident restarts) message
             (declare (ignore op id))
             (when (> generation (job-generation job))
               ;; Revoke the running timer before exposing this restart ticket.
               (when (job-timer job)
                 (setf timer (shiftf (job-timer job) nil)
                       (job-remaining job) (max 1 (- (job-deadline job) (get-internal-real-time)))))
               (setf (job-state job) :stopped (job-generation job) generation
                     (job-stop job) (list :message text :incident incident :restarts restarts)))))
          (otherwise
           (setf (job-state job) (first message)
                 (job-value job) (third message) (job-stop job) nil)
           (setf timer (shiftf (job-timer job) nil))))))
    (when timer (sb-ext:unschedule-timer timer))))

(defun %await-decision (job stop)
  (%receive job stop)
  (sb-thread:wait-on-semaphore (job-wake job))
  (sb-thread:with-mutex ((evaluator-lock (job-owner job)))
    (shiftf (job-decision job) nil)))

(defun %run-live (job source package)
  (unwind-protect
       (catch job
         (let ((*live-job* job))
           (handler-case
               (when (eq (getf (job-snapshot job) :state) :running)
                 (worker::call-evaluation
                  (job-id job) source package (lambda (msg) (%await-decision job msg))
                  (lambda (status value)
                    (when (and (eq status :ok) (zerop (job-generation job))
                               (generix.world:packaged-p))
                      (let ((entry (generix.world::definition-candidate source package value)))
                        (when entry (setf (gethash job *live-definitions*) entry))))
                    (%receive job (list status (job-id job) value)))))
             ((or error sb-c:compiler-error) (c)
               (%receive job (list :err (job-id job) (worker::bounded-print c :escape nil)))))))
    (%receive job (list :disconnected (job-id job) "Live evaluator exited")))
  (values))

(defun %forget-commands (owner job)
  ;; Caller holds OWNER's mutex. A command already executing belongs to the UI.
  (setf (evaluator-commands owner)
        (delete-if (lambda (command)
                     (when (or (null job) (eq job (desktop-command-job command)))
                       (setf (desktop-command-state command) :expired
                             (desktop-command-function command) nil)
                       t))
                   (evaluator-commands owner))))

(defun %invalidate (job reason)
  "Under owner lock, revoke tickets and detach resources. Cleanup runs unlocked."
  (let ((owner (job-owner job)))
    (when (%active-p job)
      (let ((thread (job-thread job))
            (worker (when (eq (job-target job) :sandbox)
                      (shiftf (evaluator-sandbox owner) nil))))
        (setf (job-state job) reason (job-stop job) nil (job-decision job) nil)
        (%forget-commands owner job)
        (sb-thread:signal-semaphore (job-wake job))
        (values t worker thread (shiftf (job-timer job) nil))))))

(defun %release (job worker thread timer)
  (when timer (sb-ext:unschedule-timer timer))
  (when worker (worker::retire-worker worker))
  ;; Interrupt-to-unwind only the revoked job. In trusted code interrupt
  ;; delivery can be deferred; the UI has already dropped its ticket.
  (when (and thread (sb-thread:thread-alive-p thread))
    (sb-thread:make-thread
     (lambda ()
       (ignore-errors
         (sb-thread:interrupt-thread thread
           (lambda () (when (eq *live-job* job) (throw job nil))))))
     :name "Workbench cancel")))

(defun %expire (job reason &optional expected-timer)
  (multiple-value-bind (changed worker thread timer)
      (sb-thread:with-mutex ((evaluator-lock (job-owner job)))
        ;; A timer already dispatched before a stop can run after resume.
        (when (or (null expected-timer) (eq expected-timer (job-timer job)))
          (%invalidate job reason)))
    (when changed (%release job worker thread (unless (eq reason :timed-out) timer)))
    changed))

(defun %arm-job-timer (job)
  ;; Caller holds the evaluator lock. Budget is in monotonic clock ticks.
  (when (job-remaining job)
    (let ((timer nil))
      (setf timer (sb-ext:make-timer (lambda () (%expire job :timed-out timer)) :thread t)
            (job-timer job) timer
            (job-deadline job) (+ (get-internal-real-time) (job-remaining job)))
      (sb-ext:schedule-timer timer (/ (job-remaining job) internal-time-units-per-second)))))

(defun cancel-job (job) (%expire job :cancelled))

(defun submit-evaluation (owner source &key (target :sandbox) (package "CL-USER")
                                         revision (timeout 60))
  "Submit one evaluation per owner. A sandbox persists until reset, cancelled,
disconnected or closed. TIMEOUT counts running seconds, excluding debugger stops. NIL disables it."
  (check-type source string)
  (setf package (etypecase package (package (package-name package))
                                  (symbol (symbol-name package)) (string package)))
  (check-type target (member :sandbox :live))
  (when timeout (check-type timeout (real (0))))
  (let ((job (%make-job :owner owner :id (worker::next-job-id) :target target :revision revision))
        (failed-timer nil))
    (sb-thread:with-mutex ((evaluator-lock owner))
      (when (evaluator-closed-p owner) (error "Evaluator closed"))
      (when (and (evaluator-current owner) (%active-p (evaluator-current owner)))
        (error "An evaluation is already active"))
      (setf (evaluator-current owner) job)
      (handler-case
          (progn
            (when timeout
              (setf (job-remaining job) (ceiling (* timeout internal-time-units-per-second)))
              (%arm-job-timer job))
            (ecase target
              (:sandbox
               (let ((worker (evaluator-sandbox owner)))
                 (unless (and worker (member (worker:worker-status worker) '(:starting :ready)))
                   (when worker (worker:destroy-worker worker))
                   (setf worker (worker:spawn-worker "Workbench" :wait-p nil
                                                    :mode (evaluator-sandbox-mode owner))
                         (evaluator-sandbox owner) worker))
                 (worker::submit-worker-job worker (job-id job) source package
                                            (lambda (msg) (%receive job msg)))))
              (:live
               (setf (job-thread job)
                     (sb-thread:make-thread (lambda () (%run-live job source package))
                                            :name "Workbench live evaluator")))))
        (error (c)
          (setf failed-timer (shiftf (job-timer job) nil)
                (job-state job) :err (job-value job) (worker::bounded-print c :escape nil)))))
    (when failed-timer (sb-ext:unschedule-timer failed-timer))
    job))

(defun resume-job (job id generation index &optional input)
  "Accept a decision once. INPUT for USE-VALUE is one readable Lisp literal,
parsed in the evaluator package with reader evaluation disabled."
  (let ((owner (job-owner job)))
    (sb-thread:with-mutex ((evaluator-lock owner))
      (when (and (eq (job-state job) :stopped) (eql (job-id job) id)
                 (eql (job-generation job) generation) (typep index '(integer 0)))
        (let* ((row (find index (getf (job-stop job) :restarts)
                          :key (lambda (r) (getf r :index))))
               (msg (list :resume id generation index input)))
          (when (case (getf row :input)
                  (:none (null input))
                  (:value (and (stringp input) (<= (length input) 4096))))
            (ecase (job-target job)
              (:sandbox
               (unless (worker::send-worker-decision (evaluator-sandbox owner) msg)
                 (return-from resume-job nil)))
              (:live
               (setf (job-decision job) msg)
               (sb-thread:signal-semaphore (job-wake job))))
            (setf (job-state job) :running (job-stop job) nil)
            (%arm-job-timer job)
            t))))))

(defun %detach (owner reason)
  (let ((job nil) (worker nil) (thread nil) (timer nil))
    (sb-thread:with-mutex ((evaluator-lock owner))
      (when (eq reason :closed) (setf (evaluator-closed-p owner) t))
      (unless (eq reason :cancelled)
        (%forget-commands owner nil))
      (setf job (evaluator-current owner))
      (when (and job (or (not (eq reason :cancelled)) (eq (job-target job) :sandbox)))
        (multiple-value-bind (changed w th tm) (%invalidate job reason)
          (declare (ignore changed)) (setf worker w thread th timer tm))
        (setf (evaluator-current owner) nil))
      (unless worker (setf worker (shiftf (evaluator-sandbox owner) nil))))
    (%release job worker thread timer))
  t)

(defun reset-sandbox (owner) (%detach owner :cancelled))

(defun close-evaluator (owner)
  (%detach owner :closed)
  (sb-thread:with-mutex (*evaluators-lock*) (remhash owner *evaluators*))
  t)

(defun expire-evaluations ()
  "Revoke tickets and queued desktop work at reload. Views can reuse their owners."
  (dolist (owner (sb-thread:with-mutex (*evaluators-lock*)
                   (loop for owner being the hash-keys of *evaluators* collect owner)))
    (%detach owner :reloaded)))

(defun queue-desktop-command (function)
  "From a trusted live job, enqueue a short desktop operation for the UI thread."
  (check-type function function)
  (let* ((job (or *live-job* (error "Outside a live evaluation")))
         (owner (job-owner job)) (command (%make-command :job job :function function)))
    (sb-thread:with-mutex ((evaluator-lock owner))
      (unless (eq (job-state job) :running) (error "Evaluation expired"))
      (when (>= (length (evaluator-commands owner)) 16) (error "Desktop command queue full"))
      (setf (evaluator-commands owner) (nconc (evaluator-commands owner) (list command))))
    command))

(defun command-snapshot (command)
  (sb-thread:with-mutex ((evaluator-lock (job-owner (desktop-command-job command))))
    (values (desktop-command-state command) (desktop-command-value command))))

(defun drain-desktop-commands (owner &key (limit 4))
  "UI entry point. Run up to LIMIT commands outside the model lock."
  (loop repeat limit
        for command = (sb-thread:with-mutex ((evaluator-lock owner)) (pop (evaluator-commands owner)))
        while command
        do (multiple-value-bind (status value)
               (let ((incident nil))
                 (handler-case
                     (with-incident-capture ((lambda (snap) (setf incident snap)) :desktop :command)
                       (values :ok (funcall (desktop-command-function command))))
                   (error () (values :err incident))))
             (sb-thread:with-mutex ((evaluator-lock owner))
               (setf (desktop-command-state command) status (desktop-command-value command) value
                     (desktop-command-function command) nil)))
        count t))

(eval-when (:load-toplevel :execute) (expire-evaluations))
