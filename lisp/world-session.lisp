;;;; LILAC desktop tools. Child creation runs as the signed-in user in lilac-ctl.
;;;; All UI updates (including application of a source reload) stay on the
;;;; compositor thread. The CLI, tree scan and hostd RPC run on workers.

(in-package #:generix.world)

(declaim (special generix.session:*active-session*))

(defvar *ctl-program* "lilac-ctl")
(defvar *operations* (async:make-async-channel))
(defvar *readiness* (async:make-async-channel))
(defvar *pending-job* nil)
(defvar *armed-action* nil)
(defvar *saved-id* nil)
(defvar *world-message* "Fork to edit this desktop, or resume the matching working tree.")
(defvar *world-revision* 0)
(defvar *world-error-p* nil)
(defvar *history* nil)

(defun announce (title message &key error-p)
  ;; History is bounded and excludes subprocess output, definition text and credentials.
  (setf *world-message* message *world-error-p* error-p)
  (push (list (get-universal-time) title
              (cond (error-p :error) ((search "in progress…" message) :started) (t :ok)))
        *history*)
  (when (nthcdr 100 *history*) (setf (cdr (nthcdr 99 *history*)) nil))
  (incf *world-revision*)
  (when (and (boundp 'generix.session:*active-session*) generix.session:*active-session*)
    (generix.notifications:push-notification
     :app-name "Generix Epoch" :summary title :body message
     :urgency (if error-p :critical :normal) :timeout-ms (if error-p 9000 6000)))
  message)

(defun problem (condition &optional (title "World"))
  (announce title (princ-to-string condition) :error-p t)
  nil)

(defmacro with-world (&body body)
  `(handler-case
       (progn
         (unless (generation-id) (error "World tools require an installed LILAC desktop."))
         ,@body)
     (error (e) (problem e))))

(defun start-operation (title worker &optional (complete #'identity))
  (when *pending-job* (error "~A in progress." (car *pending-job*)))
  ;; The worker may deliver progress immediately. Reserve its identity before
  ;; starting the thread and relinquish the slot if creation fails.
  (setf *pending-job* (cons title complete) *armed-action* nil)
  (let ((thread (handler-case (async:submit-async-job worker :channel *operations* :name title)
                  (error (e) (setf *pending-job* nil) (error e)))))
    (announce title (format nil "~A in progress…" title))
    thread))

(defun poll-world-jobs (session)
  "Publish completed world operations on the UI thread. Idle drains allocate nothing."
  (declare (ignore session))
  (dolist (reply (async:channel-drain *readiness*))
    (if (eq :ok (first reply))
        (announce "World trial ready" (second reply))
        (problem (second reply))))
  (when *pending-job*
    (dolist (reply (async:channel-drain *operations*))
      (let ((job *pending-job*))
        (unwind-protect
             (handler-case
                 (if (eq :ok (first reply))
                     (announce (car job) (funcall (cdr job) (second reply)))
                     (problem (second reply) (car job)))
               (error (e) (problem e (car job))))
          (setf *pending-job* nil))))))

(defun report-trial-ready ()
  "After the first committed standalone frame, report readiness directly from this PID."
  (when (and (packaged-p) (equal "1" (uiop:getenvp "LILAC_WORLD_TRIAL")))
    (async:submit-async-job
     (lambda ()
       (let ((id (generation-id))
             (session (or (uiop:getenvp "XDG_SESSION_ID") (error "Missing trial session ID."))))
         (multiple-value-bind (result ok reason)
             (generix.hostd:hostd-rpc :world-ready :args (list :id id :session-id session))
           (declare (ignore result))
           (unless ok (error "Could not report trial readiness. ~A" reason))
           (format nil "Trial ~A is ready. Confirm in Generix Epoch or wait for the stability check." id))))
     :channel *readiness* :name "World trial readiness")))

(defun ctl (args)
  (multiple-value-bind (out err code truncated)
      (async:run-bounded-command (list* *ctl-program* "world" args)
                                 :timeout 1800 :output-limit 16384 :error-limit 4096)
    (unless (zerop code)
      (error "lilac-ctl world ~A exited ~D. ~A" (first args) code
             (if (plusp (length err)) err out)))
    (when truncated (error "Truncated result. Check World status before retrying."))
    (string-trim '(#\Space #\Tab #\Newline #\Return) out)))

(defun world-app (target)
  (if (typep target 'wb:workbench-app)
      target
      (let ((window (wb::surface-workbench)))
        (when window (generix.windows:native-window-app window)))))

(defvar *epoch-opener* nil)

(defun show-epoch (&optional (page :map))
  (unless *epoch-opener* (error "Load generix/epoch to open the generation manager."))
  (funcall *epoch-opener* :view page))

(define-command open-workbench-world ((target presentation-object)) ()
  "Open the current generation, working tree, LIVE definition review and trial controls."
  (declare (ignore target))
  (handler-case (show-epoch) (error (e) (problem e))))

(define-command world-status ((target presentation-object)) ()
  "Inspect the running desktop generation, local source fork and rollback state."
  (with-world
    (open-workbench-world target)
    (start-operation "World status" (lambda () (ctl '("status"))))))

(define-command world-fork ((target presentation-object)) ()
  "Fork this running generation into a writable local tree. Leave the original unchanged."
  (declare (ignore target))
  (with-world
    (when (zerop (sb-posix:geteuid)) (error "Fork World must run as an unprivileged user."))
    (let ((id (generation-id)))
      (start-operation "Fork World"
        (lambda ()
          (let ((path (absolute-directory (ctl (list "fork" "--id" id)))))
            (unless (and path (equal (truename path) (require-working-root)))
              (error "Fork returned an unexpected directory. Check World status."))
            (format nil "Editing ~A. Reopen any source you opened before forking." path)))))))

(defun check-buffers (root &optional file)
  (flet ((check (b)
           (when (and (ed:buffer-modified-p b) (ed:buffer-pathname b)
                      (or (not file) (equal file (ed:buffer-pathname b)))
                      (uiop:subpathp (ed:buffer-pathname b) root))
             (error "Save the open buffer ~A first." (ed:buffer-name b)))))
    (maphash (lambda (app value)
               (declare (ignore value))
               (mapc #'check (wb::documents app)))
             wb::*live-workbenches*)
    (let* ((session generix.session:*active-session*)
           (editor (and session (generix.session:session-editor-win session))))
      (when (and editor (generix.windows:native-window-live-p editor))
        (mapc #'check (ed:editor-buffers (generix.windows:native-window-app editor)))))))

(define-command save-world ((target presentation-object)) ()
  "Build a new local generation from saved working files and recorded definitions."
  (declare (ignore target))
  (with-world
    (when *pending-review* (error "Record or discard the open LIVE review before saving."))
    ;; The host's default running generation can belong to a different
    ;; session of the same user. Pin the parent checked by this image.
    (let ((base (generation-id)))
      (check-buffers (require-working-root))
      (start-operation "Save World"
        (lambda () (check-id (ctl (list "save" "--base" base))))
        (lambda (id)
          (setf *saved-id* id)
          (format nil "Saved ~A. Start a trial to use it in a fresh session." id))))))

(defun request-switch (operation id)
  (let* ((args (if id (list operation (check-id id)) (list operation)))
         (now (get-internal-real-time)))
    (if (and (equal (car *armed-action*) args) (< now (cdr *armed-action*)))
        (start-operation (format nil "World ~A" operation)
                         (lambda () (format nil "~A Log out and back in to switch." (ctl args))))
        (progn
          (setf *armed-action* (cons args (+ now (* 15 internal-time-units-per-second))))
          (announce "Confirm desktop change"
                    (format nil "Repeat ~{~A~^ ~} within 15 seconds to switch at next login."
                            args))))))

(define-command world-trial ((target presentation-object)) ()
  "Request a trial of TARGET or the last saved generation. Repeat to confirm."
  (with-world
    (request-switch "trial" (or (and (stringp target) target) *saved-id*
                                 (error "Select an installed generation in Generix Epoch.")))))

(define-command world-rollback ((target presentation-object)) ()
  "Return to the known-good desktop or selected generation ID. Repeat to confirm."
  (with-world (request-switch "rollback" (and (stringp target) target))))

(define-command world-confirm ((target presentation-object)) ()
  "Confirm that the running trial is healthy and should be kept."
  (declare (ignore target))
  (with-world (start-operation "Confirm World" (lambda () (ctl '("confirm"))))))

(define-command review-world-definition ((target presentation-object)) ()
  "Preview the last eligible successful LIVE DEFUN or DEFMACRO in Epoch. This writes nothing."
  (declare (ignore target))
  (with-world
    (show-epoch :review)
    (when *pending-review* (error "Record or discard the current review first."))
    (setf *pending-review* (review-definition *latest-definition*))
    (announce "Review LIVE definition"
              (if (review-replacement-p *pending-review*)
                  "This redefines an earlier journal entry. The last definition wins."
                  "Check the complete source for private data before recording."))))

(define-command record-world-definition ((target presentation-object)) ()
  "Append the exact reviewed LIVE source and package to the working tree's journal."
  (declare (ignore target))
  (with-world
    (when *pending-job* (error "Wait for the active World operation to finish."))
    (when *pending-review*
      (let ((root (review-root *pending-review*)))
        (check-buffers root (merge-pathnames *journal-relative* root))))
    (record-definition *pending-review*)
    (when (eq *latest-definition* (review-entry *pending-review*))
      (setf *latest-definition* nil))
    (clear-live-marker)
    (setf *pending-review* nil)
    (announce "LIVE definition recorded" "Journal updated. Use Save World to build a generation.")))

(define-command open-world-journal ((target presentation-object)) ()
  "Inspect or edit the ordered definition source used by Save World."
  (with-world
    (let* ((path (regular-source (require-working-root) *journal-relative* :optional t))
           (app (world-app target)))
      (unless path (error "No journal yet. Review and record a LIVE definition first."))
      (when app
        ;; A record from another editor may have appended since last visit.
        (let ((old (find path (wb::documents app) :key #'ed:buffer-pathname :test #'equal)))
          (when (and old (not (ed:buffer-modified-p old)))
            (setf (wb::documents app) (delete old (wb::documents app)))
            (remhash old (wb::file-versions app))))
        (wb:open-file-at-line app path)))))

(defun install-world-tools ()
  "Drain desktop operations and trial readiness even with no management window."
  (generix.session:register-session-poller :world 'poll-world-jobs))
