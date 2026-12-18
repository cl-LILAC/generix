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

(defun announce (title message &key error-p)
  (setf *world-message* message)
  (incf *world-revision*)
  (when (and (boundp 'generix.session:*active-session*) generix.session:*active-session*)
    (generix.notifications:push-notification
     :app-name "World" :summary title :body message
     :urgency (if error-p :critical :normal) :timeout-ms (if error-p 9000 6000)))
  message)

(defun problem (condition)
  (announce "World" (princ-to-string condition) :error-p t)
  nil)

(defmacro with-world (&body body)
  `(handler-case
       (progn
         (unless (generation-id) (error "World tools require an installed LILAC desktop."))
         ,@body)
     (error (e) (problem e))))

(defun start-operation (title worker &optional (complete #'identity))
  (when *pending-job* (error "~A in progress." (car *pending-job*)))
  (let ((thread (async:submit-async-job worker :channel *operations* :name title)))
    (setf *pending-job* (cons title complete) *armed-action* nil)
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
                     (problem (second reply)))
               (error (e) (problem e)))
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
           (format nil "Trial ~A is ready. Confirm in Workbench → World or wait for the stability check." id))))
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

(define-command open-workbench-world ((target presentation-object)) ()
  "Open the current generation, working tree, LIVE definition review and trial controls."
  (with-world (wb::open-mode target :world)))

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
    (check-buffers (require-working-root))
    (start-operation "Save World"
      (lambda () (check-id (ctl '("save"))))
      (lambda (id)
        (setf *saved-id* id)
        (format nil "Saved ~A. Start a trial to use it in a fresh session." id)))))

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
                                 (error "Enter a trial ID in Workbench → World.")))))

(define-command world-rollback ((target presentation-object)) ()
  "Return to the known-good desktop or selected generation ID. Repeat to confirm."
  (with-world (request-switch "rollback" (and (stringp target) target))))

(define-command world-confirm ((target presentation-object)) ()
  "Confirm that the running trial is healthy and should be kept."
  (declare (ignore target))
  (with-world (start-operation "Confirm World" (lambda () (ctl '("confirm"))))))

(define-command review-world-definition ((target presentation-object)) ()
  "Preview the last eligible successful LIVE DEFUN or DEFMACRO. This writes nothing."
  (with-world
    (open-workbench-world target)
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

;;; The retained view refreshes only after an operation or a new definition.
(defun refresh-world (app)
  (let* ((record (wb::widget app :world-record))
         (status (wb::widget app :world-status))
         (trial (wb::widget app :world-id))
         (work (handler-case (working-root) (error (e) (princ-to-string e))))
         (preview (wb::widget app :world-preview)))
    (setf (ui-label-text status) *world-message*
          (ui-label-text (wb::widget app :world-source))
          (cond ((pathnamep work) (format nil "Working tree  ~A" work))
                (work work)
                (t (format nil "Original source  ~A" (generation-root))))
          (ui-label-text (wb::widget app :world-offer))
          (if *latest-definition*
              (format nil "Latest LIVE definition  ~S" (definition-name *latest-definition*))
              "Evaluate one DEFUN or DEFMACRO in the LIVE Editor or REPL to review it here.")
          (ui-enabled-p record) (not (null *pending-review*))
          (ui-enabled-p (wb::widget app :world-discard)) (not (null *pending-review*))
          (ui-enabled-p (wb::widget app :world-review))
          (and *latest-definition* (not *pending-review*)))
    (when (and *saved-id* (not (eq *saved-id* (third (ui-value record)))))
      (setf (ui-value trial) *saved-id*))
    (ui-rebuild-children preview
      (when *pending-review*
        (loop for line in (uiop:split-string (record-text (review-entry *pending-review*))
                                             :separator '(#\Newline))
              collect (ui-lbl line :font :mono-small))))
    (setf (ui-visible-p preview) (not (null *pending-review*))
          (ui-value record) (list *world-revision* *latest-definition* *saved-id*))
    (ui-invalidate status :layout t)))

(defun poll-world-view (app)
  (let ((seen (ui-value (wb::widget app :world-record))))
    (unless (and (eql (first seen) *world-revision*) (eq (second seen) *latest-definition*))
      (refresh-world app))))

(defun world-body (app)
  (flet ((text (id) (wb::control app 'ui-wrapped-label id :text "" :font :mono-small))
         (button (id label fn)
           (wb::control app 'ui-button id :label label :on-click (lambda () (funcall fn app)))))
    (let ((target (wb::control app 'ui-text-input :world-id :value (or *saved-id* "") :weight 1)))
      (ui-scroll
       (ui-col :gap 8 :padding 6
         (make-instance 'ui-section-card :title (format nil "Desktop  ·  ~A" (generation-id))
           :header-actions (list (button :world-refresh "Status" 'world-status))
           :children
           (list (text :world-source)
                 (ui-row :gap 6 :padding 0
                   (button :world-fork "Fork World" 'world-fork)
                   (ui-btn "Source list" (lambda ()
                                      (with-world
                                        (wb:open-file-at-line app (regular-source
                                                                   (or (working-root) (generation-root))
                                                                   "generix.asd")))))
                   (ui-btn "Reload" (lambda () (invoke-command 'generix.session:reload-generix nil))
                           :hint "Super+Shift+R · Load saved changes into this desktop")
                   (button :world-save "Save World" 'save-world))
                 (make-instance 'ui-wrapped-label
                   :text "Save World builds a local child from files on disk and recorded definitions. Open clients and unsaved buffers stay in this session.")
                 (ui-well (text :world-status))))
         (make-instance 'ui-section-card :title "LIVE definitions"
           :header-actions (list (button :world-journal "Open journal" 'open-world-journal))
           :children
           (list (text :world-offer)
                 (make-instance 'ui-wrapped-label
                   :text "Record only reviewed source. Keep secrets out of the journal. Later definitions override earlier ones.")
                 (wb::control app 'ui-vstack :world-preview :gap 0 :well-p t :visible-p nil)
                 (ui-row :gap 6 :padding 0
                   (button :world-review "Review" 'review-world-definition)
                   (button :world-record "Record" 'record-world-definition)
                   (wb::control app 'ui-button :world-discard :label "Discard review"
                     :on-click (lambda ()
                                 (setf *pending-review* nil)
                                 (announce "World" "Review discarded. Journal unchanged."))))))
         (make-instance 'ui-section-card :title "Trial and recovery"
           :children
           (list (make-instance 'ui-wrapped-label
                   :text "Trial and rollback take effect at the next login. Confirm a healthy trial now or let it pass the stability check.")
                 (ui-row :gap 6 :padding 0
                   (ui-lbl "Trial ID") target
                   (wb::control app 'ui-button :world-trial :label "Trial"
                     :on-click (lambda () (world-trial (ui-value target)))))
                 (ui-row :gap 6 :padding 0
                   (button :world-confirm "Confirm running trial" 'world-confirm)
                   (button :world-rollback "Roll back" 'world-rollback)))))
       :shrink-p t))))

(defun install-world-tools ()
  "Expose the World workspace and nonblocking completion poller in a LILAC desktop."
  (when (packaged-p)
    (generix.session:register-session-poller :world 'poll-world-jobs)
    (wb:define-workbench-mode :world :label "World" :order 42 :icon :workbench
       :description "Edit a local fork, review LIVE definitions and save or restore a generation"
       :body-builder #'world-body :on-enter #'refresh-world :poll-fn #'poll-world-view)))
