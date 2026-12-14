;;;; Read-only Switchyard views. The worker returns data, never UI nodes.
(defpackage #:generix.switchyard-app
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:fp #:generix.front-panel))
  (:shadowing-import-from #:generix.json #:json-field)
  (:export #:open-switchyard #:open-switchyard-desk #:make-switchyard-workbench-view
           #:switchyard-workbench-badge #:switchyard-workbench-poll #:switchyard-desk-app #:refresh-switchyard #:*switchyard-source*
           #:sy-host #:sy-lease #:sy-job #:sy-artifact #:sy-id #:sy-name))
(in-package #:generix.switchyard-app)

(defclass sy-record ()
  ((id :initarg :id :reader sy-id) (name :accessor sy-name)
   (details :initform nil :accessor details)))
(defclass sy-host (sy-record) ())
(defclass sy-lease (sy-record) ())
(defclass sy-job (sy-record) ())
(defclass sy-artifact (sy-record) ())
(define-presentation-type sy-host (presentation-object) "Registered host, pool member or Android device.")
(define-presentation-type sy-lease (presentation-object) "Switchyard device ledger entry.")
(define-presentation-type sy-job (presentation-object) "Switchyard compute queue ticket.")
(define-presentation-type sy-artifact (presentation-object) "Switchyard artifact metadata.")
(defmethod present-object ((r sy-record)) (values (class-name (class-of r)) (sy-name r)))
(defmethod inspect-object ((r sy-record) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (cons (format nil "~A   ~A" (sy-id r) (sy-name r))
          (loop for (topic . fields) in (details r) append
            (cons (string-capitalize topic)
                  (loop for (label . value) in fields collect (format nil "~A   ~A" label value)))))))

(defparameter *feeds*
  '((:leases "ledgers" "lease" "list" "--json")
    (:hosts "hosts" "hosts") (:fleet "hosts" "fleet") (:android "devices" "android" "devices")
    (:compute "hosts" "compute" "hosts") (:artifacts "artifacts" "artifact" "list")
    (:jobs "tickets" "compute" "queue")))
(defun cli-source (topic)
  (generix.async:run-bounded-command (cons "switchyard" (cddr (assoc topic *feeds*)))
                                     :timeout 6 :ignore-error-status nil))
(defvar *switchyard-source* 'cli-source
  "Function of a feed keyword returning that list command's JSON text.")
(defvar *desk-windows* nil)
;; Widget callbacks own their controller while the host retains the view.
(defvar *embedded-desks* (make-hash-table :weakness :key))
(defvar *rail-badge* nil)
(defvar *rows* (make-hash-table))
(defvar *errors* (make-hash-table))
(defvar *interned* (make-hash-table :test 'equal :weakness :value))
(defvar *badge* "No data")
(defvar *badge-state* :unknown)
(defvar *next-poll* 0)
(defvar *job* nil)
(defvar *want-desk* nil)
(defstruct fetch full results)

(defun text-value (v)
  (typecase v (null "—") (string v) (number (princ-to-string v)) (otherwise "—")))
(defun lease-state (record)
  (cond ((hash-table-p (json-field record "blocked")) "Blocked")
        ((eq t (json-field (json-field record "current") "suspect")) "Suspect")
        (t (string-capitalize (or (json-field record "state") "unknown")))))

(defun decode-row (topic r)
  ;; Only retain fields used by this desk. In particular host key material,
  ;; deployment configuration and artifact contents do not enter presentations.
  (flet ((f (key) (json-field r key)))
    (multiple-value-bind (type id name fields)
        (ecase topic
          (:hosts (values 'sy-host (f "id") (f "name")
                          (list (cons "Host" (f "id")) (cons "Platform" (f "kind"))
                                (cons "Verification" (json-field (f "verification") "state")))))
          (:fleet (values 'sy-host (f "id") (f "name")
                          (list (cons "Hostname" (f "hostname")) (cons "Kind" (f "kind"))
                                (cons "Observation" (json-field (f "observation") "freshness")))))
          (:android (values 'sy-host (f "device_id") (f "name")
                            (list (cons "Model" (f "model")) (cons "Transport" (f "transport_kind"))
                                  (cons "Connection" (if (eq t (f "online")) "Online" "Offline")))))
          (:compute (values 'sy-host (f "host_id") (f "hostname")
                            (list (cons "CPU threads" (f "logical_cpus")) (cons "Usable MiB" (f "usable_ram_mib"))
                                  (cons "Availability" (if (eq t (f "eligible_now")) "Available" "Unavailable")))))
          (:leases (let ((current (or (f "current") (f "switchyard_lease"))))
                     (values 'sy-lease (or (json-field current "lease_id") (f "device")) (f "device")
                             (list (cons "State" (lease-state r)) (cons "Owner" (json-field current "owner"))
                                   (cons "Scope" (json-field current "scope"))))))
          (:jobs (let ((id (or (f "ticket_id") (f "id"))))
                   (values 'sy-job id id
                           (list (cons "State" (or (f "status") (f "state")))
                                 (cons "Owner" (f "owner")) (cons "Scope" (f "scope"))))))
          (:artifacts (values 'sy-artifact (f "id") (f "title")
                              (list (cons "Project" (f "project")) (cons "File" (f "filename"))
                                    (cons "Bytes" (f "size_bytes"))))))
      (unless (and (stringp id) (plusp (length id))) (error "Missing ~A identifier" topic))
      (list type id (if (stringp name) name id)
            (loop for (key . val) in fields collect (cons key (text-value val)))))))

(defun fetch-topic (topic source)
  (handler-case
      (let* ((obj (generix.json:parse-json (funcall source topic)))
             (items (generix.json:json-records obj (second (assoc topic *feeds*)))))
        (list topic (loop for item across items collect (decode-row topic item)) nil))
    (error (e) (list topic nil (princ-to-string e)))))

(defun refresh-switchyard (&key (full t))
  "Start one bounded background fetch. Coalesce requests made before it finishes."
  (let ((jobs (and full (plusp (hash-table-count *embedded-desks*)))))
    (cond
      (*job*
       (when (and full (or (not (fetch-full *job*))
                           (and jobs (not (eq :jobs (fetch-full *job*))))))
         (setf *want-desk* t)))
      (t
       (let ((job (make-fetch :full (if jobs :jobs full))) (source *switchyard-source*))
         (setf *job* job)
         (handler-case
             (sb-thread:make-thread
              (lambda ()
                (let ((results (loop for (topic) in *feeds*
                                     when (case topic (:leases t) (:jobs jobs) (t full))
                                       collect (fetch-topic topic source))))
                  (sb-ext:compare-and-swap (fetch-results job) nil results)))
              :name "Switchyard read-only refresh")
           (error (e) (setf *job* nil) (error e)))))))
  nil)

(defun publish-row (topic row)
  (destructuring-bind (type id name fields) row
    (let* ((key (list type id))
           (object (or (gethash key *interned*)
                       (setf (gethash key *interned*) (make-instance type :id id)))))
      (when (or (not (eq topic :compute)) (not (slot-boundp object 'name)))
        (setf (sy-name object) name))
      (let ((section (assoc topic (details object))))
        (if section (setf (cdr section) fields) (push (cons topic fields) (details object))))
      (list* object name (mapcar #'cdr fields)))))

(defun publish-badge ()
  (let ((rows (gethash :leases *rows*)))
    (cond ((gethash :leases *errors*) (setf *badge-state* :unknown *badge* "Offline"))
          (t (let ((held (count "Held" rows :key #'third :test #'equal))
                   (alerts (count-if (lambda (row) (member (third row) '("Blocked" "Suspect") :test #'equal)) rows)))
               (setf *badge-state* (cond ((plusp alerts) :alert) ((plusp held) :held) (t :free))
                     *badge* (if (plusp alerts) (format nil "~D alert" alerts) (format nil "~D held" held))))))))

(defun switchyard-workbench-badge ()
  "Return the cached lease alert/busy count, or the number of fresh fleet hosts."
  *rail-badge*)

(defun publish-rail-badge ()
  (let* ((leases (unless (gethash :leases *errors*) (gethash :leases *rows*)))
         (busy (count-if (lambda (r) (member (third r) '("Blocked" "Suspect" "Held") :test #'equal)) leases))
         (up (unless (gethash :fleet *errors*)
               (count "fresh" (gethash :fleet *rows*) :key #'fifth :test #'string-equal))))
    (setf *rail-badge* (cond ((plusp busy) (format nil "~D BUSY" busy))
                             ((and up (plusp up)) (format nil "~D UP" up))))))

(defparameter *tab-feeds* '((:hosts :fleet :android) (:leases) (:compute) (:artifacts) (:jobs)))
(defclass desk-filter (ui-text-input) ((app :initarg :app :reader filter-app)))
(defclass switchyard-desk-app (ui-window-app)
  ((tabs :accessor desk-tabs) (filter :accessor desk-filter-input)
   (tables :initform nil :accessor desk-tables)
   (status :initform (make-instance 'ui-label) :reader desk-status))
  (:default-initargs :title "Switchyard Desk"))

(defun fleet-rows ()
  (let ((fleet (gethash :fleet *rows*)))
    (append (loop for r in (gethash :hosts *rows*)
                  for observation = (assoc (car r) fleet)
                  collect (list (first r) (second r) "Host" (or (third observation) (third r))
                                (or (fifth observation) (fifth r))))
            (loop for r in fleet unless (assoc (car r) (gethash :hosts *rows*))
                  collect (list (first r) (second r) "Host" (third r) (fifth r)))
            (loop for r in (gethash :android *rows*) collect
              (list (first r) (second r) "Android" (third r) (fifth r))))))

(defun update-desk (app)
  (let ((filter (ui-value (desk-filter-input app))))
    (loop for table in (desk-tables app) for feeds in *tab-feeds*
          for rows = (if (rest feeds) (fleet-rows) (gethash (first feeds) *rows*))
          do (setf (ui-rows table)
                   (remove-if-not (lambda (r) (some (lambda (cell) (search filter cell :test #'char-equal))
                                                    (rest r))) rows)))
    (let ((errors (loop for (topic) in *feeds*
                        when (and (gethash topic *errors*)
                                  (or (not (eq topic :jobs)) (gethash app *embedded-desks*)))
                          collect topic)))
      (setf (ui-label-text (desk-status app))
            (cond (*job* "Refreshing…")
                  (errors (format nil "Unavailable: ~{~(~A~)~^, ~}. Showing last received data." errors))
                  (t "Read-only fleet snapshot"))))))
(defmethod (setf ui-value) :after (value (field desk-filter))
  (when (slot-boundp (filter-app field) 'filter) (update-desk (filter-app field))))

(defun poll-switchyard (fp ticks)
  (when (and *job* (fetch-results *job*))
    (sb-thread:barrier (:read))
    (let ((results (fetch-results *job*)))
      (dolist (result results)
        (destructuring-bind (topic rows error) result
          (setf (gethash topic *errors*) error)
          (unless error (setf (gethash topic *rows*) (loop for r in rows collect (publish-row topic r))))))
      (setf *job* nil)
      (publish-badge)
      (publish-rail-badge)
      (when *want-desk* (setf *want-desk* nil) (refresh-switchyard))
      (mapc #'update-desk *desk-windows*)
      (maphash (lambda (app present) (declare (ignore present)) (update-desk app)) *embedded-desks*)
      (when fp (setf (fp:front-panel-dirty-p fp) t))))
  (when (>= ticks *next-poll*)
    (setf *next-poll* (+ ticks (* 60 internal-time-units-per-second)))
    (let ((has-open-desk (or (not (null *desk-windows*))
                             (plusp (hash-table-count *embedded-desks*)))))
      (when (and (or generix.settings:*auto-save-config-p*
                     (not (eq *switchyard-source* 'cli-source)))
                 (not (and (eq *switchyard-source* 'cli-source)
                           (not has-open-desk)
                           (equal (sb-ext:posix-getenv "WLR_BACKENDS") "headless"))))
        (refresh-switchyard :full has-open-desk)))))
(pushnew 'poll-switchyard generix.session:*panel-pollers*)

(defun switchyard-workbench-poll ()
  "Publish completed snapshots and schedule the next read on the usual cadence."
  (let ((session generix.session:*active-session*))
    (poll-switchyard (and session (generix.session:session-front-panel session)) (get-internal-real-time))))

(defmethod initialize-instance :after ((app switchyard-desk-app) &key embedded on-pop-out)
  (let* ((pages '(("Hosts & Fleet" "Device" "Type" "Host / Model" "Status")
                  ("Leases" "Device" "State" "Owner" "Scope")
                  ("Compute Pool" "Host" "CPU threads" "Usable MiB" "Availability")
                  ("Artifacts" "Artifact" "Project" "File" "Bytes")))
         (pages (if embedded (append pages '(("Jobs" "Ticket" "State" "Owner" "Scope"))) pages))
         (tables (loop for (nil . headers) in pages collect
                       (make-instance 'ui-table :headers headers :action
                                      (lambda (n) (invoke-command 'inspect-anything (ui-value n))))))
         (tabs (make-instance 'ui-tab-view :weight 1 :titles (mapcar #'first pages)
                              :children (loop for table in tables collect
                                              (make-instance 'ui-scroll-view :children (list table)))))
         (filter (make-instance 'desk-filter :app app :weight 1 :value "")))
    (setf (desk-tabs app) tabs (desk-filter-input app) filter (desk-tables app) tables)
    (let* ((refresh (make-instance 'ui-button :label "Refresh" :action
                                   (lambda (n) (declare (ignore n)) (refresh-switchyard) (update-desk app))))
           (toolbar (make-instance 'ui-hstack :gap 6 :children
                                   (list (make-instance 'ui-label :text "Filter") filter refresh)))
           (body (make-instance 'ui-vstack :gap 6 :padding 10 :weight 1 :children
                                (list toolbar tabs (desk-status app)))))
      (when on-pop-out
        (ui-attach toolbar (make-instance 'ui-button :label "POP OUT" :id :pop-out
                                          :action (lambda (n) (declare (ignore n)) (funcall on-pop-out)))))
      (unless embedded (ui-attach (ui-app-root app) body)))
    (if embedded (setf (gethash app *embedded-desks*) t) (push app *desk-windows*))
    (refresh-switchyard)
    (update-desk app)))

(defun make-switchyard-workbench-view (&key on-pop-out)
  "Return an independent fleet desk body. ON-POP-OUT is a nullary callback."
  (let ((app (make-instance 'switchyard-desk-app :embedded t :on-pop-out on-pop-out)))
    (ui-parent (desk-tabs app))))
(defmethod generix.windows:app-window-closing :after ((app switchyard-desk-app) win)
  (declare (ignore win))
  (setf *desk-windows* (delete app *desk-windows*))
  (remhash app *embedded-desks*))
(defmethod generix.windows:app-window-closing :after ((wb generix.workbench:workbench-app) win)
  (declare (ignore win))
  (let ((wb-root (ui-app-root wb))
        (stale nil))
    (maphash (lambda (app present)
               (declare (ignore present))
               (let* ((tabs (and (slot-boundp app 'tabs) (desk-tabs app)))
                      (root (and tabs (ui-root-of tabs))))
                 (when (or (null root) (eq root wb-root))
                   (push app stale))))
             *embedded-desks*)
    (dolist (app stale) (remhash app *embedded-desks*))))
(define-application switchyard-desk (:title "Switchyard Desk" :default-activity :dev)
  "Read-only fleet, lease, compute and artifact browser." (make-instance 'switchyard-desk-app))
(define-command open-switchyard ((object presentation-object)) ()
  "Open the Switchyard fleet desk." (declare (ignore object)) (generix.session:open-session-tool 'switchyard-desk))

(define-command open-switchyard-desk ((object presentation-object)) ()
  "Open the standalone Switchyard fleet desk."
  (open-switchyard object))

(fp:define-panel-instrument :switchyard-leases :after :ai-quota :width 89
  :documentation "Switchyard lease and blocked-device status."
  :render-fn (lambda (inst c x y w h engine fp theme)
               (declare (ignore inst w h engine fp))
               (let ((fg (bevel-ramp-fg (theme-chrome-ramp theme))))
                 (generix.session:draw-panel-text c "LEASES" (+ x 5) (+ y 9) fg)
                 (canvas-fill-rect c (+ x 5) (+ y 28) 9 9
                   (case *badge-state* (:unknown (theme-muted-fg theme)) (:alert (theme-err-fg theme))
                         (:held (theme-warn-fg theme)) (t (theme-ok-fg theme))))
                 (generix.session:draw-panel-text c *badge* (+ x 19) (+ y 29) fg)))
  :click-fn (lambda (inst engine fp) (declare (ignore inst engine fp)) (open-switchyard nil)))
