;;;; Epoch joins the desktop ledger, the OS provider and Herbarium. It owns no
;;;; second copy of the user's selection. Only the compositor mutates a view.
(defpackage #:generix.epoch
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:world #:generix.world) (#:sm #:generix.service-manager)
                    (#:win #:generix.windows) (#:session #:generix.session)
                    (#:async #:generix.async) (#:host #:generix.hostd)
                    (#:pkgs #:generix.packages))
  (:export #:epoch #:epoch-app #:open-epoch #:epoch-view #:epoch-refresh #:poll-epoch
           #:epoch-package-version #:epoch-package-self-check))

(in-package #:generix.epoch)

(defparameter +pages+ '((:map . "Epoch map") (:local . "Local") (:herbarium . "Herbarium")
                        (:packages . "Packages") (:os . "OS & Btrfs") (:transfer . "Transfer")
                        (:activity . "Activity")))

(defvar *epoch-window* nil)
(defvar *apps* nil)
(defvar *initial-backend* nil)
(defvar *active-approval* nil)
(defvar *builder* "lilac-build")

(defstruct plan title details action (label "Continue"))
(defclass epoch-app (ui-window-app)
  ((backend :initarg :backend :initform *initial-backend* :accessor provider)
   (service :initform nil :accessor service-context)
   (snapshot :initarg :snapshot :initform nil :accessor snapshot)
   (shown :initform nil :accessor shown)             ; desktop being mapped
   (view :initform :map :accessor epoch-view)
   (selection :initform nil :accessor selection)     ; (kind id)
   (before-help :initform nil :accessor before-help)
   (plan :initform nil :accessor pending-plan)
   (inbox :initform (async:make-async-channel) :reader inbox)
   (read-seq :initform 0 :accessor read-seq)
   (loading :initform nil :accessor loading)
   (pending-local :initform nil :accessor pending-local)
   (after-refresh :initform nil :accessor after-refresh)
   (closed :initform nil :accessor closed-p)
   (seen :initform -1 :accessor seen)
   (seen-entry :initform nil :accessor seen-entry)
   (next-update :initform 0 :accessor next-update)
   (message :initform "Reading local selections…" :accessor message)
   (problem :initform nil :accessor problem-p)
   (op-log :initform nil :accessor op-log)
   (verified :initform (make-hash-table :test 'equal) :reader verifications)
   (registries :initform nil :accessor registries)
   (retry-registry :initform nil :accessor retry-registry)
   (channel :initform #+arm64 "desktop/aarch64" #-arm64 "desktop/x86_64" :accessor channel)
   (index :initform nil :accessor releases)
   (registry-status :initform nil :accessor registry-status)
   (local-packages :initform nil :accessor local-packages)
   (remote-packages :initform nil :accessor remote-packages)
   (packages-status :initform nil :accessor packages-status)
   (packages-storage :initform nil :accessor packages-storage)
   (packages-loaded :initform nil :accessor packages-loaded-p)
   (catalog :initform nil :accessor package-catalog)
   (pkg-scope :initform :all :accessor pkg-scope)
   (pkg-folds :initform (make-hash-table :test #'equal) :reader pkg-folds)
   (pkg-search-folds :initform (make-hash-table :test #'equal) :reader pkg-search-folds)
   (transfer :initform :desktop :accessor transfer-kind)
   (source :initform nil :accessor transfer-source)
   (fields :initform (make-hash-table) :reader fields)
   (include-home :initform nil :accessor include-home-p)
   (capture :initform :current :accessor capture)
   (last-browser :initform nil :accessor last-browser)
   (last-inspector :initform nil :accessor last-inspector)
   (replica-peer :initform nil :accessor replica-peer)
   (auto-load :initarg :auto-load :initform t :reader auto-load-p))
  (:default-initargs :title "Generix Epoch")
  (:documentation "A live desktop, registry and OS recovery browser for the current session."))

(setf (documentation 'epoch-view 'function) "Return the currently displayed page of APP.")

(defun data (app key) (getf (snapshot app) key))
(defun ledger (app key) (getf (data app :status) key))
(defun session-generation () (ignore-errors (world:generation-id)))

(defun running (app)
  ;; The host reports one live session for the account. A locked login
  ;; may come first. Only a source checkout lacks its own generation.
  (if (world:packaged-p) (session-generation) (ledger app :running)))

(defun confirmable-trial-p (state id)
  ;; READY-P describes the host's record, even when the UI runs elsewhere.
  (and id (equal id (getf state :trial)) (equal id (getf state :running))
       (getf state :ready-p)))

(defun metadata (row key) (getf (getf row :metadata) key))
(defun by-id (id rows) (find id rows :test #'equal :key (lambda (row) (getf row :id))))
(defun desktop (app &optional (id (shown app))) (by-id id (data app :desktops)))
(defun os-row (app id) (by-id id (data app :snapshots)))
(defun fork-row (app id) (by-id id (data app :forks)))
(defun personal-p (app) (eq (data app :provider) :world))
(defun registry (app) (first (registries app)))
(defun registry-name (app) (getf (registry app) :name))
(defun selected-p (app kind &optional id)
  (and (eq kind (first (selection app))) (equal id (second (selection app)))))
(defun checked-digest-p (string)
  (and (stringp string) (= 64 (length string))
       (every (lambda (c) (find c "0123456789abcdef")) string)))
(defun publishable-p (row)
  ;; Older host tools check the retained archive when publishing. An
  ;; explicit negative answer on newer hosts disables the review entirely.
  (and (checked-digest-p (metadata row :bundle-sha256))
       (getf row :publish-archive-p t)))

(defun shortened (s) (if (and (stringp s) (> (length s) 14)) (subseq s 0 12) (or s "Unknown")))
(defun stamp (time)
  (if (typep time '(integer 1 *))
      (multiple-value-bind (s m h d mo y) (decode-universal-time time)
        (declare (ignore s))
        (format nil "~D-~2,'0D-~2,'0D  ~2,'0D:~2,'0D" y mo d h m))
      "Unknown"))

(defun restore-link (app row)
  ;; Equal human-readable names on two machines never imply an OS match.
  (let* ((id (metadata row :os-snapshot)) (tag (metadata row :os-restore-id))
         (point (os-row app id)))
    (cond ((null id) :none)
          ((null tag) :untracked)
          ((null point) :missing)
          ((not (equal tag (metadata point :restore-id))) :different)
          ((null (metadata point :restore-subvol)) :untracked)
          ((eq (getf point :restore-mode) :missing) :missing)
          (t :matched))))

(defun row-state (row &optional session-id)
  (cond ((getf row :unhealthy-p) "Unhealthy")
        ((getf row :trial-p) "Trial")
        ((and session-id (equal session-id (getf row :id))) "This session")
        ((and session-id (getf row :running-p)) "Host report")
        ((getf row :running-p) "Running")
        ((getf row :active-p) "Selected")
        ((getf row :known-good-p) "Known good")
        (t "Available")))

(defun op-log-stamp ()
  (multiple-value-bind (s m h) (get-decoded-time)
    (format nil "~2,'0D:~2,'0D:~2,'0D" h m s)))

(defun append-op-log (app text &optional (prefix ""))
  "Append one or more lines to APP's bounded operation log (newest last, max 80 lines)."
  (when (and app (stringp text) (plusp (length text)))
    (let ((stamp (op-log-stamp))
          (lines (uiop:split-string text :separator '(#\Newline))))
      (dolist (raw lines)
        (let ((trimmed (string-trim '(#\Return) raw)))
          (when (plusp (length trimmed))
            (push (format nil "[~A] ~A~A" stamp prefix trimmed) (op-log app)))))
      (when (> (length (op-log app)) 80)
        (setf (op-log app) (subseq (op-log app) 0 80)))))
  app)

(defun clear-op-log (app)
  (setf (op-log app) nil))

(defun reason-token (reason)
  (case (car reason)
    (:pkg (format nil "+pkg(~A)" (second reason)))
    (:fork "+fork")
    (:live (let ((n (second reason)))
             (if (and (integerp n) (> n 1))
                 (format nil "+live(~D)" n)
                 "+live")))
    (:pkg-unhealthy (format nil "+pkg-unhealthy(~A)" (second reason)))
    (:unhealthy-world "+unhealthy")
    (:tree-modified "+tree-modified")
    (otherwise (format nil "+~(~A~)" (car reason)))))

(defun row-taint-info (row &optional live-session-p)
  "Return (values status label role) for ROW (:clean, :overlaid, or :tainted)."
  (let* ((status (or (getf row :taint-status) :clean))
         (reasons (copy-list (getf row :taint-reasons))))
    (when (and live-session-p
               (or world::*latest-definition* (plusp world::*live-definition-count*))
               (not (find :live reasons :key #'car)))
      (push (list :live (max 1 world::*live-definition-count*)) reasons)
      (setf status :tainted))
    (let ((tokens (mapcar #'reason-token reasons)))
      (case status
        (:tainted
         (values :tainted
                 (if tokens (format nil "Tainted (~{~A~^, ~})" tokens) "Tainted")
                 :err))
        (:overlaid
         (values :overlaid
                 (if tokens (format nil "Overlaid (~{~A~^, ~})" tokens) "Overlaid")
                 :kw))
        (otherwise (values :clean "Clean" :ok))))))

(defun row-taint-short (row &optional live-session-p)
  "Compact ASCII suffix for list badges & top status tiles, or NIL when clean."
  (multiple-value-bind (status label role) (row-taint-info row live-session-p)
    (declare (ignore label))
    (case status
      (:tainted (values "Tainted" role))
      (:overlaid
       (let* ((pkgs (getf row :overlay-packages))
              (n (length pkgs))
              (fork-p (getf row :fork-p)))
         (values (cond ((and (plusp n) fork-p) (format nil "+~D pkg,+fork" n))
                       ((plusp n) (format nil "+~D pkg" n))
                       (fork-p "+fork")
                       (t "Overlaid"))
                 role)))
      (otherwise (values nil :ok)))))

(defun generation-row (g)
  (list :id (sm:generation-id g) :slot (sm:generation-slot g)
        :description (sm:generation-description g) :status (sm:generation-status g)
        :active-p (sm:generation-active-p g) :trial-p (sm:generation-trial-p g)
        :unhealthy-p (sm:generation-unhealthy-p g) :known-good-p (sm:generation-known-good-p g)
        :created-at (sm:generation-created-at g) :object g))

(defun epoch-command (program arguments timeout &key verify)
  (multiple-value-bind (out err rc truncated)
      (async:run-bounded-command (cons program arguments) :timeout timeout
                                 :output-limit (* 2 1024 1024) :error-limit 4096)
    (when truncated (error "Output exceeded the limit. Inspect the result before retrying."))
    (unless (or (eql 0 rc) (and verify (eql 1 rc) (plusp (length out))))
      (error "~A exited ~D. ~A" (file-namestring program) rc
             (string-trim '(#\Space #\Tab #\Newline) (if (plusp (length err)) err out))))
    out))

(defun ctl (domain args &optional (timeout 30))
  (let* ((verify (and (equal domain "world") (equal (car args) "verify")))
         (reply (sm::%safe-read-cl-init-sexp
                 (epoch-command world::*ctl-program*
                                (append (list domain) args '("--sexp")) timeout :verify verify))))
    (when (and (consp reply) (eq (car reply) :ok))
      (unless (getf reply :ok) (error "~A" (getf reply :error)))
      (setf reply (getf reply :result)))
    (when (and verify (not (member (getf reply :integrity) '(:intact :modified :untracked))))
      (error "No integrity result from the host."))
    reply))

(defun world-ctl (args &optional (timeout 30)) (ctl "world" args timeout))
(defun gen-ctl (args &optional (timeout 30)) (ctl "gen" args timeout))

(defun read-legacy-world ()
  ;; gen-007 hosts have the ledger but no filesystem inspection or approval protocol.
  (let* ((status (world-ctl '("status")))
         (rows (world-ctl '("list")))
         (dir (getf status :work-root)))
    (unless (and dir (listp rows)) (error "The host does not support World operations."))
    (list :status status :desktops rows :snapshots (ignore-errors (ctl "os" '("list")))
          :forks (loop for row in rows for id = (world::check-id (getf row :id))
                       for path = (format nil "~A/~A/" dir id)
                       when (uiop:directory-exists-p path) collect (list :id id :path path))
          :notice "Older host • storage inspection and OS approval need upgraded host tools.")))

(defun read-local (backend)
  "Worker-only inventory. Standalone Generix can still browse signed channels."
  (cond
    ((and (not (typep backend 'sm:mock-service-backend)) (host:hostd-available-p))
     (let* ((result (handler-case (world-ctl '("inventory"))
                      (error (e)
                        (handler-case (read-legacy-world) (error () (error e))))))
            (others (remove :desktop (ignore-errors (gen-ctl '("list")))
                            :key (lambda (row) (getf row :slot)))))
       (unless (and (getf result :status) (listp (getf result :desktops)))
         (error "Incomplete host inventory."))
       (list* :provider :world :slots others result)))
    (t
     (let* ((b (or backend (and (sm:resolve-lilac-init-socket-path)
                                (sm:detect-service-backend :prefer :lilac-init))))
            (slots (and b (mapcar #'generation-row (sm:svc-list-generations b)))))
       (list :provider (if slots :service :offline) :backend b :slots slots
             :notice (if slots "Generation slots from the service supervisor."
                         "No LILAC host connected. Browse Herbarium or publish from a checkout."))))))

(defun field (app name &optional (default "")) (gethash name (fields app) default))
(defun (setf field) (value app name) (setf (gethash name (fields app)) value))

(defun install-inventory (app result)
  (let ((new (getf result :replication)) (old (data app :replication)))
    (unless (and (getf new :home) (equal (getf old :peers) (getf new :peers)))
      (setf (include-home-p app) nil))
    (setf (snapshot app) result))
  (unless (desktop app)
    (setf (shown app) (or (running app) (ledger app :active)
                          (getf (first (data app :desktops)) :id))))
  (when (and (not (eq :checkout (transfer-source app)))
             (not (desktop app (transfer-source app))))
    (setf (transfer-source app) (shown app)))
  (when (and (service-context app) (null (selection app)))
    (let ((match (find (service-context app) (data app :slots) :test #'string-equal
                       :key (lambda (row) (getf row :slot)))))
      (when match (setf (selection app) (list :slot (list (getf match :slot) (getf match :id)))))))
  (when (and (member (epoch-view app) '(:local :map)) (null (selection app)) (shown app))
    (setf (selection app) (list :desktop (shown app))))
  (setf (next-update app) (+ (get-internal-real-time) (* 5 internal-time-units-per-second)))
  result)
