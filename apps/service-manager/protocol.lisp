;;;; Generix Service & System Manager — CLOS presentation models, pluggable
;;;; SERVICE-MANAGER-PROTOCOL, unit-name validation, and backend auto-detection.

(defpackage #:generix.service-manager
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:agent #:generix.agentic)
                    (#:async #:generix.async)
                    (#:win #:generix.windows)
                    (#:session #:generix.session)
                    (#:fp #:generix.front-panel))
  (:export
   ;; Domain presentation models
   #:managed-service #:make-managed-service
   #:service-name #:service-display-name #:service-backend-kind
   #:service-state #:service-sub-state #:service-enabled-p
   #:service-pid #:service-description #:service-dependencies
   #:service-memory-bytes #:service-uptime-sec #:service-core-p
   #:service-fault-record #:make-service-fault-record
   #:fault-id #:fault-service-name #:fault-condition-type
   #:fault-message #:fault-restarts #:fault-timestamp
   #:system-generation #:make-system-generation
   #:generation-slot #:generation-id #:generation-description
   #:generation-command #:generation-status #:generation-active-p
   #:generation-known-good-p #:generation-trial-p
   #:generation-unhealthy-p #:generation-created-at
   #:service-log-line #:make-service-log-line
   #:log-line-timestamp #:log-line-level #:log-line-subsystem
   #:log-line-message
   ;; Domain helpers & validation
   #:*core-desktop-services* #:*allowed-power-actions*
   #:core-service-name-p #:safe-service-name-p #:validate-service-name
   #:validate-power-action #:normalize-service-state
   #:format-bytes-compact #:format-uptime-compact
   ;; Backend protocol
   #:service-manager-protocol
   #:svc-backend-kind #:svc-backend-label #:svc-backend-available-p
   #:svc-ping #:svc-list-services
   #:svc-start #:svc-stop #:svc-restart #:svc-enable #:svc-disable
   #:svc-read-logs #:svc-list-faults #:svc-invoke-restart
   #:svc-list-generations #:svc-activate-generation
   #:svc-rollback-generation #:svc-confirm-generation
   #:svc-system-power
   ;; Backend classes & parsers
   #:*service-backend* #:*lilac-init-socket-path*
   #:resolve-lilac-init-socket-path #:detect-service-backend
   #:lilac-init-backend #:lilac-init-socket-path
   #:lilac-init-cli-path #:lilac-init-timeout #:lilac-init-use-cli-fallback-p
   #:lilac-init-rpc
   #:systemd-backend #:systemd-backend-scope
   #:parse-systemctl-list-units #:parse-systemctl-list-unit-files
   #:parse-journalctl-lines
   #:mock-service-backend #:mock-backend-mode #:mock-power-history
   ;; Desktop application & commands
   #:service-manager #:service-manager-app
   #:open-service-manager #:poll-service-manager
   #:svc-app-backend #:svc-app-backend-choice #:svc-app-tab
   #:svc-app-filter #:svc-app-search-query
   #:svc-app-services #:svc-app-filtered-services #:svc-app-selected-service
   #:svc-app-logs #:svc-app-faults #:svc-app-selected-fault
   #:svc-app-generations #:svc-app-selected-generation
   #:svc-app-pending-power-action
   #:svc-app-switch-backend #:svc-app-select-tab #:svc-app-select-filter
   #:svc-app-set-search #:svc-app-refresh #:svc-app-select-service
   #:svc-app-service-action #:svc-app-invoke-fault-restart
   #:svc-app-generation-action
   #:svc-app-arm-power-action #:svc-app-confirm-power-action
   #:svc-app-cancel-power-action
   #:svc-app-inspect #:svc-app-send-to-agent #:svc-app-open-workbench-logs
   #:svc-list-view #:svc-log-view #:svc-fault-list-view #:svc-generation-list-view))

(in-package #:generix.service-manager)

;;; ---------------------------------------------------------------------------
;;; 1. Domain Constants, Validation & Formatting Helpers
;;; ---------------------------------------------------------------------------

(defparameter *core-desktop-services*
  '("iwd" "bluetooth" "pipewire" "wireplumber" "tailscaled" "side2d"
    "syncthing" "dbus-broker" "lisp-de" "generix" "lilac-logd"
    "seatd" "udevd")
  "Canonical base names of key desktop and hardware services highlighted in Core Desktop view.")

(defparameter *allowed-power-actions*
  '(:suspend :hibernate :reboot :poweroff :lock)
  "Strict allowlist of permitted system power actions.")

(defvar *lilac-init-socket-path* "/run/cl-init/control.sock"
  "Default Unix domain socket path for the lilac-init (cl-init) v0 control protocol.")

(defvar *service-backend* nil
  "Optional global default backend instance for GENERIX/SERVICE-MANAGER.")

(defun %strip-service-suffix (name)
  "Strip a trailing \".service\" suffix from NAME (string or symbol), returning a lowercase string."
  (let* ((s (string-downcase
             (typecase name
               (string name)
               (symbol (symbol-name name))
               (t (princ-to-string name)))))
         (len (length s)))
    (if (and (> len 8) (string= ".service" s :start2 (- len 8)))
        (subseq s 0 (- len 8))
        s)))

(defun core-service-name-p (name)
  "Return T when NAME refers to a core desktop/hardware service (ignoring .service suffix)."
  (let ((base (%strip-service-suffix name)))
    (not (null (or (member base *core-desktop-services* :test #'string=)
                   (and (>= (length base) 9) (string= "syncthing" base :end2 9))
                   (and (>= (length base) 8) (string= "pipewire" base :end2 8))
                   (and (>= (length base) 9) (string= "bluetooth" base :end2 9)))))))

(defun safe-service-name-p (name)
  "Return T when NAME is a safe, non-empty service/unit identifier matching [A-Za-z0-9@._:-]+ without a leading hyphen."
  (let ((s (typecase name
             (string name)
             (symbol (string-downcase (symbol-name name)))
             (t nil))))
    (and (stringp s)
         (plusp (length s))
         (<= (length s) 200)
         (not (char= (char s 0) #\-))
         (every (lambda (c)
                  (or (alphanumericp c)
                      (find c "@._:-" :test #'char=)))
                s))))

(defun validate-service-name (name)
  "Validate NAME as a safe service identifier and return its canonical string, or signal an error."
  (let ((s (typecase name
             (string name)
             (symbol (string-downcase (symbol-name name)))
             (t nil))))
    (unless (safe-service-name-p s)
      (error "Invalid service name ~S (allowed characters: A-Z, a-z, 0-9, @, ., _, :, -; cannot start with '-')"
             name))
    s))

(defun validate-power-action (action)
  "Validate ACTION against *ALLOWED-POWER-ACTIONS* and return the keyword, or signal an error."
  (unless (member action *allowed-power-actions* :test #'eq)
    (error "Disallowed power action ~S (allowed: ~S)" action *allowed-power-actions*))
  action)

(defun normalize-service-state (state &optional sub-state)
  "Normalize raw lilac-init or systemd STATE/SUB-STATE strings or keywords into a canonical state keyword."
  (let ((s (string-downcase (cond ((null state) "")
                                  ((symbolp state) (symbol-name state))
                                  ((stringp state) state)
                                  (t (princ-to-string state)))))
        (sub (string-downcase (cond ((null sub-state) "")
                                    ((symbolp sub-state) (symbol-name sub-state))
                                    ((stringp sub-state) sub-state)
                                    (t (princ-to-string sub-state))))))
    (cond
      ((member s '("running" "active") :test #'string=)
       (cond
         ((member sub '("auto-restart" "restarting") :test #'string=) :restarting)
         ((member sub '("start" "start-pre" "start-post" "starting") :test #'string=) :starting)
         ((member sub '("stop" "stop-sigterm" "stop-sigkill" "stopping") :test #'string=) :stopping)
         ((string= sub "exited") :running)
         ((string= sub "dead") :stopped)
         ((string= sub "failed") :failed)
         (t :running)))
      ((member s '("starting" "activating" "reloading") :test #'string=) :starting)
      ((member s '("stopping" "deactivating") :test #'string=) :stopping)
      ((member s '("stopped" "inactive" "disabled" "dead") :test #'string=) :stopped)
      ((member s '("failed" "error") :test #'string=) :failed)
      ((string= s "degraded") :degraded)
      ((member s '("restarting" "backoff" "auto-restart") :test #'string=) :restarting)
      (t :unknown))))

(defun format-bytes-compact (bytes)
  "Format integer BYTES into a compact human-readable string (e.g. \"18.4 MiB\"), or \"--\"."
  (cond
    ((or (null bytes) (not (integerp bytes)) (minusp bytes)) "--")
    ((< bytes 1024) (format nil "~D B" bytes))
    ((< bytes (* 1024 1024)) (format nil "~,1F KiB" (/ bytes 1024.0)))
    ((< bytes (* 1024 1024 1024)) (format nil "~,1F MiB" (/ bytes 1048576.0)))
    (t (format nil "~,2F GiB" (/ bytes 1073741824.0)))))

(defun format-uptime-compact (seconds)
  "Format integer uptime SECONDS into a compact string (e.g. \"2h 14m\", \"3d 4h\"), or \"--\"."
  (cond
    ((or (null seconds) (not (integerp seconds)) (minusp seconds)) "--")
    ((< seconds 60) (format nil "~Ds" seconds))
    ((< seconds 3600) (format nil "~Dm ~Ds" (floor seconds 60) (mod seconds 60)))
    ((< seconds 86400)
     (multiple-value-bind (h rem) (floor seconds 3600)
       (format nil "~Dh ~Dm" h (floor rem 60))))
    (t
     (multiple-value-bind (d rem) (floor seconds 86400)
       (format nil "~Dd ~Dh" d (floor rem 3600))))))

(defun resolve-lilac-init-socket-path (&optional explicit-path)
  "Resolve the lilac-init Unix socket path from EXPLICIT-PATH, LILAC_INIT_SOCKET env var, or *LILAC-INIT-SOCKET-PATH*."
  (or (and (stringp explicit-path) (plusp (length explicit-path)) explicit-path)
      (let ((env (uiop:getenvp "LILAC_INIT_SOCKET")))
        (and (stringp env) (plusp (length env)) env))
      *lilac-init-socket-path*
      "/run/cl-init/control.sock"))

;;; ---------------------------------------------------------------------------
;;; 2. First-Class CLOS Presentation Models
;;; ---------------------------------------------------------------------------

(defclass managed-service ()
  ((name :initarg :name :initform "" :accessor service-name)
   (display-name :initarg :display-name :initform nil :accessor service-display-name)
   (backend-kind :initarg :backend-kind :initform :mock :accessor service-backend-kind)
   (state :initarg :state :initform :unknown :accessor service-state)
   (sub-state :initarg :sub-state :initform "" :accessor service-sub-state)
   (enabled-p :initarg :enabled-p :initform nil :accessor service-enabled-p)
   (pid :initarg :pid :initform nil :accessor service-pid)
   (description :initarg :description :initform "" :accessor service-description)
   (dependencies :initarg :dependencies :initform nil :accessor service-dependencies)
   (memory-bytes :initarg :memory-bytes :initform nil :accessor service-memory-bytes)
   (uptime-sec :initarg :uptime-sec :initform nil :accessor service-uptime-sec)
   (core-p :initarg :core-p :initform :auto :accessor service-core-p))
  (:documentation "A managed OS or desktop service presentation across lilac-init, systemd, or mock backends."))

(defmethod initialize-instance :after ((s managed-service) &key)
  (when (symbolp (service-name s))
    (setf (service-name s) (string-downcase (symbol-name (service-name s)))))
  (unless (stringp (service-name s))
    (setf (service-name s) (princ-to-string (service-name s))))
  (when (or (null (service-display-name s))
            (and (stringp (service-display-name s)) (zerop (length (service-display-name s)))))
    (setf (service-display-name s) (%strip-service-suffix (service-name s))))
  (unless (stringp (service-description s))
    (setf (service-description s) (if (service-description s) (princ-to-string (service-description s)) "")))
  (unless (stringp (service-sub-state s))
    (setf (service-sub-state s) (if (service-sub-state s) (string-downcase (princ-to-string (service-sub-state s))) "")))
  (setf (service-state s) (normalize-service-state (service-state s) (service-sub-state s)))
  (when (eq (service-core-p s) :auto)
    (setf (service-core-p s) (core-service-name-p (service-name s)))))

(defun make-managed-service (&rest initargs)
  "Construct a MANAGED-SERVICE presentation instance from INITARGS."
  (apply #'make-instance 'managed-service initargs))

(dolist (pair '((service-name         . "Canonical unit or service identifier string of a MANAGED-SERVICE.")
                (service-display-name . "Human-readable display name of a MANAGED-SERVICE.")
                (service-backend-kind . "Backend keyword (:LILAC-INIT, :SYSTEMD-USER, :SYSTEMD-SYSTEM, :MOCK).")
                (service-state        . "Normalized service state keyword (:RUNNING, :STARTING, :STOPPING, :STOPPED, :FAILED, :DEGRADED, :RESTARTING, :UNKNOWN).")
                (service-sub-state    . "Backend-specific sub-state string of a MANAGED-SERVICE.")
                (service-enabled-p    . "Boolean indicating whether a MANAGED-SERVICE is enabled/autostarted.")
                (service-pid          . "Main process PID integer of a MANAGED-SERVICE, or NIL.")
                (service-description  . "Short description string of a MANAGED-SERVICE.")
                (service-dependencies . "List of dependency names or keywords of a MANAGED-SERVICE.")
                (service-memory-bytes . "Current resident/cgroup memory usage in bytes, or NIL.")
                (service-uptime-sec   . "Service uptime in integer seconds, or NIL.")
                (service-core-p       . "Boolean indicating whether a MANAGED-SERVICE is a core desktop/hardware service.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defclass service-fault-record ()
  ((id :initarg :id :initform 0 :accessor fault-id)
   (service-name :initarg :service-name :initform "" :accessor fault-service-name)
   (condition-type :initarg :condition-type :initform :service-fault :accessor fault-condition-type)
   (message :initarg :message :initform "" :accessor fault-message)
   (restarts :initarg :restarts :initform '(:retry-service :disable-service :mark-failed) :accessor fault-restarts)
   (timestamp :initarg :timestamp :initform 0 :accessor fault-timestamp))
  (:documentation "An interactive service fault awaiting operator restart resolution."))

(defmethod initialize-instance :after ((f service-fault-record) &key)
  (when (symbolp (fault-service-name f))
    (setf (fault-service-name f) (string-downcase (symbol-name (fault-service-name f)))))
  (unless (stringp (fault-message f))
    (setf (fault-message f) (if (fault-message f) (princ-to-string (fault-message f)) ""))))

(defun make-service-fault-record (&rest initargs)
  "Construct a SERVICE-FAULT-RECORD presentation instance from INITARGS."
  (apply #'make-instance 'service-fault-record initargs))

(dolist (pair '((fault-id             . "Unique fault identifier (integer or string) of a SERVICE-FAULT-RECORD.")
                (fault-service-name   . "Name of the service that signaled the fault.")
                (fault-condition-type . "Keyword condition/reason type of the fault.")
                (fault-message        . "Human-readable diagnostic message describing the fault.")
                (fault-restarts       . "List of keyword restart names offered to resolve the fault.")
                (fault-timestamp      . "Universal-time or Unix timestamp of when the fault occurred.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defclass system-generation ()
  ((slot :initarg :slot :initform :system :accessor generation-slot)
   (id :initarg :id :initform "" :accessor generation-id)
   (description :initarg :description :initform "" :accessor generation-description)
   (command :initarg :command :initform nil :accessor generation-command)
   (status :initarg :status :initform :available :accessor generation-status)
   (active-p :initarg :active-p :initform nil :accessor generation-active-p)
   (known-good-p :initarg :known-good-p :initform nil :accessor generation-known-good-p)
   (trial-p :initarg :trial-p :initform nil :accessor generation-trial-p)
   (unhealthy-p :initarg :unhealthy-p :initform nil :accessor generation-unhealthy-p)
   (metadata :initarg :metadata :initform nil :reader %generation-metadata)
   (created-at :initarg :created-at :initform nil :accessor generation-created-at))
  (:documentation "A rollbackable lilac-init per-slot generation descriptor presentation."))

(defun make-system-generation (&rest initargs)
  "Construct a SYSTEM-GENERATION presentation instance from INITARGS."
  (apply #'make-instance 'system-generation initargs))

(dolist (pair '((generation-slot        . "Keyword slot name owning this SYSTEM-GENERATION.")
                (generation-id          . "Unique string identifier of this SYSTEM-GENERATION.")
                (generation-description . "Human-readable description of this SYSTEM-GENERATION.")
                (generation-command     . "Command argv list or string launched by this SYSTEM-GENERATION.")
                (generation-status      . "Keyword status (:ACTIVE, :KNOWN-GOOD, :TRIAL, :UNHEALTHY, :AVAILABLE).")
                (generation-active-p    . "Boolean indicating whether this generation is currently active.")
                (generation-known-good-p . "Boolean indicating whether this generation is promoted known-good.")
                (generation-trial-p     . "Boolean indicating whether this generation is in trial mode.")
                (generation-unhealthy-p . "Boolean indicating whether this generation was marked unhealthy.")
                (generation-created-at  . "Creation timestamp or ISO string of this SYSTEM-GENERATION.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defclass service-log-line ()
  ((timestamp :initarg :timestamp :initform "" :accessor log-line-timestamp)
   (level :initarg :level :initform :info :accessor log-line-level)
   (subsystem :initarg :subsystem :initform "" :accessor log-line-subsystem)
   (message :initarg :message :initform "" :accessor log-line-message))
  (:documentation "A structured log line returned by lilac-init :RECENT-LOGS or systemd journalctl."))

(defmethod initialize-instance :after ((l service-log-line) &key)
  (unless (stringp (log-line-timestamp l))
    (setf (log-line-timestamp l) (if (log-line-timestamp l) (princ-to-string (log-line-timestamp l)) "")))
  (unless (stringp (log-line-subsystem l))
    (setf (log-line-subsystem l)
          (cond ((symbolp (log-line-subsystem l)) (string-downcase (symbol-name (log-line-subsystem l))))
                ((log-line-subsystem l) (princ-to-string (log-line-subsystem l)))
                (t ""))))
  (unless (stringp (log-line-message l))
    (setf (log-line-message l) (if (log-line-message l) (princ-to-string (log-line-message l)) "")))
  (setf (log-line-level l)
        (case (log-line-level l)
          ((:debug :info :warn :error) (log-line-level l))
          (:warning :warn)
          ((:err :crit :fatal) :error)
          (otherwise :info))))

(defun make-service-log-line (&rest initargs)
  "Construct a SERVICE-LOG-LINE presentation instance from INITARGS."
  (apply #'make-instance 'service-log-line initargs))

(dolist (pair '((log-line-timestamp . "Formatted timestamp string of a SERVICE-LOG-LINE.")
                (log-line-level     . "Severity keyword (:DEBUG, :INFO, :WARN, :ERROR) of a SERVICE-LOG-LINE.")
                (log-line-subsystem . "Originating service or subsystem string of a SERVICE-LOG-LINE.")
                (log-line-message   . "Message text of a SERVICE-LOG-LINE.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

;;; ---------------------------------------------------------------------------
;;; 3. Presentations, Object Inspector & Agentic Serialization
;;; ---------------------------------------------------------------------------

(define-presentation-type managed-service (presentation-object)
  "A managed system or desktop service supervised by lilac-init or systemd.")

(define-presentation-type service-fault-record (presentation-object)
  "A pending interactive service fault with available recovery restarts.")

(define-presentation-type system-generation (presentation-object)
  "A rollbackable lilac-init slot generation descriptor.")

(define-presentation-type service-log-line (presentation-object)
  "A structured service log entry.")

(defmethod present-object ((s managed-service))
  (values 'managed-service
          (format nil "~A [~A]~@[ pid ~D~]"
                  (service-display-name s)
                  (string-upcase (symbol-name (service-state s)))
                  (service-pid s))))

(defmethod present-object ((f service-fault-record))
  (values 'service-fault-record
          (format nil "Fault #~A (~A): ~A"
                  (fault-id f) (fault-service-name f) (fault-condition-type f))))

(defmethod present-object ((g system-generation))
  (values 'system-generation
          (format nil "~(~A~)/~A [~A]"
                  (generation-slot g) (generation-id g)
                  (string-upcase (symbol-name (generation-status g))))))

(defmethod present-object ((l service-log-line))
  (values 'service-log-line
          (format nil "[~A] ~A: ~A"
                  (string-upcase (symbol-name (log-line-level l)))
                  (log-line-subsystem l)
                  (log-line-message l))))

(defmethod inspect-object ((s managed-service) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Service      ~A (~A)" (service-display-name s) (service-name s))
          (format nil "Backend      ~S" (service-backend-kind s))
          (format nil "State        ~S~@[ (~A)~]" (service-state s)
                  (when (plusp (length (service-sub-state s))) (service-sub-state s)))
          (format nil "Enabled      ~A" (if (service-enabled-p s) "yes" "no"))
          (format nil "Core Desktop ~A" (if (service-core-p s) "yes" "no"))
          (format nil "PID          ~A" (or (service-pid s) "--"))
          (format nil "Memory       ~A" (format-bytes-compact (service-memory-bytes s)))
          (format nil "Uptime       ~A" (format-uptime-compact (service-uptime-sec s)))
          (format nil "Dependencies ~A"
                  (if (service-dependencies s)
                      (format nil "~{~A~^, ~}" (service-dependencies s))
                      "(none)"))
          (format nil "Description  ~A"
                  (if (plusp (length (service-description s))) (service-description s) "(none)")))))

(defmethod inspect-object ((f service-fault-record) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Fault ID     ~A" (fault-id f))
          (format nil "Service      ~A" (fault-service-name f))
          (format nil "Condition    ~S" (fault-condition-type f))
          (format nil "Restarts     ~{~S~^, ~}" (fault-restarts f))
          (format nil "Timestamp    ~A" (fault-timestamp f))
          (format nil "Message      ~A" (fault-message f)))))

(defmethod inspect-object ((g system-generation) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Slot         ~S" (generation-slot g))
          (format nil "ID           ~A" (generation-id g))
          (format nil "Status       ~S" (generation-status g))
          (format nil "Flags        ~A"
                  (format nil "active=~A known-good=~A trial=~A unhealthy=~A"
                          (if (generation-active-p g) "yes" "no")
                          (if (generation-known-good-p g) "yes" "no")
                          (if (generation-trial-p g) "yes" "no")
                          (if (generation-unhealthy-p g) "yes" "no")))
          (format nil "Created      ~A" (or (generation-created-at g) "--"))
          (format nil "Origin       ~A" (or (getf (%generation-metadata g) :origin) "--"))
          (format nil "Parent       ~A" (or (getf (%generation-metadata g) :parent) "--"))
          (format nil "OS at save   ~A" (or (getf (%generation-metadata g) :os-snapshot) "--"))
          (format nil "Bundle       ~A" (or (getf (%generation-metadata g) :bundle-sha256) "--"))
          (format nil "Command      ~S" (generation-command g))
          (format nil "Description  ~A" (generation-description g)))))

(defmethod inspect-object ((l service-log-line) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Timestamp    ~A" (log-line-timestamp l))
          (format nil "Level        ~S" (log-line-level l))
          (format nil "Subsystem    ~A" (log-line-subsystem l))
          (format nil "Message      ~A" (log-line-message l)))))

(defmethod agent:serialize-for-agent ((s managed-service) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :managed-service (service-display-name s)
    :fields (agent:context-fields
             "Unit" (service-name s)
             "Backend" (service-backend-kind s)
             "State" (service-state s)
             "Sub-State" (when (plusp (length (service-sub-state s))) (service-sub-state s))
             "Enabled" (if (service-enabled-p s) "yes" "no")
             "Core" (if (service-core-p s) "yes" "no")
             "PID" (service-pid s)
             "Memory" (when (service-memory-bytes s) (format-bytes-compact (service-memory-bytes s)))
             "Uptime" (when (service-uptime-sec s) (format-uptime-compact (service-uptime-sec s)))
             "Dependencies" (when (service-dependencies s)
                              (format nil "~{~A~^, ~}" (service-dependencies s))))
    :body (when (plusp (length (service-description s))) (service-description s))))

(defmethod agent:serialize-for-agent ((f service-fault-record) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :service-fault-record
    (format nil "Fault #~A on ~A" (fault-id f) (fault-service-name f))
    :fields (agent:context-fields
             "Fault ID" (fault-id f)
             "Service" (fault-service-name f)
             "Condition" (fault-condition-type f)
             "Restarts" (format nil "~{~S~^, ~}" (fault-restarts f))
             "Timestamp" (fault-timestamp f))
    :body (fault-message f)))

(defmethod agent:serialize-for-agent ((g system-generation) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :system-generation
    (format nil "~(~A~)/~A" (generation-slot g) (generation-id g))
    :fields (agent:context-fields
             "Slot" (generation-slot g)
             "ID" (generation-id g)
             "Status" (generation-status g)
             "Active" (if (generation-active-p g) "yes" "no")
             "Known-Good" (if (generation-known-good-p g) "yes" "no")
             "Trial" (if (generation-trial-p g) "yes" "no")
             "Unhealthy" (if (generation-unhealthy-p g) "yes" "no")
             "Command" (when (generation-command g) (format nil "~S" (generation-command g)))
             "Origin" (getf (%generation-metadata g) :origin)
             "Parent" (getf (%generation-metadata g) :parent)
             "OS at save" (getf (%generation-metadata g) :os-snapshot)
             "Created" (generation-created-at g))
    :body (when (plusp (length (generation-description g))) (generation-description g))))

(defmethod agent:serialize-for-agent ((l service-log-line) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :service-log-line
    (format nil "[~A] ~A" (log-line-level l) (log-line-subsystem l))
    :fields (agent:context-fields
             "Timestamp" (log-line-timestamp l)
             "Level" (log-line-level l)
             "Subsystem" (log-line-subsystem l))
    :body (log-line-message l)))

;;; ---------------------------------------------------------------------------
;;; 4. Pluggable SERVICE-MANAGER-PROTOCOL
;;; ---------------------------------------------------------------------------

(define-protocol service-manager-protocol
  "Pluggable service supervisor, log reader, fault restart, generation, and power protocol."
  (:generic svc-backend-kind (backend)
   "Return keyword identifying BACKEND (:LILAC-INIT, :SYSTEMD-USER, :SYSTEMD-SYSTEM, or :MOCK).")
  (:generic svc-backend-label (backend)
   "Return a concise human-readable label for BACKEND.")
  (:generic svc-backend-available-p (backend)
   "Return T when BACKEND is currently reachable and usable on this host.")
  (:generic svc-ping (backend)
   "Probe BACKEND liveness and return a plist (:ONLINE-P :KIND :PID :VERSION :STATUS-TEXT).")
  (:generic svc-list-services (backend)
   "Return a list of MANAGED-SERVICE objects from BACKEND.")
  (:generic svc-start (backend service-name)
   "Start SERVICE-NAME on BACKEND. Return (VALUES OK-P MESSAGE).")
  (:generic svc-stop (backend service-name)
   "Stop SERVICE-NAME on BACKEND. Return (VALUES OK-P MESSAGE).")
  (:generic svc-restart (backend service-name)
   "Restart SERVICE-NAME on BACKEND. Return (VALUES OK-P MESSAGE).")
  (:generic svc-enable (backend service-name)
   "Enable SERVICE-NAME on BACKEND. Return (VALUES OK-P MESSAGE).")
  (:generic svc-disable (backend service-name)
   "Disable SERVICE-NAME on BACKEND. Return (VALUES OK-P MESSAGE).")
  (:generic svc-read-logs (backend service-name &key limit)
   "Return a list of up to LIMIT SERVICE-LOG-LINE entries for SERVICE-NAME.")
  (:generic svc-list-faults (backend)
   "Return a list of pending SERVICE-FAULT-RECORD instances.")
  (:generic svc-invoke-restart (backend fault-id restart-sym)
   "Invoke RESTART-SYM to resolve FAULT-ID on BACKEND. Return (VALUES OK-P MESSAGE).")
  (:generic svc-list-generations (backend &key slot)
   "Return a list of SYSTEM-GENERATION records for SLOT (or all slots when NIL).")
  (:generic svc-activate-generation (backend slot id &key trial)
   "Activate generation ID in SLOT (as a trial by default). Return (VALUES OK-P MESSAGE).")
  (:generic svc-rollback-generation (backend slot &key id)
   "Rollback SLOT to known-good or explicit ID. Return (VALUES OK-P MESSAGE).")
  (:generic svc-confirm-generation (backend slot)
   "Promote SLOT's active/trial generation to known-good. Return (VALUES OK-P MESSAGE).")
  (:generic svc-system-power (backend action)
   "Execute allowlisted system power ACTION (:SUSPEND :HIBERNATE :REBOOT :POWEROFF :LOCK). Return (VALUES OK-P MESSAGE)."))
