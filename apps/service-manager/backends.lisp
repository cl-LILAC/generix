;;;; Generix Service & System Manager — Pluggable Backends:
;;;;   1. LILAC-INIT-BACKEND: Pure SBCL Unix socket client for cl-init v0 protocol
;;;;      (/run/cl-init/control.sock, newline-delimited s-expressions, *read-eval* NIL)
;;;;      with optional lilac-ctl CLI fallback.
;;;;   2. SYSTEMD-BACKEND: Bounded arg-vector systemctl / journalctl / loginctl
;;;;      backend supporting :USER and :SYSTEM scopes.
;;;;   3. MOCK-SERVICE-BACKEND: Deterministic offline backend supporting both
;;;;      :LILAC-INIT and :SYSTEMD modes with live mutable state and zero side effects.

(in-package #:generix.service-manager)

;;; ---------------------------------------------------------------------------
;;; Shared Helpers
;;; ---------------------------------------------------------------------------

(defun %command-in-path-p (program)
  "Return T when PROGRAM exists as an executable in PATH."
  (let ((path (uiop:getenvp "PATH")))
    (when (and (stringp path) (plusp (length path)))
      (loop with start = 0
            with len = (length path)
            while (<= start len)
            for colon = (position #\: path :start start)
            for dir = (subseq path start (or colon len))
            when (plusp (length dir))
              do (let ((cand (concatenate 'string
                                          (if (char= (char dir (1- (length dir))) #\/)
                                              dir
                                              (concatenate 'string dir "/"))
                                          program)))
                   (when (ignore-errors (probe-file cand))
                     (return-from %command-in-path-p t)))
            do (if colon (setf start (1+ colon)) (return nil))))))

(defun %trim-ws (s)
  (if (stringp s)
      (string-trim '(#\Space #\Tab #\Return #\Newline) s)
      ""))

(defun %string-contains-ci (needle haystack)
  (and (stringp needle) (stringp haystack)
       (plusp (length needle))
       (not (null (search needle haystack :test #'char-equal)))))

(defun %keyword-for-service (name)
  "Convert validated service NAME to an uppercase keyword for cl-init RPC."
  (intern (string-upcase (validate-service-name name)) :keyword))

(defun %format-universal-time-short (ut)
  "Format universal time UT (or string) as a concise timestamp string."
  (cond
    ((stringp ut) ut)
    ((and (integerp ut) (plusp ut))
     (handler-case
         (multiple-value-bind (sec min hr day mon yr) (decode-universal-time ut)
           (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" yr mon day hr min sec))
       (error () (format nil "~D" ut))))
    (t "--")))

(defun %trigger-session-lock ()
  "Lock the active Generix desktop session when available. Return (VALUES OK-P MESSAGE)."
  (cond
    ((and (boundp 'session:*active-session*) session:*active-session*
          (find-command 'session:lock-session))
     (handler-case
         (progn
           (invoke-command 'session:lock-session nil)
           (values t "Session locked"))
       (error (e)
         (values nil (format nil "Failed to lock session: ~A" e)))))
    (t
     (values nil "No active desktop session to lock"))))

;;; ---------------------------------------------------------------------------
;;; 1. LILAC-INIT-BACKEND (cl-init v0 Unix Domain Socket + lilac-ctl fallback)
;;; ---------------------------------------------------------------------------

(defclass lilac-init-backend ()
  ((socket-path :initarg :socket-path :initform nil :accessor lilac-init-socket-path)
   (cli-path :initarg :cli-path :initform "lilac-ctl" :accessor lilac-init-cli-path)
   (timeout :initarg :timeout :initform 2.0 :accessor lilac-init-timeout)
   (max-line-bytes :initarg :max-line-bytes :initform 524288 :reader %lilac-max-line-bytes)
   (use-cli-fallback-p :initarg :use-cli-fallback-p :initform t :accessor lilac-init-use-cli-fallback-p)
   (next-id :initform 0 :accessor %lilac-next-id)
   (lock :initform (sb-thread:make-mutex :name "lilac-init-rpc") :reader %lilac-lock))
  (:documentation "Service backend speaking the real cl-init v0 newline-delimited s-expression protocol over a Unix domain socket."))

(dolist (pair '((lilac-init-socket-path        . "Explicit Unix domain socket path for LILAC-INIT-BACKEND, or NIL for auto-resolution.")
                (lilac-init-cli-path           . "Optional fallback lilac-ctl executable name/path for LILAC-INIT-BACKEND.")
                (lilac-init-timeout            . "Socket RPC timeout in seconds for LILAC-INIT-BACKEND.")
                (lilac-init-use-cli-fallback-p . "Allow lilac-ctl to retry service, fault and generation listings on the same socket after a transport error. Defaults to T.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun %lilac-effective-socket (backend)
  (resolve-lilac-init-socket-path (lilac-init-socket-path backend)))

(defun %make-safe-sexp-readtable ()
  "Create a clean readtable with # dispatch completely disabled for untrusted control-socket data."
  (let ((rt (copy-readtable nil)))
    (set-macro-character #\#
                         (lambda (stream char)
                           (declare (ignore stream char))
                           (error "Disallowed reader dispatch '#' in cl-init wire payload"))
                         nil rt)
    rt))

(defparameter *safe-cl-init-readtable* (%make-safe-sexp-readtable)
  "Readtable forbidding reader dispatch macros when parsing cl-init v0 s-expression frames.")

(defun %safe-read-cl-init-sexp (line)
  "Safely read one canonical s-expression from LINE with *READ-EVAL* strictly NIL and no '#' dispatch."
  (let ((*read-eval* nil)
        (*readtable* *safe-cl-init-readtable*)
        (*package* (find-package :generix.service-manager)))
    (multiple-value-bind (form end) (read-from-string line)
      (unless (every (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline)))
                     (subseq line end))
        (error "Trailing garbage after cl-init s-expression"))
      form)))

(defun %read-bounded-line (stream max-bytes)
  "Read one newline-terminated line from STREAM, enforcing MAX-BYTES upper bound."
  (with-output-to-string (out)
    (loop for count from 0 below max-bytes
          for ch = (read-char stream nil :eof)
          do (cond
               ((eq ch :eof)
                (if (zerop count)
                    (error "Unexpected EOF from cl-init socket")
                    (return)))
               ((char= ch #\Newline)
                (return))
               (t
                (write-char ch out)))
          finally (error "cl-init response exceeded ~D byte limit" max-bytes))))

(defun %write-cl-init-request (stream id op args)
  "Serialize one cl-init v0 request envelope onto STREAM as a single newline-delimited s-expression."
  (let ((*print-readably* nil)
        (*print-pretty* nil)
        (*print-circle* nil)
        (*print-escape* t)
        (*package* (find-package :keyword)))
    (write (list :id id :op op :args args) :stream stream)
    (write-char #\Newline stream)
    (finish-output stream)))

(defun %lilac-socket-rpc-once (socket-path id op args timeout max-bytes)
  "Open a local AF_UNIX stream socket to SOCKET-PATH, send one v0 request, and return the parsed reply plist."
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (unwind-protect
         (sb-ext:with-timeout timeout
           (sb-bsd-sockets:socket-connect socket socket-path)
           (let ((io (sb-bsd-sockets:socket-make-stream
                      socket :input t :output t
                      :element-type 'character
                      :external-format '(:utf-8 :replacement #\Replacement_Character))))
             (%write-cl-init-request io id op args)
             (let* ((line (%read-bounded-line io max-bytes))
                    (reply (%safe-read-cl-init-sexp line)))
               (unless (and (listp reply) (evenp (length reply)))
                 (error "Malformed cl-init reply envelope"))
               (unless (eql id (getf reply :id))
                 (error "Mismatched cl-init reply id (expected ~S, got ~S)" id (getf reply :id)))
               reply)))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))))

(defun %lilac-cli-args-for-op (socket-path op args)
  "Translate only reads that lilac-ctl can direct to this exact supervisor.
Status also queries other providers, logs prefer logd, and a mutation might
already have taken effect before the transport failed."
  (let ((base (list "--init-sock" socket-path "--sexp")))
    (case op
      (:list-services (unless args (append base '("services"))))
      (:list-faults (unless args (append base '("faults"))))
      (:list-generations
       (let ((slot (getf args :slot)))
         ;; Never discard an unknown filter or let --sexp consume a slot name.
         (when (or (null args) (equal args (list :slot slot)))
           (cond ((null slot) (append base '("gen" "list")))
                 ((and (keywordp slot) (safe-service-name-p (symbol-name slot))
                       (not (find #\: (symbol-name slot)))
                       (string= (symbol-name slot) (string-upcase slot)))
                  (append base (list "gen" "list" (string-downcase slot)))))))))))

(defun %lilac-cli-rows (stdout op args)
  "Read the bare list emitted by execute-ctl-command, including NIL for an empty list."
  (let ((rows (%safe-read-cl-init-sexp stdout)))
    (unless (and (listp rows)
                 (every (lambda (row)
                          (and (consp row) (evenp (length row))
                               (case op
                                 (:list-services (and (getf row :name) (getf row :state)))
                                 (:list-faults (and (getf row :service)
                                                    (typep (getf row :id) '(integer 1 *))))
                                 (:list-generations
                                  (and (keywordp (getf row :slot)) (stringp (getf row :id))
                                       (or (null (getf args :slot))
                                           (eq (getf args :slot) (getf row :slot))))))))
                        rows))
      (error "Invalid lilac-ctl ~S listing" op))
    rows))

(defun %lilac-init-rpc (backend op args socket-rpc run-command)
  "Keep transports explicit so a failed exchange can be tested without contacting a supervisor."
  (let* ((sock (%lilac-effective-socket backend))
         (id (sb-thread:with-mutex ((%lilac-lock backend))
               (incf (%lilac-next-id backend))))
         (timeout (max 0.25 (or (lilac-init-timeout backend) 2.0)))
         (max-bytes (%lilac-max-line-bytes backend)))
    (handler-case
        (let ((reply (funcall socket-rpc sock id op args timeout max-bytes)))
          (if (getf reply :ok)
              (values t (getf reply :result) nil)
              (let* ((err (getf reply :error))
                     (msg (or (and (listp err) (getf err :message))
                              (format nil "cl-init ~S failed" op))))
                (values nil nil msg))))
      ((or error sb-ext:timeout) (sock-err)
        (let ((cli (lilac-init-cli-path backend)))
          (unless (and cli (lilac-init-use-cli-fallback-p backend))
            (return-from %lilac-init-rpc (values nil nil (princ-to-string sock-err))))
          (handler-case
              (let ((argv (%lilac-cli-args-for-op sock op args)))
                (unless argv
                  (error "No equivalent read-only fallback for ~S. Request not retried." op))
                (multiple-value-bind (out err code truncated)
                    (funcall run-command (cons cli argv) :timeout (ceiling timeout)
                             :output-limit max-bytes)
                  (unless (zerop code)
                    (error "Exit ~D~@[: ~A~]" code (and (plusp (length (%trim-ws err))) (%trim-ws err))))
                  (when truncated (error "Truncated ~S listing" op))
                  (values t (%lilac-cli-rows out op args) nil)))
            (error (cli-err)
              (values nil nil (format nil "~A (lilac-ctl fallback: ~A)" sock-err cli-err)))))))))

(defun lilac-init-rpc (backend op &optional args)
  "Send one cl-init v0 RPC (OP with ARGS plist) through BACKEND.
Returns (VALUES OK-P RESULT-OR-NIL ERROR-MESSAGE-OR-NIL).
Only service, fault and generation listings can fall back to lilac-ctl."
  (%lilac-init-rpc backend op args #'%lilac-socket-rpc-once #'async:run-bounded-command))

(defun %lilac-plist->service (plist)
  (let* ((raw-name (or (getf plist :name) "unknown"))
         (name-str (if (symbolp raw-name) (string-downcase (symbol-name raw-name)) (princ-to-string raw-name)))
         (cg (getf plist :cgroup-stats))
         (mem (or (getf plist :memory-bytes)
                  (and (listp cg) (or (getf cg :memory-current) (getf cg :memory-bytes)))))
         (deps (mapcar (lambda (d)
                         (if (symbolp d) (string-downcase (symbol-name d)) (princ-to-string d)))
                       (or (getf plist :dependencies) nil)))
         (state (getf plist :state :unknown))
         (sub (cond
                ((getf plist :sub-state) (princ-to-string (getf plist :sub-state)))
                ((eq state :running) (if (getf plist :ready-p t) "ready" "running"))
                ((symbolp state) (string-downcase (symbol-name state)))
                (t ""))))
    (make-managed-service
     :name name-str
     :display-name name-str
     :backend-kind :lilac-init
     :state state
     :sub-state sub
     :enabled-p (not (null (if (member :autostart plist) (getf plist :autostart) t)))
     :pid (let ((p (getf plist :pid))) (when (and (integerp p) (plusp p)) p))
     :description (or (getf plist :description) "")
     :dependencies deps
     :memory-bytes (when (integerp mem) mem)
     :uptime-sec (let ((u (getf plist :uptime-sec))) (when (integerp u) u)))))

(defun %lilac-plist->fault (plist)
  (let* ((raw-svc (or (getf plist :service) (getf plist :service-name) "unknown"))
         (svc-str (if (symbolp raw-svc) (string-downcase (symbol-name raw-svc)) (princ-to-string raw-svc)))
         (cond-type (or (getf plist :reason) (getf plist :condition-type) :service-fault))
         (restarts (or (getf plist :restarts) '(:retry-service :disable-service :mark-failed))))
    (make-service-fault-record
     :id (or (getf plist :id) 0)
     :service-name svc-str
     :condition-type (if (keywordp cond-type) cond-type (intern (string-upcase (princ-to-string cond-type)) :keyword))
     :message (or (getf plist :message) "")
     :restarts (mapcar (lambda (r)
                         (if (keywordp r) r (intern (string-upcase (princ-to-string r)) :keyword)))
                       restarts)
     :timestamp (or (getf plist :timestamp) 0))))

(defun %lilac-plist->generation (plist)
  (let* ((raw-slot (or (getf plist :slot) :system))
         (slot-kw (if (keywordp raw-slot) raw-slot (intern (string-upcase (princ-to-string raw-slot)) :keyword)))
         (raw-status (or (getf plist :status)
                         (cond ((getf plist :trial-p) :trial)
                               ((getf plist :unhealthy-p) :unhealthy)
                               ((getf plist :known-good-p) :known-good)
                               ((getf plist :active-p) :active)
                               (t :available)))))
    (make-system-generation
     :slot slot-kw
     :id (princ-to-string (or (getf plist :id) ""))
     :description (or (getf plist :description) "")
     :command (getf plist :command)
     :status (if (keywordp raw-status) raw-status (intern (string-upcase (princ-to-string raw-status)) :keyword))
     :active-p (not (null (getf plist :active-p)))
     :known-good-p (not (null (getf plist :known-good-p)))
     :trial-p (not (null (getf plist :trial-p)))
     :unhealthy-p (not (null (getf plist :unhealthy-p)))
     :metadata (append (list :running-p (getf plist :running-p) :scope (getf plist :scope))
                       (getf plist :metadata))
     :created-at (getf plist :created-at))))

(defun %lilac-plist->log-line (plist)
  (make-service-log-line
   :timestamp (%format-universal-time-short (getf plist :timestamp))
   :level (or (getf plist :level) :info)
   :subsystem (or (getf plist :subsystem) :init)
   :message (or (getf plist :message) "")))

(defmethod svc-backend-kind ((b lilac-init-backend)) :lilac-init)
(defmethod svc-backend-label ((b lilac-init-backend)) "lilac-init")

(defmethod svc-backend-available-p ((b lilac-init-backend))
  (let ((sock (%lilac-effective-socket b)))
    (and (stringp sock)
         (ignore-errors (probe-file sock))
         (let ((ping (svc-ping b)))
           (not (null (getf ping :online-p)))))))

(defmethod svc-ping ((b lilac-init-backend))
  (multiple-value-bind (ok res err) (lilac-init-rpc b :ping nil)
    (if ok
        (let ((pid (getf res :pid))
              (ver (getf res :protocol-version 0))
              (svc-count (getf res :service-count))
              (faults (getf res :pending-faults 0)))
          (list :online-p t
                :kind :lilac-init
                :pid pid
                :version ver
                :status-text (format nil "LILAC-INIT · PID ~A · v~D~@[ · ~D SVC~]~:[~; · ~D FAULT~]"
                                     (or pid "?") ver svc-count
                                     (and (integerp faults) (plusp faults))
                                     faults)))
        (list :online-p nil
              :kind :lilac-init
              :pid nil
              :version nil
              :status-text (format nil "LILAC-INIT OFFLINE · ~A" (or err "no socket"))))))

(defmethod svc-list-services ((b lilac-init-backend))
  (multiple-value-bind (ok res _err) (lilac-init-rpc b :list-services nil)
    (declare (ignore _err))
    (when (and ok (listp res))
      (mapcar #'%lilac-plist->service res))))

(defmethod svc-start ((b lilac-init-backend) service-name)
  (let ((kw (%keyword-for-service service-name)))
    (multiple-value-bind (ok _res err) (lilac-init-rpc b :start-service (list :name kw))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Started ~(~A~)" kw))
          (values nil (or err (format nil "Failed to start ~(~A~)" kw)))))))

(defmethod svc-stop ((b lilac-init-backend) service-name)
  (let ((kw (%keyword-for-service service-name)))
    (multiple-value-bind (ok _res err) (lilac-init-rpc b :stop-service (list :name kw))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Stopped ~(~A~)" kw))
          (values nil (or err (format nil "Failed to stop ~(~A~)" kw)))))))

(defmethod svc-restart ((b lilac-init-backend) service-name)
  (let ((kw (%keyword-for-service service-name)))
    (multiple-value-bind (ok _res err) (lilac-init-rpc b :restart-service (list :name kw))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Restarted ~(~A~)" kw))
          (values nil (or err (format nil "Failed to restart ~(~A~)" kw)))))))

(defmethod svc-enable ((b lilac-init-backend) service-name)
  (validate-service-name service-name)
  (values nil "lilac-init manages autostart via declarative service manifests"))

(defmethod svc-disable ((b lilac-init-backend) service-name)
  (validate-service-name service-name)
  (values nil "lilac-init manages autostart via declarative service manifests"))

(defmethod svc-read-logs ((b lilac-init-backend) service-name &key (limit 80))
  (let ((safe-limit (max 1 (min 500 (or limit 80)))))
    (multiple-value-bind (ok res _err)
        (lilac-init-rpc b :recent-logs (list :limit safe-limit :subsystem nil))
      (declare (ignore _err))
      (when (and ok (listp res))
        (let* ((all (mapcar #'%lilac-plist->log-line res))
               (needle (and service-name (%strip-service-suffix service-name))))
          (if (and needle (plusp (length needle)))
              (let ((matched (remove-if-not
                              (lambda (line)
                                (or (%string-contains-ci needle (log-line-subsystem line))
                                    (%string-contains-ci needle (log-line-message line))))
                              all)))
                (or matched all))
              all))))))

(defmethod svc-list-faults ((b lilac-init-backend))
  (multiple-value-bind (ok res _err) (lilac-init-rpc b :list-faults nil)
    (declare (ignore _err))
    (when (and ok (listp res))
      (mapcar #'%lilac-plist->fault res))))

(defmethod svc-invoke-restart ((b lilac-init-backend) fault-id restart-sym)
  (let ((rkw (if (keywordp restart-sym) restart-sym (intern (string-upcase (princ-to-string restart-sym)) :keyword))))
    (multiple-value-bind (ok _res err)
        (lilac-init-rpc b :invoke-restart (list :fault-id fault-id :restart rkw))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Invoked ~(~A~) on fault #~A" rkw fault-id))
          (values nil (or err (format nil "Restart ~(~A~) failed" rkw)))))))

(defmethod svc-list-generations ((b lilac-init-backend) &key slot)
  (let ((slot-kw (when slot
                   (if (keywordp slot) slot (intern (string-upcase (princ-to-string slot)) :keyword)))))
    (multiple-value-bind (ok res _err)
        (lilac-init-rpc b :list-generations (list :slot slot-kw))
      (declare (ignore _err))
      (when (and ok (listp res))
        (mapcar #'%lilac-plist->generation res)))))

(defmethod svc-activate-generation ((b lilac-init-backend) slot id &key (trial t))
  (let ((slot-kw (if (keywordp slot) slot (intern (string-upcase (princ-to-string slot)) :keyword))))
    (multiple-value-bind (ok _res err)
        (lilac-init-rpc b :activate-generation (list :slot slot-kw :id (princ-to-string id) :trial (not (null trial))))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Activated ~(~A~)/~A~:[~; (trial)~]" slot-kw id trial))
          (values nil (or err "Activate generation failed"))))))

(defmethod svc-rollback-generation ((b lilac-init-backend) slot &key id)
  (let ((slot-kw (if (keywordp slot) slot (intern (string-upcase (princ-to-string slot)) :keyword))))
    (multiple-value-bind (ok _res err)
        (lilac-init-rpc b :rollback-generation (list :slot slot-kw :id (when id (princ-to-string id))))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Rolled back slot ~(~A~)~@[ to ~A~]" slot-kw id))
          (values nil (or err "Rollback generation failed"))))))

(defmethod svc-confirm-generation ((b lilac-init-backend) slot)
  (let ((slot-kw (if (keywordp slot) slot (intern (string-upcase (princ-to-string slot)) :keyword))))
    (multiple-value-bind (ok _res err)
        (lilac-init-rpc b :confirm-generation-healthy (list :slot slot-kw))
      (declare (ignore _res))
      (if ok
          (values t (format nil "Confirmed slot ~(~A~) healthy" slot-kw))
          (values nil (or err "Confirm generation failed"))))))

(defmethod svc-system-power ((b lilac-init-backend) action)
  (validate-power-action action)
  (when (member action '(:suspend :hibernate))
    (return-from svc-system-power
      (if session:*session-power-backend-fn*
          (session:trigger-session-power action)
          (values nil "LILAC sleep bridge unavailable"))))
  (if (eq action :lock)
      (%trigger-session-lock)
      (multiple-value-bind (ok _res err)
          (lilac-init-rpc b :system-power (list :action action))
        (declare (ignore _res))
        (if ok
            (values t (format nil "Power action ~(~A~) accepted by lilac-init" action))
            (values nil (or err (format nil "Power action ~(~A~) failed" action)))))))

;;; ---------------------------------------------------------------------------
;;; 2. SYSTEMD-BACKEND (systemctl / journalctl / loginctl via bounded argv)
;;; ---------------------------------------------------------------------------

(defclass systemd-backend ()
  ((scope :initarg :scope :initform :user :accessor systemd-backend-scope)
   (command-runner :initarg :command-runner :initform nil :accessor %systemd-command-runner))
  (:documentation "Service backend wrapping systemd (systemctl/journalctl/loginctl) for :USER or :SYSTEM scope via bounded argv."))

(setf (documentation 'systemd-backend-scope 'function)
      "Scope keyword (:USER or :SYSTEM) of a SYSTEMD-BACKEND.")

(defun %systemd-run (backend argv &key (timeout 8))
  (let ((runner (%systemd-command-runner backend)))
    (if runner
        (funcall runner argv :timeout timeout)
        (async:run-bounded-command argv :timeout timeout))))

(defun %systemctl-argv (backend &rest args)
  (if (eq (systemd-backend-scope backend) :user)
      (list* "systemctl" "--user" args)
      (list* "systemctl" args)))

(defun %journalctl-argv (backend &rest args)
  (if (eq (systemd-backend-scope backend) :user)
      (list* "journalctl" "--user" args)
      (list* "journalctl" args)))

(defun %split-lines (text)
  (if (or (null text) (zerop (length text)))
      nil
      (loop with len = (length text)
            with start = 0
            while (< start len)
            for nl = (position #\Newline text :start start)
            for end = (or nl len)
            for line = (string-right-trim '(#\Return) (subseq text start end))
            collect line
            do (setf start (if nl (1+ nl) len)))))

(defun %split-whitespace-fields (line max-fields)
  "Split LINE into up to MAX-FIELDS whitespace-separated tokens, leaving the remainder as the last field."
  (let ((len (length line))
        (pos 0)
        (fields nil))
    (flet ((skip-ws ()
             (loop while (and (< pos len) (member (char line pos) '(#\Space #\Tab)))
                   do (incf pos))))
      (loop for n from 1 below max-fields do
        (skip-ws)
        (when (>= pos len) (return))
        (let ((start pos))
          (loop while (and (< pos len) (not (member (char line pos) '(#\Space #\Tab))))
                do (incf pos))
          (push (subseq line start pos) fields)))
      (skip-ws)
      (when (< pos len)
        (push (subseq line pos) fields))
      (nreverse fields))))

(defun parse-systemctl-list-unit-files (text)
  "Parse `systemctl list-unit-files --type=service --no-legend --no-pager` output into a hash table (unit-name -> enabled-p)."
  (let ((tbl (make-hash-table :test #'equal)))
    (dolist (raw (%split-lines text) tbl)
      (let* ((line (%trim-ws raw))
             (parts (when (plusp (length line)) (%split-whitespace-fields line 3))))
        (when (>= (length parts) 2)
          (let ((unit (first parts))
                (state (string-downcase (second parts))))
            (setf (gethash unit tbl)
                  (not (null (member state '("enabled" "enabled-runtime") :test #'string=))))))))))

(defun parse-systemctl-list-units (text &key (backend-kind :systemd-user) unit-file-states)
  "Parse `systemctl list-units --type=service --all --plain --no-legend --no-pager` output into MANAGED-SERVICE objects."
  (let ((acc nil))
    (dolist (raw (%split-lines text) (nreverse acc))
      (let ((line (%trim-ws raw)))
        ;; Strip optional status bullet glyph if caller didn't pass --plain
        (when (and (plusp (length line))
                   (not (alphanumericp (char line 0)))
                   (not (find (char line 0) "@._:-" :test #'char=)))
          (setf line (%trim-ws (subseq line 1))))
        (when (plusp (length line))
          (let ((parts (%split-whitespace-fields line 5)))
            (when (>= (length parts) 4)
              (destructuring-bind (unit load active sub &optional desc) parts
                (declare (ignore load))
                (when (safe-service-name-p unit)
                  (let* ((enabled-p (and unit-file-states (gethash unit unit-file-states)))
                         (norm-state (normalize-service-state active sub)))
                    (push (make-managed-service
                           :name unit
                           :display-name (%strip-service-suffix unit)
                           :backend-kind backend-kind
                           :state norm-state
                           :sub-state sub
                           :enabled-p (not (null enabled-p))
                           :description (or desc ""))
                          acc)))))))))))

(defun %infer-log-level (message)
  (cond
    ((or (%string-contains-ci "error" message)
         (%string-contains-ci "failed" message)
         (%string-contains-ci "fatal" message)
         (%string-contains-ci "crit" message)
         (%string-contains-ci "panic" message))
     :error)
    ((%string-contains-ci "warn" message) :warn)
    ((%string-contains-ci "debug" message) :debug)
    (t :info)))

(defun parse-journalctl-lines (text &key (default-subsystem "journal"))
  "Parse `journalctl -o short-iso --no-pager` output into a list of SERVICE-LOG-LINE objects."
  (let ((acc nil))
    (dolist (raw (%split-lines text) (nreverse acc))
      (let ((line (%trim-ws raw)))
        (when (and (plusp (length line))
                   (not (uiop:string-prefix-p "-- " line)))
          (let ((parts (%split-whitespace-fields line 3)))
            (if (and (>= (length parts) 3)
                     (>= (length (first parts)) 10)
                     (digit-char-p (char (first parts) 0)))
                (let* ((ts (first parts))
                       (rest-str (third parts))
                       (colon (position #\: rest-str))
                       (raw-sub (if colon (subseq rest-str 0 colon) default-subsystem))
                       (bracket (position #\[ raw-sub))
                       (sub (if bracket (subseq raw-sub 0 bracket) raw-sub))
                       (msg (if (and colon (< (1+ colon) (length rest-str)))
                                (%trim-ws (subseq rest-str (1+ colon)))
                                rest-str)))
                  (push (make-service-log-line
                         :timestamp ts
                         :level (%infer-log-level msg)
                         :subsystem sub
                         :message msg)
                        acc))
                (push (make-service-log-line
                       :timestamp ""
                       :level (%infer-log-level line)
                       :subsystem default-subsystem
                       :message line)
                      acc))))))))

(defmethod svc-backend-kind ((b systemd-backend))
  (if (eq (systemd-backend-scope b) :system) :systemd-system :systemd-user))

(defmethod svc-backend-label ((b systemd-backend))
  (if (eq (systemd-backend-scope b) :system) "systemd System" "systemd User"))

(defmethod svc-backend-available-p ((b systemd-backend))
  (and (%command-in-path-p "systemctl")
       (let ((ping (svc-ping b)))
         (not (null (getf ping :online-p))))))

(defmethod svc-ping ((b systemd-backend))
  (handler-case
      (multiple-value-bind (stdout stderr code)
          (%systemd-run b (%systemctl-argv b "is-system-running") :timeout 4)
        (let* ((state-str (%trim-ws stdout))
               (online-p (or (zerop code)
                             (member state-str '("running" "degraded" "starting" "maintenance")
                                     :test #'string-equal))))
          (list :online-p online-p
                :kind (svc-backend-kind b)
                :pid (when (eq (systemd-backend-scope b) :system) 1)
                :version "systemd"
                :status-text (if online-p
                                 (format nil "~A · ~A"
                                         (string-upcase (svc-backend-label b))
                                         (string-upcase (if (plusp (length state-str)) state-str "READY")))
                                 (format nil "~A OFFLINE · ~A"
                                         (string-upcase (svc-backend-label b))
                                         (if (plusp (length (%trim-ws stderr))) (%trim-ws stderr) "unavailable"))))))
    (error (e)
      (list :online-p nil
            :kind (svc-backend-kind b)
            :pid nil
            :version nil
            :status-text (format nil "~A ERROR · ~A" (string-upcase (svc-backend-label b)) e)))))

(defmethod svc-list-services ((b systemd-backend))
  (handler-case
      (multiple-value-bind (unit-files-out _uf-err _uf-code)
          (%systemd-run b (%systemctl-argv b "list-unit-files" "--type=service"
                                           "--no-legend" "--no-pager")
                        :timeout 8)
        (declare (ignore _uf-err _uf-code))
        (let ((uf-map (parse-systemctl-list-unit-files unit-files-out)))
          (multiple-value-bind (units-out _u-err _u-code)
              (%systemd-run b (%systemctl-argv b "list-units" "--type=service" "--all"
                                               "--plain" "--no-legend" "--no-pager")
                            :timeout 8)
            (declare (ignore _u-err _u-code))
            (parse-systemctl-list-units units-out
                                        :backend-kind (svc-backend-kind b)
                                        :unit-file-states uf-map))))
    (error () nil)))

(defun %systemd-unit-action (backend verb service-name)
  (let ((unit (validate-service-name service-name)))
    (handler-case
        (multiple-value-bind (stdout stderr code)
            (%systemd-run backend (%systemctl-argv backend verb unit) :timeout 15)
          (declare (ignore stdout))
          (if (zerop code)
              (values t (format nil "systemctl ~A ~A succeeded" verb unit))
              (values nil (if (plusp (length (%trim-ws stderr)))
                              (%trim-ws stderr)
                              (format nil "systemctl ~A ~A exited with code ~D" verb unit code)))))
      (error (e)
        (values nil (format nil "systemctl ~A ~A failed: ~A" verb unit e))))))

(defmethod svc-start ((b systemd-backend) service-name) (%systemd-unit-action b "start" service-name))
(defmethod svc-stop ((b systemd-backend) service-name) (%systemd-unit-action b "stop" service-name))
(defmethod svc-restart ((b systemd-backend) service-name) (%systemd-unit-action b "restart" service-name))
(defmethod svc-enable ((b systemd-backend) service-name) (%systemd-unit-action b "enable" service-name))
(defmethod svc-disable ((b systemd-backend) service-name) (%systemd-unit-action b "disable" service-name))

(defmethod svc-read-logs ((b systemd-backend) service-name &key (limit 80))
  (let ((unit (validate-service-name service-name))
        (safe-limit (max 1 (min 500 (or limit 80)))))
    (handler-case
        (multiple-value-bind (stdout _stderr _code)
            (%systemd-run b (%journalctl-argv b "-u" unit "-n" (format nil "~D" safe-limit)
                                              "--no-pager" "-o" "short-iso")
                          :timeout 8)
          (declare (ignore _stderr _code))
          (parse-journalctl-lines stdout :default-subsystem (%strip-service-suffix unit)))
      (error () nil))))

(defmethod svc-list-faults ((b systemd-backend))
  (loop for s in (svc-list-services b)
        when (eq :failed (service-state s))
          collect (make-service-fault-record
                   :id (service-name s)
                   :service-name (service-name s)
                   :condition-type :systemd-unit-failed
                   :message (if (plusp (length (service-description s)))
                                (format nil "Unit ~A failed — ~A" (service-name s) (service-description s))
                                (format nil "Unit ~A entered failed state" (service-name s)))
                   :restarts '(:retry-service)
                   :timestamp (get-universal-time))))

(defmethod svc-invoke-restart ((b systemd-backend) fault-id restart-sym)
  (let ((unit (validate-service-name fault-id)))
    (case restart-sym
      (:retry-service (svc-restart b unit))
      (:disable-service (svc-disable b unit))
      (otherwise (values nil (format nil "systemd does not support restart ~S" restart-sym))))))

(defmethod svc-list-generations ((b systemd-backend) &key slot)
  (declare (ignore slot))
  nil)

(defmethod svc-activate-generation ((b systemd-backend) slot id &key trial)
  (declare (ignore slot id trial))
  (values nil "Generations are only available on lilac-init"))

(defmethod svc-rollback-generation ((b systemd-backend) slot &key id)
  (declare (ignore slot id))
  (values nil "Generations are only available on lilac-init"))

(defmethod svc-confirm-generation ((b systemd-backend) slot)
  (declare (ignore slot))
  (values nil "Generations are only available on lilac-init"))

(defmethod svc-system-power ((b systemd-backend) action)
  (validate-power-action action)
  (if (eq action :lock)
      (%trigger-session-lock)
      (let ((cmd (ecase action
                   (:suspend "suspend")
                   (:hibernate "hibernate")
                   (:reboot "reboot")
                   (:poweroff "poweroff"))))
        (handler-case
            (multiple-value-bind (_stdout stderr code)
                (%systemd-run b (list "loginctl" cmd) :timeout 10)
              (declare (ignore _stdout))
              (if (zerop code)
                  (values t (format nil "loginctl ~A dispatched" cmd))
                  (values nil (if (plusp (length (%trim-ws stderr)))
                                  (%trim-ws stderr)
                                  (format nil "loginctl ~A exited with code ~D" cmd code)))))
          (error (e)
            (values nil (format nil "loginctl ~A failed: ~A" cmd e)))))))

;;; ---------------------------------------------------------------------------
;;; 3. MOCK-SERVICE-BACKEND (Offline Deterministic Backend: :LILAC-INIT / :SYSTEMD)
;;; ---------------------------------------------------------------------------

(defclass mock-service-backend ()
  ((mode :initarg :mode :initform :lilac-init :accessor mock-backend-mode)
   (services :initform nil :accessor %mock-services)
   (faults :initform nil :accessor %mock-faults)
   (generations :initform nil :accessor %mock-generations)
   (logs :initform (make-hash-table :test #'equal) :accessor %mock-logs)
   (power-history :initform nil :accessor mock-power-history)
   (lock :initform (sb-thread:make-mutex :name "mock-service-backend") :reader %mock-lock))
  (:documentation "Deterministic offline service backend supporting :LILAC-INIT and :SYSTEMD modes with zero host side effects."))

(dolist (pair '((mock-backend-mode  . "Emulated mode keyword (:LILAC-INIT or :SYSTEMD) of a MOCK-SERVICE-BACKEND.")
                (mock-power-history . "List of power actions recorded by a MOCK-SERVICE-BACKEND (most recent first).")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun %mock-seed-data (b)
  (let* ((lilac-p (eq (mock-backend-mode b) :lilac-init))
         (kind :mock)
         (sfx (if lilac-p "" ".service"))
         (now (get-universal-time)))
    (flet ((mk (base state sub enabled pid mem up desc &optional deps)
             (make-managed-service
              :name (concatenate 'string base sfx)
              :display-name base
              :backend-kind kind
              :state state
              :sub-state sub
              :enabled-p enabled
              :pid pid
              :memory-bytes mem
              :uptime-sec up
              :description desc
              :dependencies deps)))
      (setf (%mock-services b)
            (list
             (mk "dbus-broker" :running "running" t 312 (* 9 1048576) 14920
                 "D-Bus message bus broker")
             (mk "seatd" :running "running" t 340 (* 4 1048576) 14910
                 "Minimal Wayland seat management daemon")
             (mk "lilac-logd" :running "ready" t 388 (* 14 1048576) 14905
                 "Structured s-expression system log daemon" '("dbus-broker"))
             (mk "iwd" :running "running" t 412 (* 11 1048576) 14880
                 "iNet wireless daemon (802.11 Wi-Fi)" '("dbus-broker"))
             (mk "bluetooth" :running "running" t 445 (* 8 1048576) 14860
                 "BlueZ Bluetooth stack daemon" '("dbus-broker"))
             (mk "pipewire" :running "running" t 612 (* 28 1048576) 14810
                 "PipeWire low-latency multimedia router" '("dbus-broker"))
             (mk "wireplumber" :running "running" t 638 (* 19 1048576) 14805
                 "PipeWire modular session and policy manager" '("pipewire"))
             (mk "tailscaled" :running "running" t 704 (* 46 1048576) 14790
                 "Tailscale mesh VPN node daemon" '("iwd"))
             (mk "side2d" :running "running" t 820 (* 34 1048576) 14720
                 "SIDE2 multi-agent workspace companion daemon" '("dbus-broker"))
             (mk "lisp-de" :running "ready" t 910 (* 214 1048576) 14700
                 "Generix Common Lisp Wayland desktop environment" '("seatd" "pipewire" "lilac-logd"))
             (mk "syncthing" :failed "failed" t nil nil 0
                 "Continuous peer-to-peer file synchronization" '("iwd"))
             (mk "sshd" :stopped "dead" nil nil nil 0
                 "OpenSSH secure shell server")
             (mk "cronie" :running "running" t 1024 (* 5 1048576) 14650
                 "Scheduled background job daemon"))))
    (setf (%mock-faults b)
          (list
           (make-service-fault-record
            :id (if lilac-p 1 "syncthing.service")
            :service-name (concatenate 'string "syncthing" sfx)
            :condition-type (if lilac-p :exit-nonzero :systemd-unit-failed)
            :message "syncthing exited with code 2 (database lock contention on ~/syncthing); restart budget exhausted"
            :restarts (if lilac-p
                          '(:retry-service :disable-service :mark-failed)
                          '(:retry-service))
            :timestamp now)))
    (setf (%mock-generations b)
          (if lilac-p
              (list
               (make-system-generation
                :slot :lisp-de
                :id "gen-2026-12-16-03"
                :description "Generix Chroma Lithograph Pass 4 + Service Manager"
                :command '("/usr/local/bin/generix-session" "--theme" "chroma-litho")
                :status :trial
                :active-p t
                :known-good-p nil
                :trial-p t
                :unhealthy-p nil
                :created-at "2026-12-16 01:40:00")
               (make-system-generation
                :slot :lisp-de
                :id "gen-2026-12-14-02"
                :description "Generix Wave U4 verified desktop world"
                :command '("/usr/local/bin/generix-session" "--theme" "motif-crimson")
                :status :known-good
                :active-p nil
                :known-good-p t
                :trial-p nil
                :unhealthy-p nil
                :created-at "2026-12-14 19:15:00")
               (make-system-generation
                :slot :lisp-de
                :id "gen-2026-12-10-01"
                :description "Generix baseline wlroots 0.20 image"
                :command '("/usr/local/bin/generix-session")
                :status :active
                :active-p nil
                :known-good-p nil
                :trial-p nil
                :unhealthy-p nil
                :created-at "2026-12-10 09:00:00"))
              nil))
    (clrhash (%mock-logs b))
    (flet ((seed-log (svc-base entries)
             (setf (gethash (concatenate 'string svc-base sfx) (%mock-logs b))
                   (loop for (ts lvl msg) in entries
                         collect (make-service-log-line
                                  :timestamp ts :level lvl :subsystem svc-base :message msg)))))
      (seed-log "lisp-de"
                '(("2026-12-16 01:40:01" :info  "Generix compositor initialized on wlroots 0.20 (1400x800)")
                  ("2026-12-16 01:40:02" :info  "Loaded Chroma Lithograph Pass 4 theme & 43 vector icons")
                  ("2026-12-16 01:40:03" :info  "Control readiness acknowledged (:control-ack -> :running)")
                  ("2026-12-16 01:48:11" :debug "Steady-state idle check: 0 B consed across 4096 ticks")))
      (seed-log "syncthing"
                '(("2026-12-16 01:41:00" :info  "Starting Syncthing peer sync daemon")
                  ("2026-12-16 01:41:01" :warn  "Stale leveldb LOCK detected in ~/.local/state/syncthing/index-v0.14.0.db")
                  ("2026-12-16 01:41:02" :error "Fatal: database lock contention (exit code 2)")
                  ("2026-12-16 01:41:04" :error "Restart budget (3/3) exhausted; interactive fault #1 registered")))
      (seed-log "pipewire"
                '(("2026-12-16 01:40:00" :info  "PipeWire 1.4.2 started with quantum 256 @ 48000 Hz")
                  ("2026-12-16 01:40:01" :info  "Bound ALSA PCM & Bluetooth A2DP sink graph")))
      (seed-log "iwd"
                '(("2026-12-16 01:39:58" :info  "Wireless daemon online; regulatory domain US")
                  ("2026-12-16 01:39:59" :info  "Connected wlan0 to watson.lan (5 GHz, -51 dBm)")))
      (seed-log "tailscaled"
                '(("2026-12-16 01:40:04" :info  "Tailscale mesh online (MagicDNS enabled, DERP ord)"))))))

(defmethod initialize-instance :after ((b mock-service-backend) &key)
  (%mock-seed-data b))

(defun %mock-find-service (b service-name)
  (let ((target (%strip-service-suffix service-name)))
    (find-if (lambda (s)
               (or (string-equal (service-name s) (princ-to-string service-name))
                   (string-equal (%strip-service-suffix (service-name s)) target)))
             (%mock-services b))))

(defun %mock-append-log (b svc level message)
  (let ((key (service-name svc))
        (line (make-service-log-line
               :timestamp (%format-universal-time-short (get-universal-time))
               :level level
               :subsystem (service-display-name svc)
               :message message)))
    (setf (gethash key (%mock-logs b))
          (append (gethash key (%mock-logs b)) (list line)))))

(defmethod svc-backend-kind ((b mock-service-backend)) :mock)
(defmethod svc-backend-label ((b mock-service-backend))
  (if (eq (mock-backend-mode b) :lilac-init) "Mock (lilac-init)" "Mock (systemd)"))
(defmethod svc-backend-available-p ((b mock-service-backend)) t)

(defmethod svc-ping ((b mock-service-backend))
  (sb-thread:with-mutex ((%mock-lock b))
    (let* ((svcs (%mock-services b))
           (up (count :running svcs :key #'service-state))
           (failed (count :failed svcs :key #'service-state))
           (lilac-p (eq (mock-backend-mode b) :lilac-init)))
      (list :online-p t
            :kind :mock
            :pid (if lilac-p 1 1000)
            :version (if lilac-p 0 "systemd-mock")
            :status-text (format nil "~A · ~D UP~:[~; · ~D FAILED~]"
                                 (if lilac-p "MOCK LILAC-INIT · PID 1" "MOCK SYSTEMD")
                                 up (plusp failed) failed)))))

(defmethod svc-list-services ((b mock-service-backend))
  (sb-thread:with-mutex ((%mock-lock b))
    (copy-list (%mock-services b))))

(defmethod svc-start ((b mock-service-backend) service-name)
  (validate-service-name service-name)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((svc (%mock-find-service b service-name)))
      (if svc
          (progn
            (setf (service-state svc) :running
                  (service-sub-state svc) "running"
                  (service-pid svc) (or (service-pid svc) (+ 1200 (random 500)))
                  (service-memory-bytes svc) (or (service-memory-bytes svc) (* 12 1048576))
                  (service-uptime-sec svc) (max 1 (or (service-uptime-sec svc) 1)))
            (setf (%mock-faults b)
                  (remove (service-name svc) (%mock-faults b)
                          :key #'fault-service-name :test #'string-equal))
            (%mock-append-log b svc :info (format nil "Service ~A started" (service-display-name svc)))
            (values t (format nil "Started ~A" (service-display-name svc))))
          (values nil (format nil "No service named ~A" service-name))))))

(defmethod svc-stop ((b mock-service-backend) service-name)
  (validate-service-name service-name)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((svc (%mock-find-service b service-name)))
      (if svc
          (progn
            (setf (service-state svc) :stopped
                  (service-sub-state svc) "dead"
                  (service-pid svc) nil
                  (service-uptime-sec svc) 0)
            (%mock-append-log b svc :info (format nil "Service ~A stopped" (service-display-name svc)))
            (values t (format nil "Stopped ~A" (service-display-name svc))))
          (values nil (format nil "No service named ~A" service-name))))))

(defmethod svc-restart ((b mock-service-backend) service-name)
  (validate-service-name service-name)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((svc (%mock-find-service b service-name)))
      (if svc
          (progn
            (setf (service-state svc) :running
                  (service-sub-state svc) "running"
                  (service-pid svc) (+ 1500 (random 800))
                  (service-memory-bytes svc) (or (service-memory-bytes svc) (* 16 1048576))
                  (service-uptime-sec svc) 1)
            (setf (%mock-faults b)
                  (remove (service-name svc) (%mock-faults b)
                          :key #'fault-service-name :test #'string-equal))
            (%mock-append-log b svc :info (format nil "Service ~A restarted (pid ~D)"
                                                  (service-display-name svc) (service-pid svc)))
            (values t (format nil "Restarted ~A" (service-display-name svc))))
          (values nil (format nil "No service named ~A" service-name))))))

(defmethod svc-enable ((b mock-service-backend) service-name)
  (validate-service-name service-name)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((svc (%mock-find-service b service-name)))
      (if svc
          (progn
            (setf (service-enabled-p svc) t)
            (%mock-append-log b svc :info (format nil "Enabled ~A" (service-display-name svc)))
            (values t (format nil "Enabled ~A" (service-display-name svc))))
          (values nil (format nil "No service named ~A" service-name))))))

(defmethod svc-disable ((b mock-service-backend) service-name)
  (validate-service-name service-name)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((svc (%mock-find-service b service-name)))
      (if svc
          (progn
            (setf (service-enabled-p svc) nil)
            (%mock-append-log b svc :warn (format nil "Disabled ~A" (service-display-name svc)))
            (values t (format nil "Disabled ~A" (service-display-name svc))))
          (values nil (format nil "No service named ~A" service-name))))))

(defmethod svc-read-logs ((b mock-service-backend) service-name &key (limit 80))
  (sb-thread:with-mutex ((%mock-lock b))
    (let* ((svc (and service-name (%mock-find-service b service-name)))
           (lines (if svc
                      (or (gethash (service-name svc) (%mock-logs b))
                          (list (make-service-log-line
                                 :timestamp "2026-12-16 01:40:00"
                                 :level :info
                                 :subsystem (service-display-name svc)
                                 :message (format nil "~A state=~(~A~)" (service-display-name svc) (service-state svc)))))
                      (loop for v being the hash-values of (%mock-logs b) append v))))
      (if (and limit (> (length lines) limit))
          (nthcdr (- (length lines) limit) lines)
          (copy-list lines)))))

(defmethod svc-list-faults ((b mock-service-backend))
  (sb-thread:with-mutex ((%mock-lock b))
    (copy-list (%mock-faults b))))

(defmethod svc-invoke-restart ((b mock-service-backend) fault-id restart-sym)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((fault (find fault-id (%mock-faults b) :key #'fault-id :test #'equal)))
      (unless fault
        (return-from svc-invoke-restart
          (values nil (format nil "No pending fault ~A" fault-id))))
      (let ((svc (%mock-find-service b (fault-service-name fault))))
        (setf (%mock-faults b) (remove fault (%mock-faults b)))
        (case restart-sym
          (:retry-service
           (when svc
             (setf (service-state svc) :running
                   (service-sub-state svc) "running"
                   (service-pid svc) (+ 2000 (random 500))
                   (service-uptime-sec svc) 1)
             (%mock-append-log b svc :info "Interactive fault resolved via :RETRY-SERVICE; service running"))
           (values t (format nil "Retried ~A (fault #~A resolved)" (fault-service-name fault) fault-id)))
          (:disable-service
           (when svc
             (setf (service-state svc) :stopped
                   (service-sub-state svc) "disabled"
                   (service-enabled-p svc) nil
                   (service-pid svc) nil)
             (%mock-append-log b svc :warn "Interactive fault resolved via :DISABLE-SERVICE"))
           (values t (format nil "Disabled ~A (fault #~A resolved)" (fault-service-name fault) fault-id)))
          (:mark-failed
           (when svc
             (setf (service-state svc) :failed
                   (service-sub-state svc) "failed"
                   (service-pid svc) nil)
             (%mock-append-log b svc :error "Interactive fault acknowledged via :MARK-FAILED"))
           (values t (format nil "Marked ~A failed (fault #~A dismissed)" (fault-service-name fault) fault-id)))
          (otherwise
           (values nil (format nil "Unknown restart ~S" restart-sym))))))))

(defmethod svc-list-generations ((b mock-service-backend) &key slot)
  (sb-thread:with-mutex ((%mock-lock b))
    (if slot
        (remove-if-not (lambda (g) (eq (generation-slot g) slot)) (%mock-generations b))
        (copy-list (%mock-generations b)))))

(defmethod svc-activate-generation ((b mock-service-backend) slot id &key (trial t))
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((target (find-if (lambda (g)
                             (and (eq (generation-slot g) slot)
                                  (string= (generation-id g) (princ-to-string id))))
                           (%mock-generations b))))
      (unless target
        (return-from svc-activate-generation
          (values nil (format nil "Generation ~(~A~)/~A not found" slot id))))
      (dolist (g (%mock-generations b))
        (when (eq (generation-slot g) slot)
          (setf (generation-active-p g) nil
                (generation-trial-p g) nil)
          (unless (or (generation-known-good-p g) (generation-unhealthy-p g))
            (setf (generation-status g) :available))))
      (setf (generation-active-p target) t
            (generation-trial-p target) (not (null trial))
            (generation-unhealthy-p target) nil
            (generation-status target) (if trial :trial :active))
      (values t (format nil "Activated ~(~A~)/~A~:[~; (trial)~]" slot id trial)))))

(defmethod svc-confirm-generation ((b mock-service-backend) slot)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((active (find-if (lambda (g)
                             (and (eq (generation-slot g) slot)
                                  (generation-active-p g)))
                           (%mock-generations b))))
      (unless active
        (return-from svc-confirm-generation
          (values nil (format nil "No active generation in slot ~(~A~)" slot))))
      (dolist (g (%mock-generations b))
        (when (eq (generation-slot g) slot)
          (setf (generation-known-good-p g) nil
                (generation-trial-p g) nil)
          (unless (eq g active)
            (setf (generation-status g) (if (generation-unhealthy-p g) :unhealthy :available)))))
      (setf (generation-known-good-p active) t
            (generation-trial-p active) nil
            (generation-status active) :known-good)
      (values t (format nil "Confirmed ~(~A~)/~A as known-good" slot (generation-id active))))))

(defmethod svc-rollback-generation ((b mock-service-backend) slot &key id)
  (sb-thread:with-mutex ((%mock-lock b))
    (let ((target (if id
                      (find-if (lambda (g)
                                 (and (eq (generation-slot g) slot)
                                      (string= (generation-id g) (princ-to-string id))))
                               (%mock-generations b))
                      (find-if (lambda (g)
                                 (and (eq (generation-slot g) slot)
                                      (generation-known-good-p g)))
                               (%mock-generations b)))))
      (unless target
        (return-from svc-rollback-generation
          (values nil (format nil "No rollback target for slot ~(~A~)" slot))))
      (dolist (g (%mock-generations b))
        (when (eq (generation-slot g) slot)
          (when (and (generation-trial-p g) (not (eq g target)))
            (setf (generation-unhealthy-p g) t
                  (generation-status g) :unhealthy))
          (setf (generation-active-p g) nil
                (generation-trial-p g) nil)))
      (setf (generation-active-p target) t
            (generation-status target) (if (generation-known-good-p target) :known-good :active))
      (values t (format nil "Rolled back ~(~A~) to ~A" slot (generation-id target))))))

(defmethod svc-system-power ((b mock-service-backend) action)
  (validate-power-action action)
  (sb-thread:with-mutex ((%mock-lock b))
    (push action (mock-power-history b)))
  (values t (format nil "Mock power action ~(~A~) recorded (no host effect)" action)))

;;; ---------------------------------------------------------------------------
;;; 4. Auto-Detection Helper
;;; ---------------------------------------------------------------------------

(defun detect-service-backend (&key prefer socket-path)
  "Auto-detect the best SERVICE-MANAGER-PROTOCOL backend.
PREFER may be :AUTO (default), :LILAC-INIT, :SYSTEMD-USER, :SYSTEMD-SYSTEM, :MOCK, or :MOCK-SYSTEMD."
  (case prefer
    (:lilac-init
     (make-instance 'lilac-init-backend :socket-path socket-path))
    (:systemd-user
     (make-instance 'systemd-backend :scope :user))
    (:systemd-system
     (make-instance 'systemd-backend :scope :system))
    (:mock
     (make-instance 'mock-service-backend :mode :lilac-init))
    (:mock-systemd
     (make-instance 'mock-service-backend :mode :systemd))
    (otherwise
     (let ((lilac (make-instance 'lilac-init-backend :socket-path socket-path :timeout 0.6)))
       (cond
         ((svc-backend-available-p lilac) lilac)
         ((%command-in-path-p "systemctl")
          (make-instance 'systemd-backend :scope :user))
         (t
          (make-instance 'mock-service-backend :mode :lilac-init)))))))
