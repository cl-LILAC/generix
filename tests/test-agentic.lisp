;;;; Agentic integration primitives: context packets, agent targets, the
;;;; attention queue, and embeddable Mission Control and Switchyard views.
;;;;
;;;;   HOME=/tmp/generix-test-agentic sbcl --noinform --non-interactive --load tests/test-agentic.lisp
;;;;
;;;; Use a supplied /tmp/generix-test-* home or a private test default.
(require :sb-posix)
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-agentic")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config") ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state") ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))
(require :asdf)
(defvar cl-user::*agentic-root* (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*agentic-root*)
(setf *default-pathname-defaults* cl-user::*agentic-root*)
(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*agentic-root*))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(unless (find-package :generix.agentic)
  (load (merge-pathnames "apps/agentic/agentic.lisp" cl-user::*agentic-root*)))

(defpackage #:generix.agentic-tests
  (:use #:cl #:generix.agentic #:generix.ui #:generix.protocol #:generix.windows
        #:generix.session #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:fp #:generix.front-panel) (#:note #:generix.notifications)
                    (#:side2 #:generix.side2) (#:mc #:generix.side2-ui)
                    (#:sy #:generix.switchyard-app) (#:ag #:generix.agentic)))
(in-package #:generix.agentic-tests)

;; A failed or signalling check is reported and the suite goes on, so one run shows every failure.
(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

(defun has (text fragment) (and (stringp text) (search fragment text) t))
(defun markdown (object &optional (level :standard))
  (packet-markdown (serialize-for-agent object :detail-level level)))
(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defclass build-job ()
  ((name :initarg :name) (exit-code :initarg :exit-code) (log :initarg :log)
   (api-token :initarg :api-token) (owner)))
(defclass grenade () ())
(defmethod serialize-for-agent ((object grenade) &key detail-level)
  (declare (ignore detail-level))
  (error "The pin was pulled"))

(declaim (notinline failing-leaf))
(defun failing-leaf (value)
  (when value (error "Leaf ~A failed" value))
  value)

;;; ---------------------------------------------------------------------------
;;; Context packets
;;; ---------------------------------------------------------------------------

(defun definition-line (file prefix)
  (with-open-file (in file)
    (loop for line = (read-line in nil) for number from 1
          while line when (and (>= (length line) (length prefix)) (string= prefix line :end2 (length prefix)))
                       return number)))

(defun private-context-tests (dir)
  (let ((generix.protocol::*settings* (make-hash-table :test #'eq))
        (*setting-change-hook* nil))
    (define-setting :lock-passphrase string "fixture-default" "Private fixture")
    (setf (setting-value :lock-passphrase) "fixture-live")
    (let* ((desc (find-setting :lock-passphrase))
           (objects (list desc :lock-passphrase '(:passphrase "fixture-live"))))
      (check "Descriptor, keyword and plist keep passphrases out of both packet formats"
        (loop for obj in objects always
          (loop for level in '(:brief :standard :full)
                for packet = (serialize-for-agent obj :detail-level level)
                always (and (eq obj (packet-object packet))
                            (loop for format in '(:markdown :sexp)
                                  for rendered = (render-packet packet format)
                                  always (and (has rendered "[redacted]")
                                              (not (has rendered "fixture-live"))
                                              (not (has rendered "fixture-default"))))))))
      (check "UI outlines and direct controls withhold both private label and value"
        (loop for binding in (list desc :lock-passphrase)
              for field = (make-instance 'ui-text-input :object binding
                                         :label "fixture-default" :value "fixture-live")
              always (loop for text in (list (ag::ui-outline field 4) (markdown field :full))
                           always (and (has text "[redacted]") (not (has text "fixture-"))))))
      (check "Masked controls never dump their backing storage"
        (let ((text (markdown (make-instance 'ui-secret-input :value "fixture-live") :full)))
          (and (has text "[redacted]") (not (has text "fixture-live")))))
      (check "Trusted Lisp still reads the original setting"
        (and (equal "fixture-live" (setting-value :lock-passphrase))
             (equal "fixture-default" (setting-default-value desc))))))
  (let* ((path (write-text (merge-pathnames "generix/settings.lisp" dir) "fixture-generated"))
         (buffer (generix.editor:make-editor-buffer
                  :pathname path :text "fixture-unsaved" :sandbox-mode :bare)))
    (check "Generated settings and open settings buffers are metadata only"
      (loop for obj in (list path buffer)
            for packet = (serialize-for-agent obj :detail-level :full)
            always (and (has (packet-markdown packet) "withheld")
                        (not (has (packet-sexp-string packet) "fixture-generated"))
                        (not (has (packet-sexp-string packet) "fixture-unsaved"))
                        (null (packet-body packet)))))
    (check "Protect the temporary settings export without withholding the Lisp implementation"
      (and (ag::sensitive-file-p "generix/settings.tmp.lisp")
           (ag::sensitive-file-p "generix/settings.lisp.AbCd12")
           (ag::sensitive-file-p "generix/config.lisp")
           (not (ag::sensitive-file-p "generix/lisp/settings.lisp"))))))

(defun serialization-tests (dir)
  (let* ((name 'generix.protocol:invoke-command)
         (packet (serialize-for-agent name))
         (text (packet-markdown packet))
         (file (namestring (merge-pathnames "lisp/protocol.lisp" cl-user::*agentic-root*))))
    (check "A function symbol carries its home, lambda list, docstring and source form"
           (and (eq :symbol (packet-kind packet)) (eq name (packet-object packet))
                (has text "external in GENERIX.PROTOCOL") (has text "(NAME &REST ARGS)")
                (has text "live (DEFUN ...) redefinitions")
                (has text (format nil "~A:~D" file (definition-line file "(defun invoke-command")))
                (has (packet-body packet) "(defun invoke-command (name &rest args)")
                (has (packet-body packet) "(apply fn args)))")))
    (check "Brief detail names the source file and leaves the form out"
           (let ((brief (serialize-for-agent name :detail-level :brief)))
             (and (null (packet-body brief)) (has (packet-markdown brief) "protocol.lisp")
                  (< (length (packet-markdown brief)) (length text))))))
  (check "A setting keyword reports its live value"
         (has (markdown :window-gap) (format nil "**Setting**: ~D (default 12)" (setting-value :window-gap))))
  (check "A class name reports its superclasses and slots"
         (let ((text (markdown 'build-job)))
           (and (has text "standard-class") (has text "STANDARD-OBJECT") (has text "exit-code"))))
  (let ((text (markdown #'generix.protocol:find-command)))
    (check "A function object reports its kind, lambda list and definition"
           (and (has text "### Function: GENERIX.PROTOCOL:FIND-COMMAND") (has text "compiled function")
                (has text "(NAME)") (has text "(defun find-command"))))
  (check "A generic function lists its methods"
         (let ((text (markdown #'serialize-for-agent :full)))
           (and (has text "generic function") (has text "; (STRING);") (has text ":AROUND (T)"))))
  (flet ((signatures (packet)
           (loop for (key . value) in (packet-fields packet)
                 when (eql 0 (search "Methods" key))
                   append (ag::split-string value #\;))))
    (check "The full serializer packet includes every loaded method across bounded fields"
           (let* ((packet (serialize-for-agent #'serialize-for-agent :detail-level :full))
                  (lines (signatures packet)))
             (and (= (length lines) (length (sb-mop:generic-function-methods #'serialize-for-agent)))
                  (notany (lambda (line) (has line "…")) lines))))
    (check "The standard eight-method preview reports truncation and brief omits signatures"
           (let ((packet (serialize-for-agent #'serialize-for-agent)))
             (and (= 8 (length (signatures packet)))
                  (packet-truncated-p packet)
                  (null (signatures (serialize-for-agent #'serialize-for-agent :detail-level :brief)))))))
  (let ((text (markdown (make-condition 'simple-error :format-control "Disk ~A is full"
                                                      :format-arguments '("sda")))))
    (check "A condition reports its type, message and severity"
           (and (has text "### Condition: SIMPLE-ERROR") (has text "**Message**: Disk sda is full")
                (has text "**Severity**: error"))))
  (let ((trace nil))
    (handler-case (handler-bind ((error (lambda (condition)
                                          (setf trace (capture-backtrace :condition condition)))))
                    (failing-leaf 7))
      (error () nil))
    (let ((packet (serialize-for-agent trace)))
      (check "A backtrace captured in a handler keeps the failing frames and the message"
             (and (eq :backtrace (packet-kind packet)) (has (packet-body packet) "FAILING-LEAF")
                  (has (packet-markdown packet) "**Message**: Leaf 7 failed")
                  (has (packet-markdown packet) "### Backtrace: SIMPLE-ERROR")))))
  (let ((text (markdown (generix.workbench-eval:capture-incident
                         (make-condition 'simple-error :format-control "Arena exhausted")
                         :compositor :session-step))))
    (check "A compositor incident snapshot is described as a backtrace"
           (and (has text "### Backtrace: SIMPLE-ERROR in COMPOSITOR / SESSION-STEP")
                (has text "**Message**: Arena exhausted") (has text " 0: CAPTURE-INCIDENT"))))
  (let* ((source (write-text (merge-pathnames "notes.lisp" dir)
                             (format nil "~{(defun fn-~D () ~:*~D)~%~}" (loop for i below 400 collect i))))
         (secret (write-text (merge-pathnames ".env" dir) (format nil "API_KEY=hunter2~%")))
         (binary (merge-pathnames "blob.bin" dir)))
    (write-text (merge-pathnames "nested/readme.md" dir) "# Nested")
    (with-open-file (out binary :direction :output :element-type '(unsigned-byte 8))
      (write-sequence #(137 80 78 71 0 0 0 13) out))
    (let ((packet (serialize-for-agent source)))
      (check "A text file is described by its head, cut at a line, and marked truncated"
             (and (eq :file (packet-kind packet)) (packet-truncated-p packet)
                  (has (packet-markdown packet) "```lisp") (has (packet-body packet) "(defun fn-0 () 0)")
                  (not (has (packet-body packet) "(defun fn-399"))
                  (char= #\) (char (packet-body packet) (1- (length (packet-body packet)))))
                  (has (packet-markdown packet) "**Size**: 8,580 bytes")
                  (has (packet-markdown packet) "_Truncated to the :standard context budget._"))))
    (check "Brief detail gives a file's facts without its contents"
           (let ((packet (serialize-for-agent source :detail-level :brief)))
             (and (null (packet-body packet)) (has (packet-markdown packet) "**Mode**: "))))
    (check "A directory lists its entries and marks subdirectories"
           (let ((packet (serialize-for-agent dir)))
             (and (eq :directory (packet-kind packet)) (has (packet-markdown packet) "**Entries**: 4")
                  (has (packet-body packet) "nested/") (has (packet-body packet) "notes.lisp"))))
    (check "A missing path is reported as missing"
           (has (markdown (merge-pathnames "absent.txt" dir)) "**State**: missing"))
    (check "A file that looks like a credential store keeps its contents out of the packet"
           (let ((text (markdown secret :full)))
             (and (has text "withheld") (not (has text "hunter2")))))
    (let ((alias (merge-pathnames "guide.txt" dir))
          (parent (merge-pathnames "public" dir)))
      (sb-posix:symlink secret alias)
      (check "An innocuous symlink to .env is always metadata-only"
             (let ((packet (serialize-for-agent alias :detail-level :full)))
               (and (null (packet-body packet)) (has (packet-markdown packet) "symbolic link")
                    (not (has (packet-markdown packet) "hunter2")))))
      (write-text (merge-pathnames ".ssh/notes.txt" dir) "private-key-material")
      (sb-posix:symlink ".ssh" parent)
      (check "A symlinked parent cannot hide a protected directory"
             (let ((text (markdown (merge-pathnames "public/notes.txt" dir) :full)))
               (and (has text "withheld") (not (has text "private-key-material"))))))
    (check "A binary file is not shown"
           (let ((packet (serialize-for-agent binary)))
             (and (null (packet-body packet)) (has (packet-markdown packet) "binary, not shown"))))
    (check "A File Browser entry is described through its path"
           (let ((packet (serialize-for-agent (generix.file-browser::intern-fs-entry (namestring source)))))
             (and (eq :file (packet-kind packet)) (has (packet-title packet) "notes.lisp")))))
  (let ((text (markdown '(:branch "main" :dirty t :password "hunter2"))))
    (check "A property list becomes fields and secret-looking keys are redacted"
           (and (has text "### Plist: Property list, 3 keys") (has text "**branch**: \"main\"")
                (has text "**password**: [redacted]") (not (has text "hunter2")))))
  (let* ((job (make-instance 'build-job :name "nightly" :exit-code 2 :api-token "hunter2"
                                        :log (make-list 10000 :initial-element "a long log line")))
         (text (markdown job)))
    (check "A CLOS object lists bounded slot values, unbound slots and redactions"
           (and (has text "### Object: ") (has text "**Class**: BUILD-JOB") (has text "**name**: \"nightly\"")
                (has text "**exit-code**: 2") (has text "**api-token**: [redacted]")
                (has text "**owner**: <unbound>") (not (has text "hunter2"))
                (<= (length text) (detail-budget :standard)))))
  (let ((packet (serialize-for-agent (make-string 50000 :initial-element #\x))))
    (check "A long string is cut to the budget and says so"
           (and (eq :text (packet-kind packet)) (packet-truncated-p packet)
                (has (packet-title packet) "50000 characters")
                (<= (length (packet-markdown packet)) (detail-budget :standard)))))
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "host" table) "studio" (gethash "session-token" table) "hunter2")
    (check "A hash table lists its entries with the same redaction"
           (let ((text (markdown table)))
             (and (has text "Hash table, 2 entries, test EQUAL") (has text "\"studio\"")
                  (not (has text "hunter2"))))))
  (let ((text (markdown (make-process-ref (sb-posix:getpid)))))
    (check "A PID is described from /proc"
           (and (has text (format nil "### Process: sbcl [~D]" (sb-posix:getpid)))
                (has text "**Command line**: ") (has text "**Working directory**: "))))
  (check "A Process Inspector row is described as the same process"
         (let ((packet (serialize-for-agent (generix.process-inspector:read-process (sb-posix:getpid)))))
           (and (eq :process (packet-kind packet)) (has (packet-title packet) "sbcl"))))
  (check "Process Inspector rejects stale start ticks even when the PID exists"
         (let ((row (generix.process-inspector:read-process (sb-posix:getpid))))
           (incf (slot-value row 'generix.process-inspector::start))
           (let ((text (markdown row)))
             (and (has text "changed identity") (not (has text "Command line"))))))
  (check "A command line hides the values of secret-looking arguments"
         (equal '("curl" "--token" "[redacted]" "api_key=[redacted]" "https://example.org")
                (ag::redact-arguments '("curl" "--token" "hunter2" "api_key=hunter2" "https://example.org"))))
  (let* ((packet (serialize-for-agent '(:branch "main" :note "say \"hi\"")))
         (read-back (let ((*read-eval* nil)) (read-from-string (packet-sexp-string packet)))))
    (check "The S-expression form reads back as the same keywords and strings"
           (and (equal read-back (packet-sexp packet)) (eq :agent-context (first read-back))
                (eq :plist (getf (rest read-back) :kind))
                (equal "\"say \\\"hi\\\"\"" (cdr (assoc "note" (getf (rest read-back) :fields) :test #'string=)))
                (string= (render-packet packet :sexp) (packet-sexp-string packet)))))
  (check "A serializer that signals yields an error packet"
         (let ((packet (serialize-for-agent (make-instance 'grenade))))
           (and (eq :error (packet-kind packet)) (has (packet-markdown packet) "The pin was pulled"))))
  (check "A packet passes through unchanged"
         (let ((packet (serialize-for-agent "text"))) (eq packet (serialize-for-agent packet :detail-level :full))))
  (check "An unknown detail level is refused"
         (handler-case (progn (serialize-for-agent 1 :detail-level :huge) nil) (error () t)))
  (let ((samples (list 'generix.protocol:invoke-command #'serialize-for-agent :window-gap nil 42 "short"
                       (make-string 40000 :initial-element #\y) (make-condition 'type-error :datum 1 :expected-type 'string)
                       dir (merge-pathnames "notes.lisp" dir) (list 1 2 (list 3 4)) (cons 1 2)
                       (loop for i below 400 append (list (intern (format nil "K~D" i) :keyword) (make-string 300 :initial-element #\z)))
                       (make-instance 'build-job :name (make-string 5000 :initial-element #\n))
                       (make-array 5000 :initial-element 7) (find-command 'generix.session:inspect-anything)
                       (find-setting :window-gap) (make-process-ref 1) (make-instance 'grenade))))
    (check "Every packet stays inside its character budget at all three detail levels"
           (loop for level in '(:brief :standard :full)
                 always (loop for object in samples
                              for packet = (serialize-for-agent object :detail-level level)
                              always (and (<= (length (packet-markdown packet)) (detail-budget level))
                                          (<= (estimate-tokens (packet-markdown packet)) (/ (detail-budget level) 4))
                                          (plusp (length (packet-markdown packet)))
                                          (eq level (packet-detail-level packet))))))
    (check "The 400-key property list was cut and marked, not dropped"
           (let ((packet (serialize-for-agent (nth 12 samples))))
             (and (packet-truncated-p packet) (plusp (length (packet-fields packet))))))))

;;; ---------------------------------------------------------------------------
;;; Targets and dispatch
;;; ---------------------------------------------------------------------------

(defvar *sent* nil)
(defun mock-transport (target record)
  (push (cons (agent-target-id target) (dispatch-message record)) *sent*)
  (values t "accepted by the mock"))

(defun wait-for (label predicate &optional (seconds 20))
  (loop repeat (* seconds 100)
        do (agentic-poll)
           (when (funcall predicate) (return t))
           (sleep 0.01)
        finally (error "Timed out waiting for ~A" label)))

(defun toast-p (fragment)
  (find-if (lambda (n) (and (string= "agents" (note:notification-app-name n))
                            (has (note:notification-summary n) fragment)))
           (note:list-notifications)))

(defun dispatch-tests (dir)
  (reset-agentic-state)
  (note:dismiss-notification :all)
  (setf *sent* nil)
  (check "With no target registered a dispatch is recorded as failed, not signalled"
         (let ((record (present-to-agent 42)))
           (and (eq :failed (dispatch-status record)) (has (dispatch-detail record) "No agent target")
                (eq record (first (list-dispatch-history))) (toast-p "Could not send to"))))
  (let ((claude (register-agent-target :claude-main :name "claude-main" :harness :claude
                                                    :transport-fn 'mock-transport :workspace-path (namestring dir)))
        (codex (register-agent-target "codex-review" :harness :codex :transport-fn 'mock-transport :format :sexp)))
    (check "Targets are found by id, by name and by harness, in registration order"
           (and (eq claude (find-agent-target :claude-main)) (eq claude (find-agent-target "CLAUDE-MAIN"))
                (eq codex (find-agent-target "codex-review")) (equal (list claude codex) (list-agent-targets))
                (equal (list codex) (list-agent-targets :harness :codex)) (null (find-agent-target :nobody))
                (eq :idle (agent-target-state claude)) (eq 'agent-target (present-object claude))))
    (check "Registering an id again updates the same target"
           (and (eq claude (register-agent-target :claude-main :state :working :detail "reviewing"))
                (eq :working (agent-target-state claude)) (equal "claude-main" (agent-target-name claude))
                (eq :claude (agent-target-harness claude))
                (progn (setf (agent-target-state claude) :idle) (= 2 (length (list-agent-targets))))))
    (check "A new target needs a known harness and a known state"
           (and (handler-case (progn (register-agent-target :x) nil) (error () t))
                (handler-case (progn (register-agent-target :x :harness :copilot) nil) (error () t))
                (handler-case (progn (setf (agent-target-state claude) :asleep) nil) (error () t))
                (= 2 (length (list-agent-targets)))))
    (note:dismiss-notification :all)
    (let* ((object 'generix.protocol:invoke-command)
           (record (present-to-agent object :target "claude-main" :prompt "  Explain why this resolves FDEFINITION late.  "))
           (message (cdr (first *sent*))))
      (check "PRESENT-TO-AGENT delivers the prompt followed by the context packet"
             (and (eq :delivered (dispatch-status record)) (eq claude (dispatch-target record))
                  (eq :claude-main (car (first *sent*))) (string= message (dispatch-message record))
                  (eql 0 (search "Explain why this resolves FDEFINITION late." message))
                  (has message "### Symbol: GENERIX.PROTOCOL:INVOKE-COMMAND")
                  (has message "(defun invoke-command") (eq object (dispatch-object record))
                  (eq object (packet-object (dispatch-packet record)))
                  (equal "accepted by the mock" (dispatch-detail record))))
      (check "The dispatch is recorded as an inspectable presentation and announced by a toast"
             (and (eq record (first (list-dispatch-history))) (eq 'agent-dispatch-record (present-object record))
                  (has (nth-value 1 (present-object record)) "to claude-main (delivered)")
                  (toast-p "Sent to claude-main")))
      (check "Delivery marks the idle agent as working and makes it the default target"
             (and (eq :working (agent-target-state claude)) (eq claude (default-agent-target)))))
    (let ((record (present-to-agent '(:branch "main" :dirty t) :target codex :detail-level :brief)))
      (check "A target that asks for S-expressions receives one that reads back"
             (let ((form (let ((*read-eval* nil)) (read-from-string (dispatch-message record)))))
               (and (eq :agent-context (first form)) (eq :plist (getf (rest form) :kind))
                    (eq :brief (getf (rest form) :detail))
                    (equal "T" (cdr (assoc "dirty" (getf (rest form) :fields) :test #'string=)))))))
    (setf (default-agent-target) codex)
    (check "An explicit default target wins over the most recently used"
           (and (eq codex (default-agent-target)) (eq codex (dispatch-target (present-to-agent "ping")))))
    (register-agent-target :flaky :harness :agy :transport-fn (lambda (target record)
                                                                 (declare (ignore target record))
                                                                 (values nil "socket closed")))
    (register-agent-target :broken :harness :local :transport-fn (lambda (target record)
                                                                    (declare (ignore target record))
                                                                    (error "Transport exploded")))
    (register-agent-target :mute :harness :local)
    (check "A refusing, a signalling and a missing transport each record a failed dispatch with the reason"
           (and (equal "socket closed" (dispatch-detail (present-to-agent 1 :target :flaky)))
                (has (dispatch-detail (present-to-agent 1 :target :broken)) "Transport exploded")
                (has (dispatch-detail (present-to-agent 1 :target :mute)) "has no transport")
                (every (lambda (record) (eq :failed (dispatch-status record)))
                       (subseq (list-dispatch-history) 0 3))
                (eq :idle (agent-target-state (find-agent-target :flaky)))))
    (let ((*dispatch-history-limit* 5))
      (dotimes (i 8) (present-to-agent i :target claude :notify nil))
      (check "History keeps the newest records up to its limit"
             (and (= 5 (length (list-dispatch-history)))
                  (eql 7 (dispatch-object (first (list-dispatch-history)))))))
    (let* ((inbox (register-agent-target :agy-ui :harness :agy :workspace-path (namestring dir)
                                                 :transport-fn (make-inbox-transport)))
           (record (present-to-agent (merge-pathnames "notes.lisp" dir) :target inbox :prompt "Review this file."))
           (files (directory (merge-pathnames ".generix/agent-inbox/*.md" dir))))
      (check "The inbox transport writes the exact message into the workspace"
             (and (eq :delivered (dispatch-status record)) (= 1 (length files))
                  (string= (dispatch-message record) (uiop:read-file-string (first files)))
                  (has (dispatch-detail record) ".generix/agent-inbox/"))))
    (agentic-poll)
    (let* ((echo (register-agent-target :echo :name "local-echo" :harness :local
                                              :transport-fn (make-command-transport '("cat") :timeout 20)))
           (record (present-to-agent 'car :target echo :prompt "Repeat this back." :notify nil)))
      (check "A command transport returns at once with the dispatch pending and the agent working"
             (and (eq :pending (dispatch-status record)) (eq :working (agent-target-state echo))))
      (wait-for "the echo agent" (lambda () (not (eq :pending (dispatch-status record)))))
      (check "The agent's standard output becomes the response and a completed notice joins the queue"
             (let ((item (first (list-pending-attention :agent echo))))
               (and (eq :delivered (dispatch-status record))
                    (string= (dispatch-message record) (dispatch-response record))
                    item (eq :completed (attention-item-kind item)) (eq record (attention-item-payload-object item))
                    (eq :idle (agent-target-state echo))
                    (resolve-attention-item item :dismiss) (null (list-pending-attention))))))
    (let* ((failing (register-agent-target
                     :quota :name "quota-agent" :harness :local
                     :transport-fn (make-command-transport
                                    '("sh" "-c" "cat >/dev/null; echo quota exhausted >&2; exit 3") :timeout 20)))
           (record (present-to-agent "hello" :target failing :notify nil)))
      (wait-for "the failing agent" (lambda () (not (eq :pending (dispatch-status record)))))
      (check "A command that exits non-zero fails the dispatch and raises an error notice"
             (let ((item (first (list-pending-attention :agent failing))))
               (and (eq :failed (dispatch-status record)) (has (dispatch-detail record) "exited with 3")
                    (has (dispatch-detail record) "quota exhausted")
                    item (eq :error (attention-item-kind item)) (eq :blocked (agent-target-state failing))))))
    (check "Harness transports exist for Claude, Codex and a local model; unknown ones are refused"
           (and (functionp (make-harness-transport :claude)) (functionp (make-harness-transport :codex))
                (functionp (make-harness-transport :local :model "qwen3"))
                (handler-case (progn (make-harness-transport :agy) nil) (error () t))
                (handler-case (progn (make-harness-transport :local) nil) (error () t))))
    (check "Unregistering removes the target and clears a default that named it"
           (and (unregister-agent-target "codex-review") (null (find-agent-target "codex-review"))
                (not (eq codex (default-agent-target)))))))

;;; ---------------------------------------------------------------------------
;;; Attention queue
;;; ---------------------------------------------------------------------------

(defun rows-present-p (object)
  (let ((body (make-instance 'generix.apps::item-list)))
    (inspect-object object body)
    (and (ui-children body) (every (lambda (row) (typep row 'ui-node)) (ui-children body))
         (ui-children body))))

(defun attention-tests ()
  (reset-agentic-state)
  (note:dismiss-notification :all)
  (let* ((calls nil)
         (claude (register-agent-target :claude-main :name "claude-main" :harness :claude
                                                     :transport-fn 'mock-transport))
         (payload '(:tool "Bash" :command "git push origin main"))
         (item (enqueue-attention-item
                :agent claude :kind :approval :title "Run: git push origin main"
                :summary "Bash tool, 3 commits ahead" :payload-object payload
                :actions (list (cons :approve (lambda (item) (push (list :approve item) calls)))
                               (cons :deny (lambda (item) (push (list :deny item) calls)))))))
    (check "An approval joins the queue, counts on the badge and marks its agent as waiting"
           (and (equal (list item) (list-pending-attention)) (= 1 (pending-attention-count))
                (eq :pending (attention-item-status item)) (eq :claude-main (attention-item-agent-id item))
                (equal "claude-main" (attention-item-agent-name item)) (eq :claude (attention-item-harness item))
                (eq payload (attention-item-payload-object item)) (integerp (attention-item-created-ms item))
                (eq :waiting-approval (agent-target-state claude)) (eq item (find-attention-item (attention-item-id item)))
                (equal '(:approve :deny :inspect :jump) (mapcar #'car (attention-item-actions item)))
                (toast-p "claude-main needs approval")))
    (check "Inspecting leaves the item pending"
           (and (eq item (resolve-attention-item (attention-item-id item) :inspect))
                (eq :pending (attention-item-status item)) (= 1 (pending-attention-count))))
    (check "An unknown action or id is refused with a reason"
           (and (has (nth-value 1 (resolve-attention-item item :launch)) "no launch action")
                (has (nth-value 1 (resolve-attention-item -1 :approve)) "no such attention item")))
    (check "Approving runs the action, resolves the item, clears the badge and lets the agent work"
           (and (eq item (resolve-attention-item (attention-item-id item) :approve))
                (equal (list (list :approve item)) calls) (eq :resolved (attention-item-status item))
                (eq :approve (attention-item-resolution item)) (zerop (pending-attention-count))
                (null (list-pending-attention)) (eq :working (agent-target-state claude))))
    (check "A resolved item cannot be resolved again"
           (and (has (nth-value 1 (resolve-attention-item item :deny)) "already resolved") (= 1 (length calls))))
    (let ((second (enqueue-attention-item :agent :claude-main :kind :approval :title "Delete build/"
                                          :actions (list (cons :deny (lambda (item) (push (list :deny item) calls))))))
          (third (enqueue-attention-item :agent claude :kind :blocked :title "Waiting for a device lease")))
      (check "A blocked notice outranks an approval in the agent's state and both count"
             (and (= 2 (pending-attention-count)) (eq :blocked (agent-target-state claude))
                  (equal (list second third) (list-pending-attention :agent claude))
                  (equal (list third) (list-pending-attention :kind :blocked))
                  (equal '(:dismiss :inspect :jump) (mapcar #'car (attention-item-actions third)))))
      (check "Denying runs the deny action and the remaining approval decides the state"
             (and (resolve-attention-item third :dismiss) (eq :waiting-approval (agent-target-state claude))
                  (resolve-attention-item second :deny) (equal (list :deny second) (first calls))
                  (eq :deny (attention-item-resolution second)) (zerop (pending-attention-count))
                  (eq :working (agent-target-state claude))))
      (check "The approve and deny commands are offered for attention items"
             (let ((names (mapcar #'command-name (find-commands-for-type 'agent-attention-item))))
               (and (member 'approve-attention-item names) (member 'deny-attention-item names)
                    (member 'present-to-agent names) (member 'stage-for-agent names)))))
    (let ((item (enqueue-attention-item :agent claude :kind :approval :title "Force push"
                                        :actions (list (cons :approve (lambda (item)
                                                                        (declare (ignore item))
                                                                        (error "The agent went away")))))))
      (check "An action that signals leaves the item pending and reports why"
             (multiple-value-bind (done problem) (resolve-attention-item item :approve)
               (and (null done) (has problem "The agent went away") (eq :pending (attention-item-status item))
                    (= 1 (pending-attention-count)))))
      (resolve-attention-item item :deny))
    (let ((item (enqueue-attention-item :agent-id "ghost-7" :agent-name "ghost" :harness :local :kind :question
                                        :title "Which branch?" :notify nil
                                        :actions (list (cons :main (lambda (item) (push (list :main item) calls))))
                                        :action-labels '(:main "USE MAIN"))))
      (check "An agent that is not registered can still ask, with its own action and label"
             (and (equal "ghost" (attention-item-agent-name item)) (equal "ghost-7" (attention-item-agent-id item))
                  (equal '(:main :inspect :jump :dismiss) (ag::ordered-action-keys item))
                  (equal "USE MAIN" (ag::action-label item :main))
                  (equal "INSPECT CONTEXT" (ag::action-label item :inspect))
                  (resolve-attention-item item :main) (eq :main (attention-item-resolution item)))))
    (flet ((notice (title)
             (enqueue-attention-item :agent-id "ghost-7" :agent-name "ghost" :harness :local :kind :completed
                                     :title title :notify nil)))
      (let ((first (notice "Finished first")) (second (notice "Finished second")))
        (resolve-attention-item second :dismiss)
        (sleep 0.005)
        (resolve-attention-item first :dismiss)
        (check "Resolved items are kept in the order they were resolved, newest first"
               (equal (list first second) (subseq (ag::resolved-attention-items) 0 2)))
        (check "Only the newest resolved items are kept"
               (let ((ag::*resolved-limit* 1))
                 (ag::trim-resolved)
                 (equal (list first) (ag::resolved-attention-items))))))
    (agentic-poll)
    (let ((item (sb-thread:join-thread
                 (sb-thread:make-thread
                  (lambda () (enqueue-attention-item :agent :claude-main :kind :question :notify nil
                                                     :title "Asked from a worker thread"))))))
      (check "An item queued from another thread joins the queue at the next poll"
             (and (typep item 'agent-attention-item) (not (member item (list-pending-attention)))
                  (progn (agentic-poll) (member item (list-pending-attention)))
                  (= 1 (pending-attention-count))))
      (resolve-attention-item item :dismiss))
    (check "Targets, items, dispatches and packets each have an Inspector view with live chips"
           (let ((item (enqueue-attention-item :agent claude :kind :approval :title "Inspect me" :notify nil
                                               :payload-object payload))
                 (record (present-to-agent payload :target claude :notify nil)))
             (prog1 (and (rows-present-p claude) (rows-present-p record) (rows-present-p (dispatch-packet record))
                         (find "[APPROVE]" (rows-present-p item) :key #'ui-label-text :test #'string=)
                         (find payload (rows-present-p item) :key #'ui-object)
                         (find payload (rows-present-p record) :key #'ui-object))
               (resolve-attention-item item :approve))))
    (check "Agent objects describe themselves to an agent through the object protocol"
           (and (has (markdown claude) "**harness**: :CLAUDE") (has (markdown claude) "**Presentation type**: AGENT-TARGET")))))

(defun side2-recipient-tests ()
  (reset-agentic-state)
  (let ((*sent* nil))
    (flet ((agent (id)
             (let* ((daemon (make-instance 'side2:side2-daemon :endpoint nil :id id))
                    (agent (make-instance 'side2:side2-agent :daemon daemon :id 41)))
               (setf (side2:side2-agent-harness agent) "codex")
               agent)))
      (let* ((left (agent 7)) (right (agent 8))
             ;; A display name looks like the future peer's exact ID.
             (decoy (register-agent-target :local :name "side2:8:41" :harness :local
                                                   :transport-fn 'mock-transport)))
        (sync-side2-agents (list left right) nil)
        (let ((a (find-agent-target "side2:7:41"))
              (b (find-agent-target "side2:8:41")))
          (check "The bridge never borrows a transport by display name"
                 (and (eq right (agent-target-source b))
                      (eq :failed (dispatch-status
                                   (present-to-agent 1 :target "side2:8:41" :notify nil)))
                      (null *sent*)))
          (setf (agent-target-transport-fn a) 'mock-transport
                (agent-target-transport-fn b) 'mock-transport
                (default-agent-target) decoy)
          (check "Ambiguous display names fail without selecting a peer or the default"
                 (let* ((*agent-target* "codex #41")
                        (explicit (present-to-agent 1 :target "CODEX #41" :notify nil))
                        (dynamic (present-to-agent 2 :notify nil)))
                   (and (null (find-agent-target "codex #41"))
                        (eq :failed (dispatch-status explicit))
                        (has (dispatch-detail explicit) "Ambiguous agent name")
                        (eq :failed (dispatch-status dynamic))
                        (has (dispatch-detail dynamic) "Ambiguous agent name")
                        (handler-case (progn (setf (default-agent-target) "codex #41") nil)
                          (error () t))
                        (eq decoy (default-agent-target))
                        (null *sent*))))
          (check "An exact daemon and session sends once to that peer"
                 (and (eq :delivered (dispatch-status
                                      (present-to-agent 1 :target "side2:8:41" :notify nil)))
                      (equal '("side2:8:41") (mapcar #'car *sent*))))
          (sync-side2-agents (list left) nil)
          (check "The old target and missing ID cannot reach the remaining peer or the decoy"
                 (and (eq a (find-agent-target "codex #41"))
                      (eq :failed (dispatch-status (present-to-agent 1 :target b :notify nil)))
                      (eq :failed (dispatch-status
                                   (present-to-agent 1 :target "side2:8:41" :notify nil)))
                      (equal '("side2:8:41") (mapcar #'car *sent*)))))))))

(defun side2-bridge-tests ()
  (reset-agentic-state)
  (let* ((daemon (make-instance 'side2:side2-daemon :id 7 :endpoint nil))
         (agent (make-instance 'side2:side2-agent :daemon daemon :id 3))
         (prompt (make-instance 'side2:side2-prompt :daemon daemon :id 11 :epoch 1)))
    (setf (side2:side2-agent-state agent) :working (side2:side2-agent-harness agent) "claude"
          (side2:side2-agent-detail agent) "Editing lisp/session.lisp"
          (gethash (cons 'side2:side2-agent 3) (generix.side2::%daemon-tables daemon)) agent
          (side2:side2-prompt-session-id prompt) 3 (side2:side2-prompt-question prompt) "Allow git push?"
          (side2:side2-prompt-options prompt) '("Yes" "No, keep editing"))
    (sync-side2-agents (list agent) nil)
    (let ((target (find-agent-target "side2:7:3")))
      (check "A Side2 session is mirrored as a :side2 target with its state and detail"
             (and target (eq :side2 (agent-target-harness target)) (eq :working (agent-target-state target))
                  (equal "claude #3" (agent-target-name target)) (eq agent (agent-target-source target))
                  (equal "Editing lisp/session.lisp" (agent-target-detail target))))
      (check "An agent with no terminal cannot receive a paste"
             (let ((record (present-to-agent 'car :target target :notify nil)))
               (and (eq :failed (dispatch-status record))
                    (equal "No terminal for this agent" (dispatch-detail record)))))
      ;; Reach the transport's connection check with an interned, live terminal.
      (let ((terminal (side2::%ensure-terminal daemon 3)))
        (check "Without a daemon the Side2 transport reports why nothing was pasted"
               (let ((record (present-to-agent 'car :target target :notify nil)))
                 (and (eq terminal (side2:side2-agent-terminal agent))
                      (eq :failed (dispatch-status record))
                      (equal "side2d is not connected" (dispatch-detail record))))))
      (sync-side2-agents (list agent) (list prompt))
      (let ((item (first (list-pending-attention))))
        (check "An open Side2 prompt becomes a question with one action per option"
               (and item (eq :question (attention-item-kind item)) (eq prompt (attention-item-payload-object item))
                    (equal "Allow git push?" (attention-item-title item)) (equal "side2:7:3" (attention-item-agent-id item))
                    (equal '(:option-1 :option-2 :inspect :jump :dismiss) (ag::ordered-action-keys item))
                    (equal "NO, KEEP EDITING" (ag::action-label item :option-2))
                    (eq :waiting-approval (agent-target-state target))))
        (sync-side2-agents (list agent) (list prompt))
        (check "Mirroring again adds no duplicate" (= 1 (pending-attention-count)))
        (check "An answer side2d cannot take leaves the question pending"
               (multiple-value-bind (done problem) (resolve-attention-item item :option-1)
                 (and (null done) (has problem "not connected") (eq :pending (attention-item-status item)))))
        (sync-side2-agents (list agent) nil)
        (check "A missing prompt leaves the queue without claiming a remote answer"
               (and (eq :resolved (attention-item-status item))
                    (eq :no-longer-listed (attention-item-resolution item))
                    (eq :open (generix.side2:side2-prompt-status prompt))
                    (zerop (pending-attention-count)) (eq :working (agent-target-state target)))))
      (dolist (kind '(:ack :error :disconnected))
        (let ((callback nil))
          (setf (agent-target-transport-fn target)
                (ag::make-side2-transport agent (lambda (a text reply)
                                                  (declare (ignore a text))
                                                  (setf callback reply) t)))
          (let ((record (present-to-agent 'car :target target :notify nil)))
            (check "Side2 enqueue alone does not claim delivery" (eq :pending (dispatch-status record)))
            (funcall callback (list :kind kind :message "paste refused"))
            (ag::drain-mailbox)
            (check "Only the Side2 acknowledgement confirms a paste"
                   (eq (if (eq kind :ack) :delivered :failed) (dispatch-status record))))))
      (setf (side2:side2-agent-state agent) :exited)
      (sync-side2-agents (list agent) nil)
      (check "An exited Side2 session loses its target" (null (find-agent-target "side2:7:3"))))))

;;; ---------------------------------------------------------------------------
;;; Desktop badge, compatibility commands, mounted views and idle cost
;;; ---------------------------------------------------------------------------

(defun find-node (root id)
  (if (equal id (ui-id root)) root
      (loop for child in (ui-active-children root) thereis (find-node child id))))

(defun pump (s &optional (n 4)) (dotimes (i n) (session-step s :timeout-ms 8)))

(defun click-at (s x y &optional (button 272) (mods 0))
  (let ((backend (session-backend s)))
    (hal-inject-pointer-motion backend (float x 1f0) (float y 1f0))
    (pump s)
    (hal-inject-pointer-button backend button 1 mods)
    (pump s)
    (hal-inject-pointer-button backend button 0 mods)
    (pump s)))

(defun badge-mount (fp)
  (find-if (lambda (m) (and (eq :front-panel (generix.front-panel::mount-surface m))
                            (eq :agent-attention (fp:instrument-name (generix.front-panel::mounted-item m)))
                            (generix.front-panel::active-mount-p m)))
           (generix.front-panel::panel-mounts fp)))

(defun hold-other-pollers ()
  "Keep the quota and Switchyard pollers of other subsystems from firing inside the idle window."
  (dolist (name '(("GENERIX.AI-QUOTA" . "*NEXT-CHECK*") ("GENERIX.SWITCHYARD-APP" . "*NEXT-POLL*")))
    (let* ((package (find-package (car name))) (symbol (and package (find-symbol (cdr name) package))))
      (when (and symbol (boundp symbol)) (setf (symbol-value symbol) most-positive-fixnum)))))

(defun fleet-fixture (feed)
  (ecase feed
    (:leases "{\"ledgers\":[{\"device\":\"test-host\",\"state\":\"held\"}]}")
    (:fleet "{\"hosts\":[{\"id\":\"test-host\",\"observation\":{\"freshness\":\"fresh\"}}]}")
    ((:hosts :compute) "{\"hosts\":[]}")
    (:android "{\"devices\":[]}")
    (:jobs "{\"tickets\":[{\"ticket_id\":\"ticket-1\",\"status\":\"queued\"}]}")
    (:artifacts "{\"artifacts\":[]}")))

(defun side2-badge-tests ()
  (let* ((ep (make-instance 'side2:side2-endpoint :socket-path "unused.sock"))
         (daemon (make-instance 'side2:side2-daemon :id 1 :endpoint ep))
         (agent (make-instance 'side2:side2-agent :daemon daemon :id 2))
         (side2::*endpoints* (list ep))
         (side2::*model-generation* 0)
         (mc::*badge-generation* -1) (mc::*workbench-badge* "OFF"))
    (setf (side2:endpoint-daemon ep) daemon (side2:endpoint-state ep) :connected)
    (check "Connected idle Side2 reports ON" (equal "ON" (mc:side2-workbench-badge)))
    (setf (side2:side2-daemon-agents daemon) (list agent))
    (loop for state in '(:working :blocked) for label in '("1 RUN" "1 BLK") do
      (setf (side2:side2-agent-state agent) state)
      (incf side2::*model-generation*)
      (check "Side2 badge follows agent state and reuses the cached label"
             (let ((badge (mc:side2-workbench-badge)))
               (and (equal label badge) (eq badge (mc:side2-workbench-badge))))))))

(defun embedded-tests (s)
  (side2:side2-disconnect-all)
  (let* ((side-pops 0) (fleet-pops 0)
         (mc:*side2-auto-connect* nil)
         (sy:*switchyard-source* #'fleet-fixture)
         (side (mc:make-side2-workbench-view :on-pop-out (lambda () (incf side-pops))))
         (fleet (sy:make-switchyard-workbench-view :on-pop-out (lambda () (incf fleet-pops))))
         (win (invoke-command 'open-workbench nil))
         (root (ui-app-root (native-window-app win)))
         (original (copy-list (ui-children root)))
         (body (make-instance 'ui-hstack :children (list side fleet))))
    (ui-rebuild-children root (list body))
    (unwind-protect
         (progn
           (session-sync-workspace s :force t)
           (pump s)
           (mc:side2-workbench-poll)
           (check "Side2's embedded body mounts its live workspace, terminal and reviewer"
                  (and (eq root (ui-root-of side)) (member side mc::*mounted-controls*)
                       (plusp (ui-paint-count root)) (typep (find-node side :tree) 'ui-tree)
                       (let ((tabs (find-node side :tabs)))
                         (and (typep tabs 'ui-tab-view)
                              (some (lambda (title) (has title "Terminal")) (generix.ui::tab-titles tabs))
                              (some (lambda (title) (has title "Reviewer")) (generix.ui::tab-titles tabs))))))
           (loop repeat 500 do (sy:switchyard-workbench-poll)
                 until (null sy::*job*) do (sleep .002))
           (check "The fleet body shows host and compute ticket presentations in its live tabs"
                  (let* ((tabs (find-if (lambda (n) (typep n 'ui-tab-view)) (ui-children fleet)))
                         (table (and tabs (first (ui-children (first (ui-children tabs))))))
                         (jobs (and tabs (first (ui-children (fifth (ui-children tabs)))))))
                    (and (typep fleet 'ui-node) (equal (generix.ui::tab-titles tabs)
                                                       '("Hosts & Fleet" "Leases" "Compute Pool" "Artifacts" "Jobs"))
                         (typep (caar (ui-rows jobs)) 'sy:sy-job)
                         (equal "ticket-1" (sy:sy-id (caar (ui-rows jobs))))
                         (typep (caar (ui-rows table)) 'sy:sy-host)
                         (equal "test-host" (sy:sy-id (caar (ui-rows table)))))))
           (check "Rail badges report disconnected Side2 and the held fixture lease"
                  (and (equal "OFF" (mc:side2-workbench-badge)) (equal "1 BUSY" (sy:switchyard-workbench-badge))))
           (dolist (view (list side fleet))
             (ui-handle-key (find-node view :pop-out) 0 #xff0d 0 1))
           (check "Each POP OUT calls its own host callback" (= 1 side-pops fleet-pops))
           (note:dismiss-notification :all)
           (hold-other-pollers)
           (setf (generix.session::next-widget-poll s) most-positive-fixnum)
           (pump s)
           (mc:side2-workbench-poll)
           (sy:switchyard-workbench-poll)
           (dotimes (i 16)
             (mc:side2-workbench-badge) (sy:switchyard-workbench-badge)
             (mc:side2-workbench-poll) (sy:switchyard-workbench-poll)
             (session-step s :timeout-ms 0))
           (sb-ext:gc :full t)
           ;; Let SBCL's background finalizer thread finish draining closed-window
           ;; finalizers before sampling process-wide bytes consed.
           (sleep 0.05)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096)
               (mc:side2-workbench-badge) (sy:switchyard-workbench-badge)
               (mc:side2-workbench-poll) (sy:switchyard-workbench-poll)
               (session-step s :timeout-ms 0))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (check (format nil "4,096 steady session steps, view polls and badge reads: ~D B" bytes)
                      (zerop bytes)))))
      (ui-rebuild-children root original)
      (mc:side2-workbench-poll)
      (invoke-command 'close-window (window-entry win)))
    (check "Unmounting Side2 releases the embedded controller"
           (not (member side mc::*mounted-controls*)))))

(defun jump-tests (s)
  "Exercise stored entries and live text queries without contacting an agent."
  (let* ((engine (session-engine s))
         (home (engine-active-activity engine))
         (away (if (eq home :web) :dev :web))
         (entry (engine-register-native-window engine "Lamp-review" :activity away))
         (old-id (surface-entry-id entry))
         (target (register-agent-target :lamp :harness :local :window entry))
         (by-text (make-instance 'agent-target :id :text :name "Text" :harness :local :window "MP-REV"))
         (mc:*side2-auto-connect* nil))
    (unwind-protect
         (progn
           (check "A stored agent window follows its Activity and takes focus"
                  (and (eq target (jump-to-agent target))
                       (eq away (engine-active-activity engine))
                       (= old-id (engine-focused-surface-id engine))))
           (invoke-command 'switch-activity home)
           (check "Agent text can match a title fragment across Activities"
                  (and (jump-to-agent by-text) (eq away (engine-active-activity engine))
                       (= old-id (engine-focused-surface-id engine))))
           (invoke-command 'switch-activity home)
           (engine-unregister-window engine old-id)
           (let* ((new (engine-register-native-window engine "Replacement" :activity away
                                                      :app-id "example.lamp-rev"))
                  (new-id (surface-entry-id new))
                  (count (length (session-native-windows s))))
             (register-agent-target :lamp :state :working)
             (check "A state update cannot rebind a recycled window or open Mission Control"
                    (and (eq new entry) (/= old-id new-id)
                         (null (agent-target-window target))
                         (eq target (jump-to-agent target))
                         (eq home (engine-active-activity engine))
                         (= count (length (session-native-windows s)))))
             (let ((called nil))
               (setf (agent-target-jump-fn target) (lambda (arg) (setf called arg)))
               (jump-to-agent target)
               (check "A custom jump still runs for a stale window" (eq called target)))
             (check "A new app ID match can satisfy a live text query"
                    (and (jump-to-agent by-text) (eq away (engine-active-activity engine))
                         (= new-id (engine-focused-surface-id engine))))
             ;; A target retained from an older image has no saved ID.
             (setf (ag::target-window-id target) nil)
             (check "An unpinned entry cannot adopt a live occupant"
                    (null (ag::agent-window target)))
             (register-agent-target :lamp :jump-fn nil :window new)
             (check "Explicit registration can adopt the new window"
                    (eq new (ag::agent-window target)))
             (setf (agent-target-window by-text) new)
             (check "An entry assigned through the public writer also records its ID"
                    (eq new (ag::agent-window by-text)))
             (engine-unregister-window engine new-id)
             (check "Both assignments expire on close"
                    (and (null (agent-target-window target)) (null (agent-target-window by-text))))))
      (when (surface-entry-active-p entry)
        (engine-unregister-window engine (surface-entry-id entry)))
      (invoke-command 'switch-activity home)
      (unregister-agent-target target))))

(defun desktop-tests (s dir)
  (declare (ignore dir))
  (reset-agentic-state)
  (jump-tests s)
  (side2-badge-tests)
  (check "The compatibility command reports an unavailable Side2 application"
         (let ((generix.protocol::*applications* (make-hash-table)))
           (has (with-output-to-string (*trace-output*)
                  (assert (null (open-agent-desk nil)))) "Mission Control is unavailable")))
  (let* ((fp (session-front-panel s))
         (mc:*side2-auto-connect* nil)
         (agent (register-agent-target :reviewer :harness :codex :transport-fn (constantly t)))
         (item (push-attention-item :agent agent :kind :approval :title "Review the change" :notify nil)))
    (register-agentic-front-panel-widget)
    (pump s)
    (let* ((mount (badge-mount fp))
           (badge (find-node (generix.front-panel::mount-root mount) :agent-attention)))
      (check "The attention badge reports the live pending count"
             (and (equal "Agents 1" (ui-label-text badge)) (member item (list-attention-items))))
      (check "The retired desk has no application or desktop-menu entry"
             (and (null (find-application 'ag::agentic-desk)) (null (find-application 'ag::agent-desk))
                  (null (generix.desktop-menu:find-desktop-menu-item :agent-desk))))
      (click-at s (+ (generix.front-panel::mount-x mount) (ui-x badge) (floor (ui-w badge) 2))
                  (+ (generix.front-panel::mount-y mount) (ui-y badge) (floor (ui-h badge) 2)))
      (let ((win (session-side2-win s)))
        (check "Badge and both compatibility commands focus the same Mission Control window"
               (and (native-window-live-p win) (typep (native-window-app win) 'mc:mission-control-app)
                    (eq win (invoke-command 'open-agent-desk nil)) (eq win (invoke-command 'open-agentic-desk nil))
                    (= (surface-entry-id (window-entry win)) (engine-focused-surface-id (session-engine s)))))
        (let* ((*agent-target* :reviewer)
               (record (present-to-agent (window-entry win) :notify nil))
               (text (markdown win :full)))
          (check "A live window and its activity still serialize and dispatch to the selected agent"
                 (and (eq agent (active-agent-target)) (eq agent (dispatch-target record))
                      (eq :delivered (dispatch-status record))
                      (has text "Side2 Mission Control") (has text "native Lisp window")
                      (has (agent-context-summary (window-entry win)) "Side2 Mission Control")
                      (has (markdown (engine-find-activity (session-engine s)
                                     (engine-active-activity (session-engine s)))) "Side2 Mission Control")))
          (load (merge-pathnames "apps/agentic/agentic.lisp" cl-user::*agentic-root*))
          (check "Reload preserves targets, dispatch history, queue, and mounted badge"
                 (and (eq agent (find-agent-target :reviewer)) (member record (list-dispatch-history))
                      (member item (list-pending-attention)) (eq mount (badge-mount fp)))))
        (invoke-command 'close-window (window-entry win)))
      (resolve-attention-item item :approve)
      (check "Resolving through the protocol updates the mounted badge"
             (and (eq :resolved (attention-item-status item)) (equal "Agents" (ui-label-text badge))))
      (embedded-tests s)
      (fp:remove-bar-widget :agent-attention))))

(ensure-directories-exist "build/")
(with-checks ("Agentic integration")
  (with-temp-dir (dir "work-" :in (user-homedir-pathname))
    (check "The suite runs in its own home" (uiop:string-prefix-p "/tmp/generix-test-" (namestring (user-homedir-pathname))))
    (serialization-tests dir)
    (private-context-tests dir)
    (dispatch-tests dir)
    (attention-tests)
    (side2-bridge-tests)
    (side2-recipient-tests)
    (assert (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so")))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800)))
      (unwind-protect (desktop-tests s dir) (destroy-desktop-session s)))))
(format t "~&Agentic integration checks passed: ~D.~%" (check-count))
