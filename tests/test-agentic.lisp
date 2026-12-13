;;;; Agentic integration primitives: context packets, agent targets, the
;;;; attention queue, and the Agent Desk on a headless wlroots output.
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
(unless (find-package :generix.agentic)
  (load (merge-pathnames "apps/agentic/agentic.lisp" cl-user::*agentic-root*)))

(defpackage #:generix.agentic-tests
  (:use #:cl #:generix.agentic #:generix.ui #:generix.protocol #:generix.windows
        #:generix.session #:generix.tier1 #:generix.hal)
  (:local-nicknames (#:fp #:generix.front-panel) (#:note #:generix.notifications)
                    (#:side2 #:generix.side2) (#:ag #:generix.agentic)))
(in-package #:generix.agentic-tests)

(defvar *checks* 0)
(defvar *failures* nil)
(defun report-check (label thunk)
  "Run one check. A failed or signalling check is reported and the suite goes on, so one run shows every failure."
  (multiple-value-bind (ok problem) (handler-case (funcall thunk) (error (e) (values nil e)))
    (cond (ok (incf *checks*) (format t "~&[PASS] ~A~%" label))
          (t (push label *failures*)
             (format t "~&[FAIL] ~A~@[~%       ~A~]~%" label problem)))
    ok))
(defmacro check (label form) `(report-check ,label (lambda () ,form)))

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
      (check "Without a daemon the Side2 transport reports why nothing was pasted"
             (let ((record (present-to-agent 'car :target target :notify nil)))
               (and (eq :failed (dispatch-status record)) (has (dispatch-detail record) "not connected"))))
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
        (check "A prompt answered elsewhere leaves the queue and the agent's state follows side2"
               (and (eq :resolved (attention-item-status item))
                    (eq :answered-elsewhere (attention-item-resolution item))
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
;;; Desktop: badge, desk, real pointer and key events, pixels, idle cost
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

(defun desk-node (win id)
  (or (find-node (ui-app-root (native-window-app win)) id) (error "The desk has no control ~S" id)))

(defun click-node (s win id &optional (button 272) (mods 0))
  (pump s)
  (let* ((root (ui-app-root (native-window-app win))) (entry (window-entry win)) (node (desk-node win id)))
    (click-at s (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x node) (min 8 (floor (ui-w node) 2)))
              (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y node) (floor (ui-h node) 2))
              button mods)))

(defun type-keys (s text)
  (loop for ch across text
        do (hal-inject-key (session-backend s) 0 (char-code ch) 0 +hal-key-pressed+)
           (hal-inject-key (session-backend s) 0 (char-code ch) 0 +hal-key-released+)
           (pump s 2)))

(defun badge-mount (fp)
  (find-if (lambda (m) (and (eq :front-panel (generix.front-panel::mount-surface m))
                            (eq :agent-attention (fp:instrument-name (generix.front-panel::mounted-item m)))
                            (generix.front-panel::active-mount-p m)))
           (generix.front-panel::panel-mounts fp)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.025))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    ;; Python only encodes the RGBA readback from wlroots.
    (uiop:with-temporary-file (:pathname raw :stream out :directory (truename "build/")
                               :element-type '(unsigned-byte 8))
      (write-sequence rgba out) (finish-output out)
      (uiop:run-program
       (list "python3" "-c"
             "import sys,struct,zlib
from pathlib import Path
w,h=map(int,sys.argv[1:3])
raw=Path(sys.argv[3]).read_bytes()
assert len(raw)==w*h*4 and len(set(raw))>64
def chunk(tag,data):
 return struct.pack('>I',len(data))+tag+data+struct.pack('>I',zlib.crc32(tag+data))
rows=b''.join(bytes(1)+raw[i:i+4*w] for i in range(0,len(raw),4*w))
Path(sys.argv[4]).write_bytes(bytes.fromhex('89504e470d0a1a0a')+chunk(b'IHDR',struct.pack('>IIBBBBB',w,h,8,6,0,0,0))+chunk(b'IDAT',zlib.compress(rows))+chunk(b'IEND',b''))"
             (write-to-string w) (write-to-string h) (namestring raw) path)))
    (format t "~&Captured ~A~%" path)
    rgba))

(defun pixel-count (rgba rgb-color x0 y0 x1 y1)
  "Pixels inside the rectangle whose red, green and blue match the theme colour #xRRGGBBAA."
  (let ((r (ldb (byte 8 24) rgb-color)) (g (ldb (byte 8 16) rgb-color)) (b (ldb (byte 8 8) rgb-color)))
    (loop for y from y0 below y1
          sum (loop for x from x0 below x1
                    for i = (* 4 (+ x (* y 1400)))
                    count (and (= r (aref rgba i)) (= g (aref rgba (+ i 1))) (= b (aref rgba (+ i 2))))))))

(defun hold-other-pollers ()
  "Keep the quota and Switchyard pollers of other subsystems from firing inside the idle window."
  (dolist (name '(("GENERIX.AI-QUOTA" . "*NEXT-CHECK*") ("GENERIX.SWITCHYARD-APP" . "*NEXT-POLL*")))
    (let* ((package (find-package (car name))) (symbol (and package (find-symbol (cdr name) package))))
      (when (and symbol (boundp symbol)) (setf (symbol-value symbol) most-positive-fixnum)))))

(defun desktop-tests (s dir)
  (let* ((fp (session-front-panel s)) (eng (session-engine s)) (inspector (native-window-app (session-inspector-win s)))
         (decisions nil) (jumped nil) (sent nil)
         (transport (lambda (target record) (push (cons (agent-target-id target) (dispatch-message record)) sent) t)))
    (reset-agentic-state)
    (note:dismiss-notification :all)
    (let* ((claude (register-agent-target :claude-main :name "claude-main" :harness :claude :transport-fn transport
                                                       :workspace-path (namestring dir) :detail "feat/wave-d2-agentic"
                                                       :jump-fn (lambda (target) (push target jumped))))
           (codex (register-agent-target :codex-review :name "codex-review" :harness :codex :transport-fn transport
                                                       :detail "reviewing lisp/session.lisp"))
           (agy (register-agent-target :agy-ui :name "agy-ui" :harness :agy :transport-fn transport
                                               :detail "front panel mockups"))
           (local (register-agent-target :qwen-local :name "qwen-local" :harness :local :transport-fn transport
                                                     :detail "ollama on chungus2"))
           (widget (register-agentic-front-panel-widget)))
      (pump s)
      (let* ((mount (badge-mount fp)) (badge (and mount (find-node (generix.front-panel::mount-root mount) :agent-attention))))
        (check "The Front Panel mounts the attention badge as a retained bar widget"
               (and (typep widget 'fp:bar-widget) (member widget (fp:list-bar-items)) badge
                    (equal "Agents" (ui-label-text badge)) (eq :quiet ag::*badge-level*)))
        (let* ((push-item (enqueue-attention-item
                           :agent claude :kind :approval :title "Run: git push origin feat/wave-d2-agentic"
                           :summary "Bash tool, 3 commits ahead of origin"
                           :payload-object (list :tool "Bash" :command "git push origin feat/wave-d2-agentic")
                           :actions (list (cons :approve (lambda (item) (push (cons :approve item) decisions)))
                                          (cons :deny (lambda (item) (push (cons :deny item) decisions))))))
               (question (enqueue-attention-item
                          :agent codex :kind :question :title "Keep the legacy toast path in session.lisp?"
                          :summary "Two callers remain; removing it changes hit boxes"
                          :actions (list (cons :keep (lambda (item) (push (cons :keep item) decisions)))
                                         (cons :remove (lambda (item) (push (cons :remove item) decisions))))))
               (blocked (enqueue-attention-item
                         :agent agy :kind :blocked :title "Waiting for the device lease on thor"
                         :summary "Held by another session for 4 more minutes"))
               (delete-item (enqueue-attention-item
                             :agent local :kind :approval :title "Delete build/ and rebuild the HAL shims"
                             :summary "rm -rf build && make -j1 wlroots font"
                             :actions (list (cons :approve (lambda (item) (push (cons :approve item) decisions)))
                                            (cons :deny (lambda (item) (push (cons :deny item) decisions)))))))
          (check "Queued items update the badge text, its alert level and the Front Panel's dirty bit"
                 (and (= 4 (pending-attention-count)) (equal "Agents 4" (ui-label-text badge))
                      (eq :alert ag::*badge-level*) (fp:front-panel-dirty-p fp)
                      (eq :waiting-approval (agent-target-state claude)) (eq :blocked (agent-target-state agy))
                      (= 4 (length (note:list-notifications)))))
          (pump s)
          (note:dismiss-notification :all)
          (pump s)
          (multiple-value-bind (label left) (ui-mouse-doc badge)
            (check "The badge documents its count and its click"
                   (and (equal "4 agent items waiting" label) (equal "Open the Attention Queue" left))))
          (click-at s (+ (generix.front-panel::mount-x mount) (ui-x badge) (floor (ui-w badge) 2))
                    (+ (generix.front-panel::mount-y mount) (ui-y badge) (floor (ui-h badge) 2)))
          (let* ((win ag::*desk-window*) (app (and win (native-window-app win)))
                 (root (and app (ui-app-root app))) (tabs (and app (ag::desk-tabs app))))
            (check "Clicking the badge opens the Agent Desk on the Queue tab"
                   (and win (native-window-live-p win) (typep app 'agentic-desk-app) (member win (session-native-windows s))
                        (= 0 (ui-selected-index tabs))
                        (= (surface-entry-id (window-entry win)) (engine-focused-surface-id eng))))
            (engine-set-floating eng (surface-entry-id (window-entry win)) t :x 110 :y 60 :width 940 :height 580)
            (pump s 8)
            (check "The desk is a retained generix.ui tree that has painted, with live tab counts"
                   (and (plusp (ui-paint-count root)) (plusp (ui-layout-count root))
                        (equal '("Queue (4)" "Agents (4)" "History (0)") (generix.ui::tab-titles tabs))
                        (typep (desk-node win (list :attention (attention-item-id push-item) :approve)) 'ui-button)
                        (typep (desk-node win (list :attention (attention-item-id question) :keep)) 'ui-button)
                        (null (find-node root (list :attention (attention-item-id blocked) :approve)))))
            (check "Opening the desk again focuses the same window"
                   (and (eq win (invoke-command 'open-agentic-desk nil)) (= 1 (length ag::*desks*))))
            (click-node s win (list :attention (attention-item-id push-item) :approve))
            (check "One click on APPROVE runs the agent's action and updates queue, badge, tab and status"
                   (and (equal (list (cons :approve push-item)) decisions) (eq :resolved (attention-item-status push-item))
                        (= 3 (pending-attention-count)) (equal "Agents 3" (ui-label-text badge))
                        (equal "Queue (3)" (first (generix.ui::tab-titles tabs))) (eq :working (agent-target-state claude))
                        (has (ui-label-text (ag::desk-status app)) "APPROVE: Run: git push")
                        (null (find-node root (list :attention (attention-item-id push-item) :approve)))))
            (click-node s win (list :attention (attention-item-id delete-item) :deny))
            (check "One click on DENY runs the deny action"
                   (and (equal (cons :deny delete-item) (first decisions)) (eq :deny (attention-item-resolution delete-item))
                        (= 2 (pending-attention-count)) (eq :working (agent-target-state local))))
            (click-node s win (list :attention (attention-item-id question) :inspect))
            (check "INSPECT CONTEXT opens the item in the Object Inspector and leaves it pending"
                   (and (eq question (generix.apps:inspector-app-target inspector))
                        (eq :pending (attention-item-status question)) (= 2 (pending-attention-count))))
            (invoke-command 'focus-window (window-entry win))
            (click-node s win (list :attention (attention-item-id blocked) :chip) 273 #x40)
            (check "Super+right-clicking an item's chip inspects the item itself"
                   (eq blocked (generix.apps:inspector-app-target inspector)))
            (invoke-command 'focus-window (window-entry win))
            (click-node s win (list :attention (attention-item-id question) :jump))
            (check "JUMP for an agent without a window shows it on the Agents tab"
                   (and (= 1 (ui-selected-index tabs)) (eq :pending (attention-item-status question))
                        (typep (desk-node win (list :agent :codex-review :send)) 'ui-button)))
            (click-node s win (list :agent :claude-main :jump))
            (check "JUMP on an agent row runs that agent's own jump action"
                   (equal (list claude) jumped))
            (click-node s win (list :agent :qwen-local :send))
            (check "SEND OBJECT with nothing staged and no prompt explains what is missing"
                   (and (null sent) (has (ui-label-text (ag::desk-status app)) "Stage an object or type a prompt")))
            (invoke-command 'inspect-anything 'generix.protocol:invoke-command)
            (pump s)
            (click-node s win :stage-inspected)
            (check "STAGE INSPECTED stages the Inspector's object as a presentation chip"
                   (and (equal '(generix.protocol:invoke-command t) (multiple-value-list (staged-agent-object)))
                        (eq 'generix.protocol:invoke-command (ui-object (desk-node win :staged)))))
            (click-node s win :prompt)
            (type-keys s "Why late?")
            (check "Typing reaches the prompt box through real key events"
                   (equal "Why late?" (ui-value (ag::desk-prompt app))))
            (click-node s win (list :agent :qwen-local :send))
            (check "SEND OBJECT delivers the prompt and the staged object's packet to that agent"
                   (and (= 1 (length sent)) (eq :qwen-local (car (first sent)))
                        (eql 0 (search "Why late?" (cdr (first sent))))
                        (has (cdr (first sent)) "### Symbol: GENERIX.PROTOCOL:INVOKE-COMMAND")
                        (eq local (dispatch-target (first (list-dispatch-history))))
                        (equal "History (1)" (third (generix.ui::tab-titles tabs)))
                        (has (ui-label-text (ag::desk-status app)) "Sent to qwen-local")))
            (click-node s win :prompt)
            (hal-inject-key (session-backend s) 0 #xff0d 0 +hal-key-pressed+)
            (hal-inject-key (session-backend s) 0 #xff0d 0 +hal-key-released+)
            (pump s)
            (check "Return in the prompt box sends to the default agent, the one used last"
                   (and (= 2 (length sent)) (eq :qwen-local (car (first sent)))))
            (present-to-agent (window-entry win) :target codex :prompt "What is on this window?" :notify nil)
            (present-to-agent (merge-pathnames "notes.lisp" dir) :target agy :notify nil)
            (setf (ui-selected-index tabs) 2)
            (pump s)
            (let ((record (first (last (list-dispatch-history)))))
              (check "History lists every dispatch, newest first, with status and size"
                     (and (= 4 (length (list-dispatch-history)))
                          (typep (desk-node win (list :dispatch (dispatch-id record) :chip)) 'ui-presentation-chip)
                          (eq record (ui-object (desk-node win (list :dispatch (dispatch-id record) :chip))))))
              (click-node s win (list :dispatch (dispatch-id record) :payload))
              (check "Clicking a payload chip inspects the object that was sent"
                     (eq 'generix.protocol:invoke-command (generix.apps:inspector-app-target inspector)))
              (invoke-command 'focus-window (window-entry win))
              (click-node s win (list :dispatch (dispatch-id record) :chip) 273 #x40)
              (check "Super+right-clicking a dispatch inspects the record" (eq record (generix.apps:inspector-app-target inspector))))
            (let ((text (markdown (window-entry win) :full)))
              (check "The desk window describes itself to an agent, widget outline included"
                     (and (has text "### Window: Agent Desk") (has text "native Lisp window") (has text "AGENTIC-DESK-APP")
                          (has text "940 x 580 at (110, 60)") (has text "floating") (has text "ui-tab-view")
                          (has text "ui-presentation-chip") (string= text (markdown win :full)))))
            (check "An activity lists the windows it holds"
                   (let ((text (markdown (engine-find-activity eng (engine-active-activity eng)))))
                     (and (has text "### Activity: ") (has text "**Current**: yes") (has text "Agent Desk"))))
            (check "The codex dispatch carried the window packet"
                   (find-if (lambda (entry) (and (eq :codex-review (car entry)) (has (cdr entry) "### Window: Agent Desk")))
                            sent))
            ;; Reload the source under the open desk, mounted badge and live queue.
            (load (merge-pathnames "apps/agentic/agentic.lisp" cl-user::*agentic-root*))
            (pump s)
            (check "Reloading the source keeps the queue, history, targets, desk and badge"
                   (and (= 2 (pending-attention-count)) (= 4 (length (list-dispatch-history)))
                        (eq claude (find-agent-target :claude-main)) (equal (list app) ag::*desks*)
                        (eq mount (badge-mount fp)) (equal "Agents 2" (ui-label-text badge))))
            (invoke-command 'focus-window (window-entry win))
            (setf (ui-selected-index tabs) 0)
            (click-node s win (list :attention (attention-item-id question) :keep))
            (check "After the reload a custom answer button still resolves its question"
                   (and (equal (cons :keep question) (first decisions)) (eq :keep (attention-item-resolution question))
                        (= 1 (pending-attention-count)) (eq :working (agent-target-state codex))))
            (let ((item (sb-thread:join-thread
                         (sb-thread:make-thread
                          (lambda () (enqueue-attention-item :agent :agy-ui :kind :question :notify nil
                                                             :title "Asked from a worker thread"))))))
              (pump s)
              (check "The session loop itself takes in an item queued from another thread"
                     (and (member item (list-pending-attention)) (equal "Agents 2" (ui-label-text badge))
                          (find-node root (list :attention (attention-item-id item) :dismiss))))
              (resolve-attention-item item :dismiss))
            ;; Compose the proof frame: a full queue, a toast, and every LED colour.
            (let ((approval (enqueue-attention-item
                             :agent claude :kind :approval :title "Edit lisp/session.lisp (+18 -4)"
                             :summary "Wire AGENTIC-POLL next to %SYNC-SIDE2" :notify nil
                             :payload-object (merge-pathnames "lisp/session.lisp" cl-user::*agentic-root*))))
              (enqueue-attention-item :agent codex :kind :question :title "Squash the three fixup commits?"
                                      :summary "They touch only tests/test-agentic.lisp" :notify nil
                                      :actions (list (cons :squash (lambda (item) (declare (ignore item)) nil))
                                                     (cons :keep (lambda (item) (declare (ignore item)) nil))))
              (enqueue-attention-item :agent local :kind :completed :title "Summarised 14 failing checks"
                                      :summary "Reply is on the dispatch record")
              (pump s 8)
              (let* ((rgba (capture s "build/agentic-desk-demo.png")) (theme (generix.theme:active-theme))
                     (entry (window-entry win))
                     (x0 (surface-entry-x entry)) (y0 (surface-entry-y entry))
                     (x1 (+ x0 (surface-entry-width entry))) (y1 (+ y0 (surface-entry-height entry))))
                (check "The composited frame shows the desk's warning, alert, done and idle lamps"
                       (and (probe-file "build/agentic-desk-demo.png")
                            (every (lambda (colour) (>= (pixel-count rgba colour x0 y0 x1 y1) 60))
                                   (list (generix.theme:theme-warn-fg theme) (generix.theme:theme-err-fg theme)
                                         (generix.theme:theme-ok-fg theme) (generix.theme:theme-muted-fg theme)))))
                (check "The badge on the Front Panel shows the alert lamp in the same frame"
                       (>= (pixel-count rgba (generix.theme:theme-err-fg theme)
                                        (generix.front-panel::mount-x mount) (generix.front-panel::mount-y mount)
                                        (+ (generix.front-panel::mount-x mount) (ui-w badge))
                                        (+ (generix.front-panel::mount-y mount) (ui-h badge)))
                           60)))
              (setf (ui-selected-index tabs) 1)
              (pump s)
              (capture s "build/agentic-desk-agents.png")
              (setf (ui-selected-index tabs) 2)
              (pump s)
              (capture s "build/agentic-desk-history.png")
              (setf (ui-selected-index tabs) 0)
              (resolve-attention-item approval :approve))
            ;; Idle cost with the desk open, the badge mounted and items pending.
            (note:dismiss-notification :all)
            (hold-other-pollers)
            (sb-ext:gc :full t)
            (pump s 12)
            (dotimes (i 80) (session-step s :timeout-ms 0))
            (let ((paints (ui-paint-count root)) (frames (engine-frame-count eng)) (pending (pending-attention-count))
                  (start (sb-ext:get-bytes-consed)))
              (dotimes (i 4096) (session-step s :timeout-ms 0))
              (let ((bytes (- (sb-ext:get-bytes-consed) start)))
                (check (format nil "4096 idle frames with the desk open, ~D item~:P pending: ~D B, ~D repaints, ~D commits"
                               pending bytes (- (ui-paint-count root) paints) (- (engine-frame-count eng) frames))
                       (and (zerop bytes) (= paints (ui-paint-count root)) (= frames (engine-frame-count eng))
                            (plusp pending)))))
            (let ((start (sb-ext:get-bytes-consed)))
              (dotimes (i 4096) (agentic-poll))
              (let ((bytes (- (sb-ext:get-bytes-consed) start)))
                (check (format nil "4096 polls with nothing queued: ~D B" bytes) (zerop bytes))))
            (invoke-command 'close-window (window-entry win))
            (pump s)
            (check "Closing the window detaches the desk; the queue and badge live on"
                   (and (null ag::*desks*) (null ag::*desk-window*) (= 3 (pending-attention-count))
                        (equal "Agents 3" (ui-label-text badge))))
            (fp:remove-bar-widget :agent-attention)
            (pump s)
            (check "The badge can be removed like any other bar widget" (null (badge-mount fp)))))))))

(ensure-directories-exist "build/")
(let ((dir (uiop:ensure-directory-pathname (sb-posix:mkdtemp (namestring (merge-pathnames "work-XXXXXX" (user-homedir-pathname)))))))
  (unwind-protect
       (progn
         (check "The suite runs in its own home" (uiop:string-prefix-p "/tmp/generix-test-" (namestring (user-homedir-pathname))))
         (serialization-tests dir)
         (dispatch-tests dir)
         (attention-tests)
         (side2-bridge-tests)
         (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
           (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
         (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                          :width 1400 :height 800)))
           (unwind-protect (desktop-tests s dir) (destroy-desktop-session s))))
    (uiop:delete-directory-tree dir :validate t)))
(when *failures*
  (format t "~&~D check~:P failed:~%~{  ~A~%~}" (length *failures*) (reverse *failures*))
  (uiop:quit 1))
(format t "~&Agentic integration checks passed: ~D.~%" *checks*)
