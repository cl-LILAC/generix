;;;; Unified Generix Desktop MCP server (`sys_*` + federated lean `wb_*`),
;;;; live MCP call tap, and internal record types for Merge Train UI.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defpackage #:generix.agent-bus
  (:use #:cl #:generix.protocol)
  (:local-nicknames (#:agent #:generix.agentic) (#:session #:generix.session)
                    (#:tier #:generix.tier1) (#:win #:generix.windows)
                    (#:toast #:generix.notifications) (#:img #:generix.image)
                    (#:shot #:generix.screenshot-overlay) (#:ui #:generix.ui)
                    (#:mcp #:generix.mcp-core) (#:j #:generix.json))
  (:import-from #:generix.json #:parse-json #:encode-json)
  (:export
   #:bus-agent #:agent-id #:agent-name #:agent-harness #:agent-state #:agent-pid
   #:agent-cwd #:agent-repo #:agent-worktree #:agent-branch #:agent-dirty-count
   #:agent-source #:agent-detail #:agent-last-seen-ut
   #:bus-tool #:bus-tool-name #:bus-tool-namespace #:bus-tool-description
   #:bus-tool-schema #:bus-tool-handler #:bus-tool-call-count
   #:bus-event #:bus-event-id #:bus-event-timestamp-ut #:bus-event-kind
   #:bus-event-source #:bus-event-summary #:bus-event-detail
   #:worktree-info #:wt-repo #:wt-path #:wt-branch #:wt-head-sha #:wt-main-p
   #:wt-ahead #:wt-behind #:wt-dirty-count #:wt-touched-files
   #:worktree-overlap #:overlap-file #:overlap-worktrees
   #:merge-train-entry #:train-entry-id #:train-entry-repo #:train-entry-worktree
   #:train-entry-branch #:train-entry-agent-id #:train-entry-status #:train-entry-ahead
   #:train-entry-behind #:train-entry-overlaps #:train-entry-gate-command
   #:train-entry-note #:train-entry-enqueued-ut
   #:agent-bus-socket-path #:start-agent-bus-server #:stop-agent-bus-server
   #:agent-bus-running-p #:register-bus-tool #:unregister-bus-tool #:list-bus-tools
   #:dispatch-bus-mcp-request #:handle-bus-mcp-json-line
   #:bus-register-agent #:bus-unregister-agent #:bus-list-agents
   #:bus-post-event #:bus-list-events #:bus-clear-events
   #:*merge-train-store-path* #:*watched-repos* #:scan-repo-worktrees
   #:compute-worktree-overlaps #:merge-queue-list #:merge-queue-enqueue
   #:merge-queue-remove #:merge-queue-promote #:merge-queue-demote
   #:merge-queue-toggle-hold #:merge-queue-claim-next #:merge-queue-release
   #:merge-queue-rebase-entry #:merge-queue-merge-entry #:merge-queue-refresh-repo
   #:make-demo-agent-bus-state))

(in-package #:generix.agent-bus)

(defun object (&rest pairs) (apply #'j:json-object pairs))
(defun wire-name (key) (substitute #\_ #\- (string-downcase (symbol-name key))))
(defun boolean-value (v) (j:json-bool v))

(defun choice (value allowed)
  "Select a known enum without interning client input."
  (or (and (typep value '(or symbol string)) value
           (find (string value) allowed :test #'string-equal :key #'symbol-name))
      (error "Expected one of ~{~(~A~)~^, ~}" allowed)))

(defun nonempty (s)
  (and (stringp s) (plusp (length s)) (not (find (code-char 0) s)) s))

(defgeneric record-fields (record)
  (:documentation "Return keyword plist of serializable fields for RECORD."))

(defmacro define-bus-record (class doc (var label) &body fields)
  (let ((kind (intern (symbol-name class) :keyword)))
    `(progn
       (defclass ,class ()
         ,(loop for (key reader default) in fields
                collect `(,reader :initarg ,key :accessor ,reader :initform ,default))
         (:documentation ,doc))
       (define-presentation-type ,class (presentation-object) ,doc)
       (defmethod record-fields ((,var ,class))
         (list ,@(loop for (key reader) in fields unless (eq key :handler)
                       append (list key `(,reader ,var)))))
       (defmethod present-object ((,var ,class)) (values ',class ,label))
       (defmethod agent:serialize-for-agent ((,var ,class) &key (detail-level :standard))
         (declare (ignore detail-level))
         (agent:make-context-packet ,kind ,label
           :fields (loop for (key value) on (record-fields ,var) by #'cddr
                         when value append (agent:context-fields (string-capitalize key) value))))
       (defmethod inspect-object ((,var ,class) (pane generix.apps::item-list))
         (let ((packet (agent:serialize-for-agent ,var)))
           (generix.apps::show-rows pane
             (cons ,label (loop for (name . text) in (agent:packet-fields packet)
                                collect (format nil "~A  ~A" name text)))))))))

(define-bus-record bus-agent "A registered or locally discovered agent."
    (a (format nil "~A  ~(~A~) / ~(~A~)" (agent-name a) (agent-harness a) (agent-state a)))
  (:id agent-id) (:name agent-name) (:harness agent-harness :unknown)
  (:state agent-state :idle) (:pid agent-pid) (:cwd agent-cwd) (:repo agent-repo)
  (:worktree agent-worktree) (:branch agent-branch) (:dirty-count agent-dirty-count 0)
  (:source agent-source :mcp) (:detail agent-detail "") (:last-seen-ut agent-last-seen-ut (get-universal-time)))

(define-bus-record bus-tool "A callable Generix desktop MCP tool."
    (tool (bus-tool-name tool))
  (:name bus-tool-name) (:namespace bus-tool-namespace) (:description bus-tool-description)
  (:schema bus-tool-schema) (:handler bus-tool-handler) (:call-count bus-tool-call-count 0))

(define-bus-record bus-event "An event in the MCP call tap and merge train history."
    (e (format nil "~A  ~A" (bus-event-source e) (bus-event-summary e)))
  (:id bus-event-id) (:timestamp-ut bus-event-timestamp-ut (get-universal-time))
  (:kind bus-event-kind) (:source bus-event-source) (:summary bus-event-summary)
  (:detail bus-event-detail))

(defun record-json (row)
  (when row
    (let ((data (object)))
      (loop for (key value) on (record-fields row) by #'cddr do
        (setf (gethash (wire-name key) data)
              (cond ((eq key :main-p) (boolean-value value))
                    ((member key '(:worktrees :overlaps :touched-files)) (coerce value 'vector))
                    ((keywordp value) (string-downcase value))
                    (t value))))
      data)))

(defvar *registry-lock* (sb-thread:make-mutex :name "Generix desktop MCP registry"))
(defvar *agents* (object))
(defvar *events* nil)
(defvar *event-id* 0)
(defvar *tools* (object))
(defvar *federated-tools* (object))
(defvar *merge-train-store-path* nil
  "Optional override path for ~/.local/share/generix/merge-trains.sexp.")
(defvar *server* nil)
(defvar *server-lock* (sb-thread:make-mutex :name "Generix desktop MCP listener"))
(declaim (ftype function merge-queue-list train-entry-status))

(defun bus-post-event (kind source summary &key detail)
  "Append an event to the 512-entry in-memory MCP tap ring buffer."
  (sb-thread:with-mutex (*registry-lock*)
    (let ((event (make-instance 'bus-event :id (incf *event-id*) :kind kind
                                :source source :summary summary :detail detail)))
      (push event *events*)
      (let ((tail (nthcdr 511 *events*))) (when tail (setf (cdr tail) nil)))
      event)))

(defun bus-list-events (&key (limit 80))
  "Return up to LIMIT recent tap events newest-first."
  (sb-thread:with-mutex (*registry-lock*)
    (loop for e in *events* repeat (max 0 limit) collect e)))

(defun bus-clear-events ()
  "Clear the in-memory MCP tap event ring buffer."
  (sb-thread:with-mutex (*registry-lock*) (setf *events* nil)))

;;; Internal agent table helpers (kept for local UI / demo compatibility; not exposed as bus_* MCP tools).
(defun bus-register-agent (id &key name (harness :mcp) (state :idle) pid cwd repo worktree branch
                                   (source :mcp) detail)
  "Register or update an in-memory agent entry by ID."
  (unless (nonempty id) (error "An agent needs a nonempty string id"))
  (let ((a (make-instance 'bus-agent :id id :name (or name id) :harness harness :state state
                          :pid pid :cwd cwd :repo repo :worktree worktree :branch branch
                          :source source :detail (or detail ""))))
    (sb-thread:with-mutex (*registry-lock*)
      (when (and pid (not (eq source :proc))) (remhash (format nil "proc:~D" pid) *agents*))
      (setf (gethash id *agents*) a))
    (bus-post-event :agent id (format nil "~A is ~(~A~)" (agent-name a) state) :detail detail)
    a))

(defun bus-unregister-agent (id)
  "Remove agent ID from the in-memory agent table."
  (when (sb-thread:with-mutex (*registry-lock*) (remhash id *agents*))
    (bus-post-event :agent id "Unregistered") t))

(defun read-prefix (path limit)
  (unless (ignore-errors (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:lstat path))))
    (return-from read-prefix nil))
  (with-open-file (stream (uiop:parse-native-namestring path) :element-type '(unsigned-byte 8)
                          :if-does-not-exist nil)
    (when stream
      (let ((bytes (make-array limit :element-type '(unsigned-byte 8))))
        (sb-ext:octets-to-string bytes :end (read-sequence bytes stream)
          :external-format '(:utf-8 :replacement #\Replacement_Character))))))

(defun directory-key (path)
  (let* ((name (if (pathnamep path) (sb-ext:native-namestring path) path))
         (real (or (ignore-errors (sb-ext:native-namestring
                                   (truename (uiop:ensure-directory-pathname
                                              (uiop:parse-native-namestring name))))) name)))
    (unless (nonempty name) (error "Expected a nonempty directory path"))
    (if (equal real "/") real (string-right-trim "/" real))))

(defun git-location (cwd)
  "Resolve HEAD and commondir directly for normal and linked working trees."
  (labels ((line (file)
             (let ((s (read-prefix file 4096)))
               (when s (string-right-trim '(#\Return #\Newline) s))))
           (relative (base path)
             (directory-key (if (uiop:string-prefix-p "/" path) path (format nil "~A/~A" base path)))))
    (loop with root = (directory-key cwd) repeat 64
          for dot = (format nil "~A/.git" root)
          for info = (ignore-errors (sb-posix:stat dot))
          when info do
            (let* ((folder (if (sb-posix:s-isdir (sb-posix:stat-mode info)) dot
                               (let ((link (line dot)))
                                 (unless (uiop:string-prefix-p "gitdir: " link) (return))
                                 (relative root (subseq link 8)))))
                   (common (line (format nil "~A/commondir" folder)))
                   (head (line (format nil "~A/HEAD" folder)))
                   (repo (if common (relative (relative folder common) "..") root)))
              (return (values repo root (when (and head (uiop:string-prefix-p "ref: refs/heads/" head))
                                          (subseq head 16)))))
          do (let ((slash (position #\/ root :from-end t)))
               (unless (and slash (plusp slash)) (return))
               (setf root (subseq root 0 slash))))))

(defun command-harness (cmdline)
  (labels ((base (word) (subseq word (1+ (or (position #\/ word :from-end t) -1))))
           (identify (name)
             (cond ((member name '("claude" "claude.js") :test #'equal) :claude)
                   ((member name '("codex" "codex.js") :test #'equal) :codex)
                   ((member name '("agy" "antigravity") :test #'equal) :agy)
                   ((member name '("opencode" "opencode.js") :test #'equal) :opencode))))
    (let* ((args (uiop:split-string cmdline :separator (list (code-char 0))))
           (exe (base (first args))))
      (or (identify exe)
          (and (member exe '("node" "nodejs" "bun") :test #'equal)
               (second args)
               (or (identify (base (second args)))
                   (and (uiop:string-suffix-p (second args) "/@anthropic-ai/claude-code/cli.js")
                        :claude)))))))

(defun proc-agent (pid)
  (ignore-errors
    (let ((base (format nil "/proc/~D" pid)))
      (when (= (sb-posix:geteuid) (sb-posix:stat-uid (sb-posix:stat base)))
        (let ((kind (command-harness (read-prefix (concatenate 'string base "/cmdline") 4096))))
          (when kind
            (let ((cwd (ignore-errors (sb-posix:readlink (concatenate 'string base "/cwd")))))
              (multiple-value-bind (repo tree branch) (when cwd (ignore-errors (git-location cwd)))
                (make-instance 'bus-agent :id (format nil "proc:~D" pid)
                  :name (format nil "~(~A~) #~D" kind pid) :harness kind :state :working
                  :source :proc :pid pid :cwd cwd :repo repo :worktree tree :branch branch)))))))))

(defun scan-processes ()
  (let ((dir (sb-posix:opendir "/proc")) (found nil))
    (unwind-protect
         (loop repeat 16384 for entry = (sb-posix:readdir dir) until (sb-alien:null-alien entry)
               do (let ((name (sb-posix:dirent-name entry)))
                    (when (every #'digit-char-p name)
                      (let ((agent (proc-agent (parse-integer name)))) (when agent (push agent found))))))
      (sb-posix:closedir dir))
    found))

(defun refresh-processes (found)
  (let ((explicit (make-hash-table)) (previous (make-hash-table)))
    (maphash (lambda (key a)
               (cond ((eq (agent-source a) :proc)
                      (setf (gethash (agent-pid a) previous) a)
                      (remhash key *agents*))
                     ((agent-pid a) (setf (gethash (agent-pid a) explicit) a)))) *agents*)
    (dolist (a found)
      (let ((old (gethash (agent-pid a) explicit))
            (last (gethash (agent-pid a) previous)))
        (when (and last (equal (agent-worktree last) (agent-worktree a)))
          (setf (agent-dirty-count a) (agent-dirty-count last)))
        (if old
            (setf (agent-last-seen-ut old) (agent-last-seen-ut a)
                  (agent-cwd old) (or (agent-cwd old) (agent-cwd a))
                  (agent-repo old) (or (agent-repo old) (agent-repo a))
                  (agent-worktree old) (or (agent-worktree old) (agent-worktree a))
                  (agent-branch old) (or (agent-branch old) (agent-branch a)))
            (unless (gethash (agent-id a) *agents*) (setf (gethash (agent-id a) *agents*) a)))))))

(defun bus-list-agents (&key refresh-proc-p)
  "List in-memory agent entries, optionally scanning UID-owned local /proc harnesses."
  (let ((found (when refresh-proc-p (ignore-errors (scan-processes)))))
    (sb-thread:with-mutex (*registry-lock*)
      (when refresh-proc-p (refresh-processes found))
      (sort (loop for a being the hash-values of *agents* collect a) #'string< :key #'agent-id))))

;;; ---------------------------------------------------------------------------
;;; Unified MCP Tool Registry & Workbench Federation
;;; ---------------------------------------------------------------------------

(defun register-bus-tool (name description schema handler &key (namespace "sys"))
  "Register or replace a desktop MCP tool by NAME under NAMESPACE."
  (unless (and (nonempty name) (nonempty namespace) (stringp description)
               (or (functionp handler) (and (symbolp handler) (fboundp handler))))
    (error "Invalid bus tool"))
  (sb-thread:with-mutex (*registry-lock*)
    (setf (gethash name *tools*)
          (make-instance 'bus-tool :name name :description description :namespace namespace
                         :schema (or schema (mcp:mcp-schema-obj (object))) :handler handler))))

(defun unregister-bus-tool (name)
  "Remove a registered desktop MCP tool by NAME."
  (sb-thread:with-mutex (*registry-lock*) (remhash name *tools*)))

(defun desktop-call (thunk)
  "Run THUNK safely on the desktop main loop when called from a socket worker thread."
  (mcp:mcp-call-on-desktop thunk))

(defun workbench-function (name)
  (let* ((pkg (find-package :generix.workbench)) (sym (and pkg (find-symbol name pkg))))
    (when (and sym (fboundp sym)) (symbol-function sym))))

(defun workbench-handler (name dispatch)
  (lambda (args)
    ;; DISPATCH-WORKBENCH-MCP-REQUEST itself runs sandbox wb_eval_lisp off the
    ;; desktop main thread and marshals live/UI calls onto the desktop thread.
    (let* ((request (object "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                            "params" (object "name" name "arguments" args)))
           (response (funcall dispatch request))
           (problem (gethash "error" response)))
      (when problem
        (if (eql (gethash "code" problem) -32602)
            (mcp:signal-mcp-invalid-params "~A" (gethash "message" problem))
            (error "~A" (gethash "message" problem))))
      (values (gethash "result" response) :mcp))))

(defun list-bus-tools (&key namespace)
  "Return sorted list of BUS-TOOL instances (native sys_* plus federated wb_* tools)."
  (let* ((list-fn (workbench-function "LIST-WORKBENCH-MCP-TOOLS"))
         (dispatch (workbench-function "DISPATCH-WORKBENCH-MCP-REQUEST"))
         (catalog (when (and dispatch list-fn) (ignore-errors (funcall list-fn)))))
    (sb-thread:with-mutex (*registry-lock*)
      (let ((previous *federated-tools*)
            (tools (loop for t1 being the hash-values of *tools* collect t1)))
        (setf *federated-tools* (object))
        (map nil
             (lambda (desc)
               (let ((name (gethash "name" desc)))
                 (unless (or (gethash name *tools*) (gethash name *federated-tools*))
                   (let ((old (gethash name previous)))
                     (push (setf (gethash name *federated-tools*)
                                 (make-instance 'bus-tool :name name :namespace "wb"
                                   :schema (gethash "inputSchema" desc)
                                   :description (gethash "description" desc)
                                   :call-count (if old (bus-tool-call-count old) 0)
                                   :handler (workbench-handler name dispatch)))
                           tools)))))
             catalog)
        (sort (if namespace
                  (remove-if-not (lambda (tool) (equal namespace (bus-tool-namespace tool))) tools)
                  tools)
              #'string< :key #'bus-tool-name)))))

(defun schema (&rest fields)
  (let ((properties (object)) (required nil))
    (loop for (name type needed) in fields do
      (setf (gethash name properties) (object "type" type))
      (when needed (push name required)))
    (mcp:mcp-schema-obj properties :required (nreverse required))))

(defun tool-descriptor (tool)
  (object "name" (bus-tool-name tool)
          "description" (bus-tool-description tool)
          "inputSchema" (bus-tool-schema tool)))

(defun call-tool (id params)
  (let* ((name (and (hash-table-p params) (gethash "name" params)))
         (args (and name (or (gethash "arguments" params) (object))))
         (tool (and (stringp name)
                    (or (sb-thread:with-mutex (*registry-lock*) (gethash name *tools*))
                        (find name (list-bus-tools) :test #'equal :key #'bus-tool-name)))))
    (unless (and tool (hash-table-p args))
      (return-from call-tool (mcp:mcp-rpc-error id -32602 "Unknown tool or invalid arguments")))
    (handler-case
        (mcp:mcp-validate-args args (bus-tool-schema tool)
                               :allow-decimal-string-keys '("id" "window_id" "output_id"))
      (mcp:mcp-invalid-params (e)
        (return-from call-tool (mcp:mcp-rpc-error id -32602 (mcp:mcp-invalid-params-message e)))))
    (sb-thread:with-mutex (*registry-lock*) (incf (bus-tool-call-count tool)))
    (bus-post-event :tool-call (bus-tool-namespace tool) name)
    (handler-case
        (multiple-value-bind (payload mode) (funcall (bus-tool-handler tool) args)
          (mcp:mcp-rpc-result id (if (eq mode :mcp) payload (mcp:mcp-tool-result payload))))
      (mcp:mcp-invalid-params (e)
        (mcp:mcp-rpc-error id -32602 (mcp:mcp-invalid-params-message e)))
      (error (e)
        (mcp:mcp-rpc-result id (mcp:mcp-tool-error (princ-to-string e)))))))

(defun dispatch-bus-mcp-request (request)
  "Dispatch a parsed JSON-RPC 2.0 REQUEST hash-table against the unified Generix Desktop MCP server."
  (unless (hash-table-p request)
    (return-from dispatch-bus-mcp-request (mcp:mcp-rpc-error nil -32600 "Invalid request")))
  (multiple-value-bind (id has-id) (gethash "id" request)
    (let ((method (gethash "method" request)))
      (cond
        ((not (and (equal "2.0" (gethash "jsonrpc" request)) (stringp method)
                   (typep id '(or null integer string))))
         (mcp:mcp-rpc-error nil -32600 "Invalid request"))
        ((not has-id) nil)
        ((equal method "initialize")
         (mcp:mcp-rpc-result id
           (object "protocolVersion" mcp:*mcp-protocol-version*
                   "capabilities" (object "tools" (object "listChanged" :false))
                   "serverInfo" (object "name" "generix" "version" "0.2.0"
                                        "socket_path" (agent-bus-socket-path)
                                        "server_pid" (sb-posix:getpid)))))
        ((member method '("ping" "notifications/initialized") :test #'equal)
         (mcp:mcp-rpc-result id (object)))
        ((equal method "tools/list")
         (mcp:mcp-rpc-result id (object "tools" (map 'vector #'tool-descriptor (list-bus-tools)))))
        ((equal method "tools/call")
         (call-tool id (gethash "params" request)))
        (t (mcp:mcp-rpc-error id -32601 "Method not found"))))))

(defun handle-bus-mcp-json-line (line)
  "Parse and dispatch one JSON-RPC LINE against the unified Generix Desktop MCP server."
  (let ((request (handler-case (parse-json line)
                   (error () (return-from handle-bus-mcp-json-line
                               (encode-json (mcp:mcp-rpc-error nil -32700 "Parse error")))))))
    (handler-case
        (let ((reply (dispatch-bus-mcp-request request)))
          (when reply (encode-json reply)))
      (error (e)
        (encode-json (mcp:mcp-rpc-error (and (hash-table-p request) (gethash "id" request))
                                        -32603 (princ-to-string e)))))))

;;; ---------------------------------------------------------------------------
;;; Compositor & Desktop Tools (12 sys_* Tools)
;;; ---------------------------------------------------------------------------

(defun current-engine ()
  (and session:*active-session* (session:session-engine session:*active-session*)))

(defun live-windows (&key include-parked)
  (let ((engine (current-engine)))
    (when engine (tier:engine-list-all-active-surfaces engine :include-parked include-parked))))

(defvar *window-id-lock* (sb-thread:make-mutex :name "MCP window id map"))
(defvar *surface->mcp-window-id* (make-hash-table :test 'eql))
(defvar *mcp-window-id->surface* (make-hash-table :test 'eql))
(defvar *next-mcp-window-id* 0)

(defun mcp-window-id (surface-id)
  "Return a stable, small monotonic integer ID (< 2^53) for 64-bit SURFACE-ID."
  (sb-thread:with-mutex (*window-id-lock*)
    (or (gethash surface-id *surface->mcp-window-id*)
        (let ((id (incf *next-mcp-window-id*)))
          (setf (gethash surface-id *surface->mcp-window-id*) id
                (gethash id *mcp-window-id->surface*) surface-id)
          id))))

(defun %parse-int-or-decimal (raw)
  (cond
    ((integerp raw) raw)
    ((and (stringp raw) (plusp (length raw)) (every #'digit-char-p raw)) (parse-integer raw))
    (t nil)))

(defun live-window-title (entry)
  (let* ((peer (and (eq (tier:surface-entry-kind entry) :native)
                    (tier:surface-entry-peer entry)))
         (app (and peer (typep peer 'win:native-lisp-window)
                   (win:native-window-app peer)))
         (dyn (and app (ignore-errors (win:app-title app)))))
    (or (and (stringp dyn) (plusp (length dyn)) dyn)
        (tier:surface-entry-title entry)
        "")))

(defun %find-window-by-id (raw entries)
  (let ((parsed (%parse-int-or-decimal raw)))
    (when parsed
      (let ((mapped (sb-thread:with-mutex (*window-id-lock*)
                      (gethash parsed *mcp-window-id->surface*))))
        (find (or mapped parsed) entries :key #'tier:surface-entry-id)))))

(defun %find-window-by-title (query entries &optional active-ws)
  (when (nonempty query)
    (labels ((pick (predicate)
               (let ((matches (remove-if-not predicate entries)))
                 (when matches
                   (or (and active-ws
                            (find active-ws matches :key #'tier:surface-entry-activity))
                       (first matches)))))
             (str-eq (a b) (and (stringp a) (string-equal a b)))
             (str-sub (needle hay) (and (stringp hay) (search needle hay :test #'char-equal))))
      (let* ((ids (mapcar #'tier:surface-entry-id entries))
             (match
               (or (pick (lambda (e) (str-eq query (live-window-title e))))
                   (pick (lambda (e) (or (str-eq query (tier:surface-entry-title e))
                                         (str-eq query (tier:surface-entry-app-id e)))))
                   (pick (lambda (e) (or (str-sub query (live-window-title e))
                                         (str-sub query (tier:surface-entry-title e))
                                         (str-sub query (tier:surface-entry-app-id e))))))))
        (when (and match (/= (tier:surface-entry-id match) (nth (position match entries) ids)))
          (error "Window target changed. List windows again."))
        match))))

(defun %check-window-target (engine entry sid)
  (unless (and (eq engine (current-engine))
               (eq entry (tier::%find-surface-entry engine sid))
               (eq (tier:engine-active-activity engine) (tier:surface-entry-activity entry)))
    (error "Window target changed. List windows again."))
  entry)

(defun %reveal-window-target (engine entry sid)
  (unless (session:reveal-window sid)
    (error "Window target changed. List windows again."))
  (%check-window-target engine entry sid))

(defun %flush-compositor-frame (session engine)
  (tier:engine-mark-dirty engine)
  (session:session-sync-hud session)
  (let* ((pkg (find-package :generix.litho-overlays))
         (sym (and pkg (find-symbol "SYNC-LITHO-OVERLAYS" pkg))))
    (when (and sym (fboundp sym))
      (funcall sym session)))
  (tier:engine-tick engine :force-commit t :drain-events nil))

(defun window-json (entry &optional engine)
  (let* ((sid (tier:surface-entry-id entry))
         (live (live-window-title entry))
         (base (or (tier:surface-entry-title entry) ""))
         (parked (tier:surface-parked-p entry))
         (ws (tier:surface-entry-activity entry))
         (focused (and engine (eql sid (tier:engine-focused-surface-id engine)))))
    (object "id" (mcp-window-id sid)
            "surface_id" (princ-to-string sid)
            "title" live
            "base_title" base
            "app" (tier:surface-entry-app-id entry)
            "kind" (string-downcase (symbol-name (tier:surface-entry-kind entry)))
            "workspace" (and ws (string-downcase (symbol-name ws)))
            "output_id" (tier:surface-entry-output-id entry)
            "x" (tier:surface-entry-x entry)
            "y" (tier:surface-entry-y entry)
            "width" (tier:surface-entry-width entry)
            "height" (tier:surface-entry-height entry)
            "focused" (boolean-value focused)
            "floating" (boolean-value (tier:surface-entry-floating-p entry))
            "shadow_realm" (boolean-value parked))))

(defun output-json (out &optional engine)
  (let ((mode (and engine (ignore-errors (tier:engine-output-layout-mode engine (tier:output-entry-id out))))))
    (object "id" (tier:output-entry-id out)
            "x" (tier:output-entry-x out)
            "y" (tier:output-entry-y out)
            "width" (tier:output-entry-width out)
            "height" (tier:output-entry-height out)
            "scale" (/ (tier:output-entry-scale-fp out) 65536.0)
            "layout_mode" (and mode (string-downcase (symbol-name mode))))))

(defun app-name (app) (string-downcase (application-name app)))

(defun app-catalog ()
  (map 'vector (lambda (app) (object "name" (app-name app) "title" (application-title app)))
       (sort (list-applications) #'string< :key #'app-name)))

(defun system-status (args)
  (declare (ignore args))
  (let ((summary (object)) (queue (merge-queue-list)))
    (dolist (entry queue)
      (incf (gethash (string-downcase (train-entry-status entry)) summary 0)))
    (desktop-call
     (lambda ()
       (let* ((engine (current-engine))
              (workspace (when engine (string-downcase (tier:engine-active-activity engine))))
              (all-wins (live-windows :include-parked t))
              (parked-count (count-if #'tier:surface-parked-p all-wins))
              (fid (and engine (tier:engine-focused-surface-id engine)))
              (wb-open (not (null (let* ((pkg (find-package :generix.workbench))
                                         (fn (and pkg (find-symbol "%RESOLVE-MCP-WORKBENCH" pkg))))
                                    (and fn (fboundp fn) (funcall fn)))))))
         (object "server_pid" (sb-posix:getpid)
                 "socket_path" (agent-bus-socket-path)
                 "tool_count" (length (list-bus-tools))
                 "outputs" (map 'vector (lambda (o) (output-json o engine))
                                (and engine (tier:engine-list-outputs engine)))
                 "activity" workspace
                 "workspace" workspace
                 "window_count" (- (length all-wins) parked-count)
                 "shadow_realm_count" parked-count
                 "focused_window_id" (when (and fid (plusp fid)) (mcp-window-id fid))
                 "workbench_open" (boolean-value wb-open)
                 "apps" (app-catalog)
                 "merge_train" (object "total" (length queue) "statuses" summary)))))))

(defun focus-target (args)
  (desktop-call
   (lambda ()
     (let* ((engine (current-engine))
            (id (gethash "id" args))
            (title (gethash "title" args))
            (entries (live-windows :include-parked t))
            (active-ws (and engine (tier:engine-active-activity engine)))
            (entry (if id (%find-window-by-id id entries)
                       (%find-window-by-title title entries active-ws))))
       (unless entry (error "No matching window"))
       (let ((sid (tier:surface-entry-id entry)))
         (%reveal-window-target engine entry sid)
         (tier:engine-mark-dirty engine)
         (prog1 (window-json entry engine)
           (%check-window-target engine entry sid)))))))

(defun launch-app (args)
  (desktop-call
   (lambda ()
     (let* ((name (gethash "name" args)) (apps (list-applications))
            (app (or (find name apps :key #'app-name :test #'string-equal)
                     (find name apps :key #'application-title :test #'string-equal))))
       (unless app (error "No registered application named ~A" name))
       (unless (current-engine) (error "No desktop session"))
       (window-json (win:window-entry (session:open-session-tool (application-name app)))
                    (current-engine))))))

(defvar *%screenshot-seq* (cons 0 nil))

(defun %fnv1a-rgba-hash (octets)
  (let ((h #x811c9dc5))
    (declare (type (unsigned-byte 32) h))
    (dotimes (i (length octets))
      (setf h (logand #xffffffff (* (logxor h (aref octets i)) #x01000193))))
    h))

(defun %write-octets-file (path octets)
  (let ((pn (pathname path)))
    (ensure-directories-exist pn)
    (with-open-file (out pn :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede :if-does-not-exist :create)
      (write-sequence octets out))
    (namestring pn)))

(defun %default-mcp-screenshot-path (mode-str)
  (namestring
   (merge-pathnames
    (format nil "generix-screenshot-~A-~D-~D.png"
            mode-str (get-universal-time)
            (sb-ext:atomic-incf (car *%screenshot-seq*)))
    (uiop:temporary-directory))))

(defun take-screenshot (args)
  "Capture the live Generix desktop (screen, window, or region) as PNG with inline image/png block."
  (let* ((raw-mode (gethash "mode" args))
         (win-id (gethash "window_id" args))
         (win-title (gethash "window_title" args))
         (req-out-id (gethash "output_id" args))
         (req-x (gethash "x" args))
         (req-y (gethash "y" args))
         (req-w (gethash "width" args))
         (req-h (gethash "height" args))
         (req-path (gethash "path" args))
         (focus-p (eq t (gethash "focus" args)))
         (copy-p (eq t (gethash "copy_to_clipboard" args)))
         (include-image (multiple-value-bind (val present) (gethash "include_image" args)
                          (if present (eq t val) t)))
         (mode-kw (cond
                    (raw-mode
                     (let ((c (choice raw-mode '(:screen :full :output :active_window :window :region))))
                       (case c
                         ((:full :output) :screen)
                         ((:active_window :window) :window)
                         (otherwise c))))
                    ((or win-id (nonempty win-title)) :window)
                    ((or req-w req-h) :region)
                    (t :screen)))
         (mode-str (ecase mode-kw (:screen "screen") (:window "window") (:region "region"))))
    (when (eq mode-kw :region)
      (unless (and (integerp req-w) (plusp req-w) (integerp req-h) (plusp req-h))
        (error "mode=region requires positive integer width and height")))
    (when (and req-path (not (nonempty req-path)))
      (error "path must be a non-empty string"))
    (let ((snap
            (desktop-call
             (lambda ()
               (let* ((s session:*active-session*)
                      (engine (and s (session:session-engine s)))
                      (backend (and s (session:session-backend s))))
                 (unless (and s engine backend) (error "No desktop session"))
                 (let* ((entries (live-windows :include-parked focus-p))
                        (active-ws (tier:engine-active-activity engine))
                        (entry (when (eq mode-kw :window)
                                 (cond
                                   (win-id
                                    (or (%find-window-by-id win-id entries)
                                        (error "No window with id ~A" win-id)))
                                   ((nonempty win-title)
                                    (or (%find-window-by-title win-title entries active-ws)
                                        (error "No window matching title ~S" win-title)))
                                   (t
                                    (let ((fid (tier:engine-focused-surface-id engine)))
                                      (or (find fid entries :key #'tier:surface-entry-id)
                                          (error "No focused window to capture")))))))
                        (sid (and entry (tier:surface-entry-id entry)))
                        (need-flush (and entry focus-p)))
                   (when entry
                     (cond (focus-p
                            (%reveal-window-target engine entry sid)
                            (setf active-ws (tier:engine-active-activity engine)))
                           ((not (eq (tier:surface-entry-activity entry) active-ws))
                            (error "Window ~S (id ~D) is on workspace ~(~A~); focus it first or pass focus=true"
                                   (live-window-title entry) (mcp-window-id sid)
                                   (tier:surface-entry-activity entry)))))
                   (when (or need-flush (tier:engine-scene-dirty-p engine))
                     (%flush-compositor-frame s engine))
                   (when entry (%check-window-target engine entry sid))
                   (let* ((outputs (tier:engine-list-outputs engine))
                          (parsed-out-id (and req-out-id (%parse-int-or-decimal req-out-id)))
                          (out (cond
                                 (parsed-out-id
                                  (or (tier:engine-find-output engine parsed-out-id)
                                      (error "No output with id ~A" req-out-id)))
                                 (entry
                                  (or (tier:engine-find-output engine (tier:surface-entry-output-id entry))
                                      (tier:engine-find-output engine (tier:engine-output-id engine))
                                      (first outputs)))
                                 (t
                                  (or (tier:engine-find-output engine (tier:engine-output-id engine))
                                      (first outputs)))))
                          (ox (if out (tier:output-entry-x out) 0))
                          (oy (if out (tier:output-entry-y out) 0))
                          (ow (max 1 (if out (tier:output-entry-width out) (tier:engine-output-width engine))))
                          (oh (max 1 (if out (tier:output-entry-height out) (tier:engine-output-height engine))))
                          (out-id (if out (tier:output-entry-id out) (tier:engine-output-id engine)))
                          (out-scale (if out (/ (tier:output-entry-scale-fp out) 65536.0) 1.0)))
                     (multiple-value-bind (rgba bw bh)
                         (shot:capture-compositor-rgba s backend engine :output out :width ow :height oh)
                       (when entry (%check-window-target engine entry sid))
                       (multiple-value-bind (lx ly lw lh)
                           (ecase mode-kw
                             (:screen (values 0 0 ow oh))
                             (:window
                              (values (- (tier:surface-entry-x entry) ox)
                                      (- (tier:surface-entry-y entry) oy)
                                      (max 1 (tier:surface-entry-width entry))
                                      (max 1 (tier:surface-entry-height entry))))
                             (:region (values (max 0 (or req-x 0)) (max 0 (or req-y 0)) req-w req-h)))
                         (multiple-value-bind (px py pw ph)
                             (shot:screenshot-pixel-rect lx ly lw lh ow oh bw bh)
                           (let ((title (and entry (live-window-title entry))))
                             (when entry (%check-window-target engine entry sid))
                             (list rgba bw bh px py pw ph lx ly lw lh
                                   (and sid (mcp-window-id sid))
                                   (and sid (princ-to-string sid))
                                   title
                                   (string-downcase active-ws)
                                   out-id out-scale))))))))))))
      (destructuring-bind (rgba bw bh px py pw ph lx ly lw lh cap-win-id cap-sid cap-win-title ws out-id out-scale)
          snap
        (multiple-value-bind (final-rgba fw fh)
            (if (and (= px 0) (= py 0) (= pw bw) (= ph bh))
                (values rgba bw bh)
                (let* ((full (img:make-generix-image bw bh rgba :format :png :name "Capture"))
                       (cropped (img:image-crop full px py pw ph :name "Capture")))
                  (values (img:image-rgba cropped)
                          (img:image-width cropped)
                          (img:image-height cropped))))
          (let* ((png (img:encode-rgba-png final-rgba fw fh))
                 (out-path (%write-octets-file (or req-path (%default-mcp-screenshot-path mode-str)) png))
                 (hash-u32 (%fnv1a-rgba-hash final-rgba))
                 (copied (when copy-p
                           (desktop-call
                            (lambda ()
                              (let* ((s session:*active-session*)
                                     (backend (and s (session:session-backend s))))
                                (and (shot:copy-png-to-clipboard backend png) t))))))
                 (meta (object "path" out-path
                               "mode" mode-str
                               "width" fw "height" fh
                               "logical_x" lx "logical_y" ly
                               "logical_width" lw "logical_height" lh
                               "output_id" out-id "scale" out-scale
                               "workspace" ws "bytes" (length png)
                               "pixel_hash" (format nil "~8,'0x" hash-u32)
                               "copied" (boolean-value copied)
                               "image_included" (boolean-value include-image))))
            (when cap-win-id
              (setf (gethash "window_id" meta) cap-win-id
                    (gethash "surface_id" meta) cap-sid
                    (gethash "window_title" meta) (or cap-win-title "")))
            (let ((extra (when include-image
                           (list (object "type" "image"
                                         "data" (mcp:mcp-base64-encode png)
                                         "mimeType" "image/png")))))
              (values (mcp:mcp-tool-result meta :extra-content extra) :mcp))))))))

;;; --- New High-Value Desktop Introspection Tools ---

(defun %ui-node-text (node)
  (or (ignore-errors
        (let ((s (ui:ui-label-text node)))
          (when (and (stringp s) (plusp (length s))) s)))
      (ignore-errors
        (when (typep node 'ui:ui-badge)
          (let ((s (ui:ui-badge-caption node)))
            (when (and (stringp s) (plusp (length s))) s))))
      (ignore-errors
        (let ((v (ui:ui-value node)))
          (when (and (stringp v) (plusp (length v)))
            (if (> (length v) 120) (subseq v 0 120) v))))))

(defun %ui-node-to-json (node depth max-depth include-hidden counter)
  (when (and node (<= (car counter) 500))
    (let ((vis (ignore-errors (ui:ui-visible-p node))))
      (when (or include-hidden vis)
        (incf (car counter))
        (let* ((id (ignore-errors (ui:ui-id node)))
               (txt (%ui-node-text node))
               (obj (object "class" (string-downcase (symbol-name (class-name (class-of node))))
                            "id" (cond ((null id) nil)
                                       ((symbolp id) (string-downcase (symbol-name id)))
                                       (t (princ-to-string id)))
                            "x" (or (ignore-errors (ui:ui-x node)) 0)
                            "y" (or (ignore-errors (ui:ui-y node)) 0)
                            "width" (or (ignore-errors (ui:ui-w node)) 0)
                            "height" (or (ignore-errors (ui:ui-h node)) 0)
                            "visible" (boolean-value vis)
                            "enabled" (boolean-value (ignore-errors (ui:ui-enabled-p node))))))
          (when txt (setf (gethash "text" obj) txt))
          (when (and (< depth max-depth) (typep node 'ui:ui-container))
            (let ((kids (loop for k in (ignore-errors (ui:ui-children node))
                              for j = (%ui-node-to-json k (1+ depth) max-depth include-hidden counter)
                              when j collect j)))
              (when kids (setf (gethash "children" obj) (coerce kids 'vector)))))
          obj)))))

(defun inspect-ui-tree (args)
  "Inspect the retained UI widget tree and bounds of a native Generix window."
  (let ((win-id (gethash "window_id" args))
        (win-title (gethash "window_title" args))
        (max-depth (or (gethash "max_depth" args) 8))
        (include-hidden (eq t (gethash "include_hidden" args))))
    (desktop-call
     (lambda ()
       (let* ((engine (current-engine))
              (entries (live-windows :include-parked t))
              (active-ws (and engine (tier:engine-active-activity engine)))
              (entry (cond
                       (win-id (%find-window-by-id win-id entries))
                       ((nonempty win-title) (%find-window-by-title win-title entries active-ws))
                       (engine
                        (let ((fid (tier:engine-focused-surface-id engine)))
                          (or (find fid entries :key #'tier:surface-entry-id)
                              (find :native entries :key #'tier:surface-entry-kind)))))))
         (unless entry (error "No matching window to inspect"))
         (unless (eq (tier:surface-entry-kind entry) :native)
           (error "Window ~S is not a native Generix UI window (kind=~(~A~))"
                  (live-window-title entry) (tier:surface-entry-kind entry)))
         (let* ((peer (tier:surface-entry-peer entry))
                (app (and peer (typep peer 'win:native-lisp-window) (win:native-window-app peer)))
                (root (and app (typep app 'ui:ui-window-app) (ui:ui-app-root app))))
           (unless root (error "Window ~S has no retained ui-app-root" (live-window-title entry)))
           (let* ((counter (list 0))
                  (tree (%ui-node-to-json root 0 max-depth include-hidden counter)))
             (object "window" (window-json entry engine)
                     "node_count" (car counter)
                     "truncated" (boolean-value (> (car counter) 500))
                     "tree" tree))))))))

(defun %command-arg-names (cmd)
  (map 'vector (lambda (spec)
                 (if (consp spec)
                     (format nil "~(~A~):~(~A~)" (first spec) (second spec))
                     (string-downcase (princ-to-string spec))))
       (or (command-arg-specs cmd) nil)))

(defun list-desktop-commands (args)
  "List registered Generix presentation commands filtered by optional query or presentation type."
  (let* ((query (gethash "query" args))
         (ptype-str (gethash "presentation_type" args))
         (limit (or (gethash "limit" args) 50))
         (cmds (if (nonempty ptype-str)
                   (let ((pt (find ptype-str (list-presentation-types)
                                   :key (lambda (d) (symbol-name (presentation-type-name d)))
                                   :test #'string-equal)))
                     (if pt (find-commands-for-type (presentation-type-name pt)) nil))
                   (list-commands)))
         (filtered
           (sort (loop for c in cmds
                       for cname = (string-downcase (symbol-name (command-name c)))
                       for doc = (or (command-documentation c) "")
                       when (or (not (nonempty query))
                                (search query cname :test #'char-equal)
                                (search query doc :test #'char-equal))
                         collect c)
                 #'string< :key (lambda (c) (string-downcase (symbol-name (command-name c)))))))
    (object "total" (length filtered)
            "commands"
            (coerce
             (loop for c in filtered repeat limit
                   collect (object "name" (string-downcase (symbol-name (command-name c)))
                                   "package" (string-downcase (package-name (symbol-package (command-name c))))
                                   "documentation" (or (command-documentation c) "")
                                   "args" (%command-arg-names c)
                                   "keybinding" (command-keybinding-hint c)))
             'vector))))

(defparameter *%blocked-command-fragments*
  '("quit" "exit" "shutdown" "reboot" "poweroff" "suspend" "hibernate" "logout"
    "wipe" "erase" "format" "delete-all" "destroy-session")
  "Substrings of destructive command names refused by sys_run_command.")

(defun run-desktop-command (args)
  "Safely invoke a registered Generix presentation command by name."
  (let* ((raw-name (gethash "name" args))
         (win-id (gethash "window_id" args))
         (win-title (gethash "window_title" args))
         (cmd (find raw-name (list-commands)
                    :key (lambda (c) (symbol-name (command-name c)))
                    :test #'string-equal)))
    (unless cmd (error "Unknown Generix command ~S" raw-name))
    (let ((cname (string-downcase (symbol-name (command-name cmd)))))
      (when (some (lambda (frag) (search frag cname :test #'char-equal))
                  *%blocked-command-fragments*)
        (error "Refusing destructive command ~S via MCP" cname))
      (let ((specs (command-arg-specs cmd)))
        (when (> (length specs) 1)
          (error "Command ~S requires ~D arguments; only 0- or 1-argument commands are supported"
                 cname (length specs)))
        (desktop-call
         (lambda ()
           (let* ((engine (current-engine))
                  (target
                    (when (= (length specs) 1)
                      (cond
                        ((or win-id (nonempty win-title))
                         (let* ((entries (live-windows :include-parked t))
                                (ws (and engine (tier:engine-active-activity engine))))
                           (or (if win-id (%find-window-by-id win-id entries)
                                   (%find-window-by-title win-title entries ws))
                               (error "Target window not found"))))
                        (t nil))))
                  (res (if (= (length specs) 1)
                           (invoke-command (command-name cmd) target)
                           (invoke-command (command-name cmd)))))
             (object "ok" t
                     "command" cname
                     "result" (if res (princ-to-string res) nil)))))))))

(defun query-meta-run (args)
  "Query Generix Meta-Run candidates read-only without flashing the chooser UI."
  (let ((query (or (gethash "query" args) ""))
        (category (gethash "category" args))
        (limit (or (gethash "limit" args) 20)))
    (desktop-call
     (lambda ()
       (let* ((engine (current-engine))
              (app (make-instance 'generix.palette:meta-run-app)))
         (when (nonempty category)
           (let* ((norm (string-downcase (string-trim '(#\Space #\Tab) category)))
                  (kw (find norm generix.palette:*meta-run-categories*
                            :key (lambda (k) (string-downcase (symbol-name k)))
                            :test #'string=)))
             (unless kw
               (mcp:signal-mcp-invalid-params "Unknown Meta-Run category ~S" category))
             (generix.palette:meta-run-set-category app kw)))
         (generix.palette:meta-run-refresh-candidates app engine :query query)
         (let ((items (generix.palette:meta-run-results app)))
           (object "query" query
                   "category" (string-downcase (symbol-name (generix.palette:meta-run-category app)))
                   "total" (length items)
                   "results"
                   (coerce
                    (loop for item in items repeat limit
                          collect (object "kind" (string-downcase (symbol-name (generix.palette::palette-item-kind item)))
                                          "label" (generix.palette::palette-item-label item)
                                          "detail" (generix.palette::palette-item-detail item)))
                    'vector))))))))

(defun staged-agent-context (args)
  "Read the user's staged Generix agentic object (redacted packet) and pending attention queue."
  (let* ((detail-str (or (gethash "detail_level" args) "standard"))
         (detail-kw (choice detail-str '(:brief :standard :full)))
         (resolve-id (%parse-int-or-decimal (gethash "resolve_attention_id" args)))
         (resolution (gethash "resolution" args)))
    (desktop-call
     (lambda ()
       (let ((resolved-obj nil))
         (when resolve-id
           (let ((res-kw (choice (or resolution "dismiss") '(:approve :deny :dismiss))))
             (setf resolved-obj (agent:resolve-attention-item resolve-id res-kw))))
         (let* ((staged (agent:staged-agent-object))
                (packet (when staged (agent:serialize-for-agent staged :detail-level detail-kw)))
                (pending (agent:list-pending-attention)))
           (object "has_staged" (boolean-value staged)
                   "staged" (when packet
                              (object "kind" (string-downcase (symbol-name (agent:packet-kind packet)))
                                      "title" (agent:packet-title packet)
                                      "truncated" (boolean-value (agent:packet-truncated-p packet))
                                      "markdown" (agent:packet-markdown packet)))
                   "pending_attention_count" (length pending)
                   "pending_attention"
                   (coerce
                    (loop for item in pending
                          collect (object "id" (agent:attention-item-id item)
                                          "agent_id" (agent:attention-item-agent-id item)
                                          "agent_name" (agent:attention-item-agent-name item)
                                          "kind" (string-downcase (symbol-name (agent:attention-item-kind item)))
                                          "title" (agent:attention-item-title item)
                                          "summary" (agent:attention-item-summary item)
                                          "status" (string-downcase (symbol-name (agent:attention-item-status item)))))
                    'vector)
                   "resolved" (boolean-value resolved-obj))))))))

;;; ---------------------------------------------------------------------------
;;; Register All 12 Core Desktop Tools (bus_* retired; merge_* moved to Merge Train)
;;; ---------------------------------------------------------------------------

(register-bus-tool "sys_status"
  "Inspect Generix desktop status: outputs (geometry, scale, layout_mode), active workspace, window/shadow-realm counts, Workbench status, apps, and merge train summary."
  (schema) #'system-status)

(register-bus-tool "sys_list_windows"
  "List active windows across workspaces with geometry, output_id, kind, focus, floating, and optional Shadow Realm parked windows."
  (mcp:mcp-schema-obj
   (object "include_parked" (object "type" "boolean" "default" :false
                                    "description" "Include windows parked in the Shadow Realm.")))
  (lambda (args)
    (let ((inc (eq t (gethash "include_parked" args))))
      (desktop-call
       (lambda ()
         (let ((eng (current-engine)))
           (object "windows" (map 'vector (lambda (w) (window-json w eng))
                                  (live-windows :include-parked inc)))))))))

(register-bus-tool "sys_focus_window"
  "Focus a window by id (or surface_id) or live/base title, switching workspaces or recalling from Shadow Realm."
  (schema '("id" "integer") '("title" "string"))
  #'focus-target)

(register-bus-tool "sys_notify"
  "Post a native Generix desktop toast notification."
  (schema '("summary" "string" t) '("body" "string"))
  (lambda (args)
    (desktop-call
     (lambda ()
       (object "id" (toast:notification-id
                     (toast:push-notification :app-name "Generix MCP"
                                              :summary (gethash "summary" args)
                                              :body (gethash "body" args ""))))))))

(register-bus-tool "sys_list_apps"
  "List registered Generix desktop applications."
  (schema)
  (lambda (args) (declare (ignore args)) (desktop-call (lambda () (object "apps" (app-catalog))))))

(register-bus-tool "sys_launch_app"
  "Launch a registered Generix application by name or title."
  (schema '("name" "string" t))
  #'launch-app)

(register-bus-tool "sys_screenshot"
  "Capture the live Generix desktop (screen, active/target window, or region) as PNG and return metadata plus an inline MCP image/png block by default."
  (schema '("mode" "string") '("window_id" "integer") '("window_title" "string")
          '("output_id" "integer") '("x" "integer") '("y" "integer")
          '("width" "integer") '("height" "integer") '("path" "string")
          '("focus" "boolean") '("copy_to_clipboard" "boolean") '("include_image" "boolean"))
  #'take-screenshot)

(register-bus-tool "sys_inspect_ui"
  "Inspect the retained UI widget tree (node classes, ids, bounds, visibility, labels) of a native Generix window."
  (mcp:mcp-schema-obj
   (object "window_id" (object "type" "integer" "description" "Optional MCP window id or surface_id.")
           "window_title" (object "type" "string" "description" "Optional window title or app name.")
           "max_depth" (object "type" "integer" "minimum" 1 "maximum" 16 "default" 8)
           "include_hidden" (object "type" "boolean" "default" :false)))
  #'inspect-ui-tree)

(register-bus-tool "sys_list_commands"
  "List or search registered Generix presentation commands, arguments, and keybinding hints."
  (mcp:mcp-schema-obj
   (object "query" (object "type" "string" "description" "Optional substring filter on command name or docstring.")
           "presentation_type" (object "type" "string" "description" "Optional presentation type name filter.")
           "limit" (object "type" "integer" "minimum" 1 "maximum" 200 "default" 50)))
  #'list-desktop-commands)

(register-bus-tool "sys_run_command"
  "Invoke a safe registered Generix presentation command (0- or 1-arg) by name."
  (mcp:mcp-schema-obj
   (object "name" (object "type" "string" "minLength" 1 "description" "Registered command name from sys_list_commands.")
           "window_id" (object "type" "integer" "description" "Optional target window id for 1-arg window commands.")
           "window_title" (object "type" "string" "description" "Optional target window title for 1-arg window commands."))
   :required '("name"))
  #'run-desktop-command)

(register-bus-tool "sys_meta_run"
  "Search live Generix Meta-Run candidates (commands, apps, windows, Shadow Realm, browser tabs, files) read-only."
  (mcp:mcp-schema-obj
   (object "query" (object "type" "string" "description" "Search query string.")
           "category" (object "type" "string" "description" "Optional Meta-Run category filter.")
           "limit" (object "type" "integer" "minimum" 1 "maximum" 50 "default" 20)))
  #'query-meta-run)

(register-bus-tool "sys_staged_context"
  "Read the user's staged Generix desktop object (privacy-redacted serialize-for-agent packet) and pending attention queue items."
  (mcp:mcp-schema-obj
   (object "detail_level" (object "type" "string" "enum" #("brief" "standard" "full") "default" "standard")
           "resolve_attention_id" (object "type" "integer" "description" "Optional attention item integer id to resolve.")
           "resolution" (object "type" "string" "enum" #("approve" "deny" "dismiss"))))
  #'staged-agent-context)

;;; ---------------------------------------------------------------------------
;;; Unified Socket Server Lifecycle (Delegates to GENERIX.MCP-CORE)
;;; ---------------------------------------------------------------------------

(defun agent-bus-socket-path ()
  "Return the Unix domain socket path for the unified Generix Desktop MCP server."
  (or (and *server* (mcp:mcp-socket-server-path *server*))
      (nonempty (uiop:getenv "GENERIX_MCP_SOCKET"))
      (let ((dir (nonempty (uiop:getenv "XDG_RUNTIME_DIR"))))
        (when dir (format nil "~A/generix/generix-mcp.sock" (string-right-trim "/" dir))))
      "/tmp/generix-mcp.sock"))

(defun agent-bus-running-p ()
  "Return T when the unified Generix Desktop MCP server is running."
  (mcp:mcp-socket-server-running-p *server*))

(defun start-agent-bus-server (&key socket-path)
  "Start the unified Generix Desktop MCP server on SOCKET-PATH (default generix-mcp.sock)."
  (sb-thread:with-mutex (*server-lock*)
    (let ((path (namestring (or socket-path (agent-bus-socket-path)))))
      (when (agent-bus-running-p)
        (unless (equal path (mcp:mcp-socket-server-path *server*))
          (error "Generix Desktop MCP already running at ~A" (mcp:mcp-socket-server-path *server*)))
        (return-from start-agent-bus-server *server*))
      (setf *server*
            (mcp:start-mcp-socket-server
             path
             #'handle-bus-mcp-json-line
             :name "Generix Desktop MCP"
             :max-clients 32
             :context-bindings (list (cons '*merge-train-store-path* *merge-train-store-path*)))))))

(defun stop-agent-bus-server ()
  "Stop the unified Generix Desktop MCP server cleanly."
  (sb-thread:with-mutex (*server-lock*)
    (when *server*
      (mcp:stop-mcp-socket-server *server*)
      (setf *server* nil)))
  nil)
