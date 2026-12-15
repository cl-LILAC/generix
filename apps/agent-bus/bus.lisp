;;;; Global agent registry and system MCP endpoint. No desktop poller.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (require :sb-bsd-sockets))

(defpackage #:generix.agent-bus
  (:use #:cl #:generix.protocol)
  (:local-nicknames (#:agent #:generix.agentic) (#:session #:generix.session)
                    (#:tier #:generix.tier1) (#:win #:generix.windows)
                    (#:toast #:generix.notifications) (#:net #:sb-bsd-sockets)
                    (#:hal #:generix.hal) (#:img #:generix.image)
                    (#:shot #:generix.screenshot-overlay))
  (:import-from #:generix.json #:parse-json)
  (:import-from #:generix.lsp #:encode-json)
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

(defun object (&rest pairs)
  (let ((table (make-hash-table :test 'equal)))
    (loop for (key value) on pairs by #'cddr do (setf (gethash key table) value))
    table))

(defun wire-name (key)
  (substitute #\_ #\- (string-downcase (symbol-name key))))

(defun boolean-value (v) (if v t :false))

(defun choice (value allowed)
  "Select a known enum without interning client input."
  (or (and (typep value '(or symbol string)) value
           (find (string value) allowed :test #'string-equal :key #'symbol-name))
      (error "Expected one of ~{~(~A~)~^, ~}" allowed)))

(defun nonempty (s)
  (and (stringp s) (plusp (length s)) (not (find (code-char 0) s)) s))

(defgeneric record-fields (record))

;; Each field spec is (initarg public-accessor default). Keep the inspector,
;; presentation, agent packet, wire object and persistence names in sync.
(defmacro define-bus-record (class doc (var label) &body fields)
  (let ((kind (intern (symbol-name class) :keyword)))
    `(progn
       (defclass ,class ()
         ,(loop for (key reader default) in fields
                collect `(,reader :initarg ,key :accessor ,reader :initform ,default)))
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

(define-bus-record bus-tool "A callable system MCP tool."
    (tool (bus-tool-name tool))
  (:name bus-tool-name) (:namespace bus-tool-namespace) (:description bus-tool-description)
  (:schema bus-tool-schema) (:handler bus-tool-handler) (:call-count bus-tool-call-count 0))

(define-bus-record bus-event "An event in the system bus history."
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

(defvar *registry-lock* (sb-thread:make-mutex :name "Generix bus registry"))
(defvar *agents* (object))
(defvar *events* nil)
(defvar *event-id* 0)
(defvar *tools* (object))
(defvar *merge-train-store-path* nil)
(defvar *socket-worker* nil)
(declaim (ftype function merge-queue-list train-entry-status))

(defun bus-post-event (kind source summary &key detail)
  (sb-thread:with-mutex (*registry-lock*)
    (let ((event (make-instance 'bus-event :id (incf *event-id*) :kind kind
                                :source source :summary summary :detail detail)))
      (push event *events*)
      (let ((tail (nthcdr 511 *events*))) (when tail (setf (cdr tail) nil)))
      event)))

(defun bus-list-events (&key (limit 80))
  (sb-thread:with-mutex (*registry-lock*)
    (loop for e in *events* repeat (max 0 limit) collect e)))

(defun bus-clear-events ()
  (sb-thread:with-mutex (*registry-lock*) (setf *events* nil)))

(defun bus-register-agent (id &key name (harness :mcp) (state :idle) pid cwd repo worktree branch
                                    (source :mcp) detail)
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
  (when (sb-thread:with-mutex (*registry-lock*) (remhash id *agents*))
    (bus-post-event :agent id "Unregistered") t))

;;; Read only a short prefix of cmdline. Never publish arguments or environment.
(defun read-prefix (path limit)
  ;; In particular, do not wait on a FIFO pretending to be a .git file.
  (unless (ignore-errors (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:lstat path))))
    (return-from read-prefix nil))
  (with-open-file (stream (uiop:parse-native-namestring path) :element-type '(unsigned-byte 8)
                          :if-does-not-exist nil)
    (when stream
      (let ((bytes (make-array limit :element-type '(unsigned-byte 8))))
        (sb-ext:octets-to-string bytes :end (read-sequence bytes stream)
          :external-format '(:utf-8 :replacement #\Replacement_Character))))))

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
  ;; The registry mutex never covers /proc or Git I/O.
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
  (let ((found (when refresh-proc-p (ignore-errors (scan-processes)))))
    (sb-thread:with-mutex (*registry-lock*)
      (when refresh-proc-p (refresh-processes found))
      (sort (loop for a being the hash-values of *agents* collect a) #'string< :key #'agent-id))))

;;; MCP tool registry. Handlers take one arguments object and return JSON data.
(defun register-bus-tool (name description schema handler &key (namespace "sys"))
  (unless (and (nonempty name) (nonempty namespace) (stringp description)
               (or (functionp handler) (and (symbolp handler) (fboundp handler))))
    (error "Invalid bus tool"))
  (sb-thread:with-mutex (*registry-lock*)
    (setf (gethash name *tools*)
          (make-instance 'bus-tool :name name :description description :namespace namespace
                         :schema (or schema (object "type" "object")) :handler handler))))

(defun unregister-bus-tool (name)
  (sb-thread:with-mutex (*registry-lock*) (remhash name *tools*)))

(defun desktop-call (thunk)
  "Only desktop requests cross the session mailbox. No client forms are evaluated."
  (let ((s session:*active-session*))
    (cond ((not (and *socket-worker* s)) (funcall thunk))
          ((not (session:session-running-p s)) (error "Desktop session is closing"))
          (t
           (multiple-value-bind (results problem)
               (session::%session-enqueue-eval s (list 'funcall (list 'quote thunk)))
             (when problem (error "~A" problem))
             (first results))))))

(defun workbench-function (name)
  (let* ((pkg (find-package :generix.workbench)) (sym (and pkg (find-symbol name pkg))))
    (when (and sym (fboundp sym)) (symbol-function sym))))

(defvar *federated-tools* (object))

(defun %sandbox-eval-call-p (name args)
  "True when NAME is wb_eval_lisp targeting the isolated sandbox worker (off the desktop main thread)."
  (and (string= name "wb_eval_lisp")
       (let ((target (and (hash-table-p args) (gethash "target" args))))
         (or (null target)
             (and (stringp target)
                  (string= (string-downcase (string-trim '(#\Space #\Tab) target))
                           "sandbox"))))))

(defun workbench-handler (name dispatch)
  (lambda (args)
    (let* ((request (object "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                            "params" (object "name" name "arguments" args)))
           (response (if (%sandbox-eval-call-p name args)
                         ;; Sandbox eval runs in its own isolated worker mutex; keep it off
                         ;; the desktop main thread so it neither touches generix-eval-lock
                         ;; nor stalls compositor frames.
                         (funcall dispatch request)
                         (desktop-call (lambda () (funcall dispatch request)))))
           (problem (gethash "error" response)))
      (when problem (error "~A" (gethash "message" problem)))
      (values (gethash "result" response) :mcp))))

(defun list-bus-tools (&key namespace)
  ;; Resolve extensions on demand. An explicitly registered local name wins.
  (let* ((list-fn (workbench-function "LIST-WORKBENCH-MCP-TOOLS"))
         (dispatch (workbench-function "DISPATCH-WORKBENCH-MCP-REQUEST"))
         (catalog (when (and dispatch list-fn) (ignore-errors (funcall list-fn)))))
    (sb-thread:with-mutex (*registry-lock*)
      (let ((previous *federated-tools*) (tools (loop for t1 being the hash-values of *tools* collect t1)))
        (setf *federated-tools* (object))
        (map nil
             (lambda (desc)
               (let ((name (gethash "name" desc)))
                 (unless (or (gethash name *tools*) (gethash name *federated-tools*))
                   (let ((old (gethash name previous)))
                     (push (setf (gethash name *federated-tools*)
                                 (make-instance 'bus-tool :name name :namespace "wb"
                                   :schema (gethash "inputSchema" desc) :description (gethash "description" desc)
                                   :call-count (if old (bus-tool-call-count old) 0)
                                   :handler (workbench-handler name dispatch))) tools)))))
             catalog)
        (sort (if namespace (remove-if-not (lambda (tool) (equal namespace (bus-tool-namespace tool))) tools)
                  tools)
              #'string< :key #'bus-tool-name)))))

(defun schema (&rest fields)
  (let ((properties (object)) (required nil))
    (loop for (name type needed) in fields do
      (setf (gethash name properties) (object "type" type))
      (when needed (push name required)))
    (object "type" "object" "properties" properties "additionalProperties" :false
            "required" (coerce (nreverse required) 'vector))))

(defun %decimal-string-p (s)
  "True when S is a non-empty base-10 non-negative integer string."
  (and (stringp s) (plusp (length s))
       (every #'digit-char-p s)))

(defun validate-input (args schema)
  (when (hash-table-p schema)
    (map nil (lambda (key)
               (unless (nth-value 1 (gethash key args)) (error "Missing ~A" key)))
         (gethash "required" schema))
    (let ((props (gethash "properties" schema)))
      (when (hash-table-p props)
        (maphash
         (lambda (key value)
           (let* ((field (gethash key props)) (type (and field (gethash "type" field))))
             (when (and (not field) (eq :false (gethash "additionalProperties" schema)))
               (error "Unknown argument ~A" key))
             (unless (cond ((equal type "string") (and (stringp value) (not (find (code-char 0) value))))
                           ((equal type "integer")
                            (or (integerp value)
                                (and (member key '("id" "window_id" "output_id") :test #'equal)
                                     (%decimal-string-p value))))
                           ((equal type "boolean") (member value '(t :false)))
                           (t t))
               (error "Expected ~A for ~A" type key))))
         args)))))

(defun tool-descriptor (tool)
  (object "name" (bus-tool-name tool) "description" (bus-tool-description tool)
          "inputSchema" (bus-tool-schema tool)))

(defun rpc-error (id code message)
  (object "jsonrpc" "2.0" "id" id "error" (object "code" code "message" message)))

(defun rpc-result (id result)
  (object "jsonrpc" "2.0" "id" id "result" result))

(defun tool-result (value &optional failure)
  (let ((data (if (hash-table-p value) value (object (if failure "error" "value") value))))
    (object "content" (vector (object "type" "text" "text"
                                     (if (stringp value) value (encode-json data))))
            "isError" (boolean-value failure) "structuredContent" data)))

(defun call-tool (id params)
  (let* ((name (and (hash-table-p params) (gethash "name" params)))
         (args (and name (gethash "arguments" params (object))))
         (tool (and (stringp name)
                    (or (sb-thread:with-mutex (*registry-lock*) (gethash name *tools*))
                        (find name (list-bus-tools) :test #'equal :key #'bus-tool-name)))))
    (unless (and tool (hash-table-p args))
      (return-from call-tool (rpc-error id -32602 "Unknown tool or invalid arguments")))
    (handler-case (validate-input args (bus-tool-schema tool))
      (error (e) (return-from call-tool (rpc-error id -32602 (princ-to-string e)))))
    (sb-thread:with-mutex (*registry-lock*) (incf (bus-tool-call-count tool)))
    (bus-post-event :tool-call (bus-tool-namespace tool) name)
    (rpc-result id
      (handler-case
          (multiple-value-bind (payload mode) (funcall (bus-tool-handler tool) args)
            (if (eq mode :mcp) payload (tool-result payload)))
        (error (e) (tool-result (princ-to-string e) t))))))

(defun dispatch-bus-mcp-request (request)
  (unless (hash-table-p request)
    (return-from dispatch-bus-mcp-request (rpc-error nil -32600 "Invalid request")))
  (multiple-value-bind (id has-id) (gethash "id" request)
    (let ((method (gethash "method" request)))
      (cond
        ((not (and (equal "2.0" (gethash "jsonrpc" request)) (stringp method)
                   (typep id '(or null integer string))))
         (rpc-error nil -32600 "Invalid request"))
        ((not has-id) nil)
        ((equal method "initialize")
         (rpc-result id (object "protocolVersion" "2025-06-18"
                                "capabilities" (object "tools" (object "listChanged" :false))
                                "serverInfo" (object "name" "generix" "version" "0.1.0"))))
        ((member method '("ping" "notifications/initialized") :test #'equal) (rpc-result id (object)))
        ((equal method "tools/list")
         (rpc-result id (object "tools" (map 'vector #'tool-descriptor (list-bus-tools)))))
        ((equal method "tools/call") (call-tool id (gethash "params" request)))
        (t (rpc-error id -32601 "Method not found"))))))

(defun handle-bus-mcp-json-line (line)
  (let ((request (handler-case (parse-json line)
                   (error () (return-from handle-bus-mcp-json-line
                               (encode-json (rpc-error nil -32700 "Parse error")))))))
    (handler-case
        (let ((reply (dispatch-bus-mcp-request request))) (when reply (encode-json reply)))
      (error (e) (encode-json (rpc-error (and (hash-table-p request) (gethash "id" request))
                                         -32603 (princ-to-string e)))))))

;;; Compositor tools. A standalone server can still list apps and report zero
;;; windows and outputs when there is no live session.
(defun current-engine ()
  (and session:*active-session* (session:session-engine session:*active-session*)))

(defun live-windows ()
  (let ((engine (current-engine))) (when engine (tier:engine-list-all-active-surfaces engine))))

(defvar *window-id-lock* (sb-thread:make-mutex :name "MCP window id map"))
(defvar *surface->mcp-window-id* (make-hash-table :test 'eql)
  "Map internal 64-bit SURFACE-ENTRY-ID to a small JSON-safe integer (< 2^53).")
(defvar *mcp-window-id->surface* (make-hash-table :test 'eql)
  "Reverse map from small JSON-safe MCP window ID back to internal 64-bit SURFACE-ENTRY-ID.")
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
  "Parse integer or base-10 decimal string RAW into an integer, or NIL."
  (cond
    ((integerp raw) raw)
    ((%decimal-string-p raw) (parse-integer raw))
    (t nil)))

(defun live-window-title (entry)
  "Return ENTRY's live displayed title (querying APP-TITLE on native Lisp windows),
falling back to SURFACE-ENTRY-TITLE."
  (let* ((peer (and (eq (tier:surface-entry-kind entry) :native)
                    (tier:surface-entry-peer entry)))
         (app (and peer (typep peer 'win:native-lisp-window)
                   (win:native-window-app peer)))
         (dyn (and app (ignore-errors (win:app-title app)))))
    (or (and (stringp dyn) (plusp (length dyn)) dyn)
        (tier:surface-entry-title entry)
        "")))

(defun %find-window-by-id (raw entries)
  "Locate a live window in ENTRIES by small MCP window ID or raw 64-bit surface ID (int or string)."
  (let ((parsed (%parse-int-or-decimal raw)))
    (when parsed
      (let ((mapped (sb-thread:with-mutex (*window-id-lock*)
                      (gethash parsed *mcp-window-id->surface*))))
        (or (and mapped (find mapped entries :key #'tier:surface-entry-id))
            (find parsed entries :key #'tier:surface-entry-id))))))

(defun %find-window-by-title (query entries &optional active-ws)
  "Match QUERY against ENTRIES by live displayed title, base title, or app-id:
exact case-insensitive live title first, then exact base title/app-id, then substring match."
  (when (nonempty query)
    (labels ((pick (predicate)
               (let ((matches (remove-if-not predicate entries)))
                 (when matches
                   (or (and active-ws
                            (find active-ws matches :key #'tier:surface-entry-activity))
                       (first matches)))))
             (str-eq (a b) (and (stringp a) (string-equal a b)))
             (str-sub (needle hay) (and (stringp hay) (search needle hay :test #'char-equal))))
      (or (pick (lambda (e) (str-eq query (live-window-title e))))
          (pick (lambda (e) (or (str-eq query (tier:surface-entry-title e))
                                (str-eq query (tier:surface-entry-app-id e)))))
          (pick (lambda (e) (or (str-sub query (live-window-title e))
                                (str-sub query (tier:surface-entry-title e))
                                (str-sub query (tier:surface-entry-app-id e)))))))))

(defun %switch-to-window-workspace (engine entry)
  "Switch ENGINE to ENTRY's workspace via SWITCH-ACTIVITY (falling back to ENGINE-SET-ACTIVITY)."
  (let ((target-ws (tier:surface-entry-activity entry)))
    (unless (eq target-ws (tier:engine-active-activity engine))
      (if (find-command 'switch-activity)
          (invoke-command 'switch-activity target-ws)
          (tier:engine-set-activity engine target-ws))
      t)))

(defun %flush-compositor-frame (session engine)
  "Synchronize dirty native windows/chrome and commit a Tier 0 scene frame before pixel readback."
  (tier:engine-mark-dirty engine)
  (session:session-sync-hud session)
  (let* ((pkg (find-package :generix.litho-overlays))
         (sym (and pkg (find-symbol "SYNC-LITHO-OVERLAYS" pkg))))
    (when (and sym (fboundp sym))
      (funcall sym session)))
  (tier:engine-tick engine :force-commit t :drain-events nil))

(defun window-json (entry)
  (let* ((sid (tier:surface-entry-id entry))
         (live (live-window-title entry))
         (base (or (tier:surface-entry-title entry) "")))
    (object "id" (mcp-window-id sid)
            "surface_id" (princ-to-string sid)
            "title" live
            "base_title" base
            "app" (tier:surface-entry-app-id entry)
            "floating" (boolean-value (tier:surface-entry-floating-p entry))
            "workspace" (string-downcase (tier:surface-entry-activity entry)))))

(defun output-json (out)
  (object "id" (tier:output-entry-id out) "x" (tier:output-entry-x out) "y" (tier:output-entry-y out)
          "width" (tier:output-entry-width out) "height" (tier:output-entry-height out)
          "scale" (/ (tier:output-entry-scale-fp out) 65536.0)))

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
              (workspace (when engine (string-downcase (tier:engine-active-activity engine)))))
         (object "outputs" (map 'vector #'output-json (and engine (tier:engine-list-outputs engine)))
                 "activity" workspace "workspace" workspace "window_count" (length (live-windows))
                 "apps" (app-catalog) "agent_count" (length (bus-list-agents))
                 "merge_train" (object "total" (length queue) "statuses" summary)))))))

(defun focus-target (args)
  (desktop-call
   (lambda ()
     (let* ((engine (current-engine)) (id (gethash "id" args)) (title (gethash "title" args))
            (entries (live-windows))
            (active-ws (and engine (tier:engine-active-activity engine)))
            (entry (if id (%find-window-by-id id entries)
                       (%find-window-by-title title entries active-ws))))
       (unless entry (error "No matching window"))
       (%switch-to-window-workspace engine entry)
       (invoke-command 'focus-window entry)
       (tier:engine-mark-dirty engine)
       (window-json entry)))))

(defun launch-app (args)
  (desktop-call
   (lambda ()
     (let* ((name (gethash "name" args)) (apps (list-applications))
            (app (or (find name apps :key #'app-name :test #'string-equal)
                     (find name apps :key #'application-title :test #'string-equal))))
       (unless app (error "No registered application named ~A" name))
       (unless (current-engine) (error "No desktop session"))
       (window-json (win:window-entry (session:open-session-tool (application-name app))))))))

(defparameter *%base64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  "RFC 4648 base64 encoding alphabet for inline MCP image blocks.")

(defvar *%screenshot-seq* (cons 0 nil)
  "Monotonic atomic counter for unique default screenshot filenames.")

(defun %base64-encode-octets (octets)
  "Encode octet vector OCTETS to a standard RFC 4648 base64 string."
  (let* ((len (length octets))
         (out-len (* 4 (ceiling len 3)))
         (out (make-string out-len))
         (alpha *%base64-alphabet*)
         (oi 0))
    (loop for i from 0 below len by 3
          for b0 = (aref octets i)
          for has1 = (< (1+ i) len)
          for has2 = (< (+ i 2) len)
          for b1 = (if has1 (aref octets (1+ i)) 0)
          for b2 = (if has2 (aref octets (+ i 2)) 0)
          for triple = (logior (ash b0 16) (ash b1 8) b2)
          do (setf (char out oi)       (char alpha (ldb (byte 6 18) triple))
                   (char out (+ oi 1)) (char alpha (ldb (byte 6 12) triple))
                   (char out (+ oi 2)) (if has1 (char alpha (ldb (byte 6 6) triple)) #\=)
                   (char out (+ oi 3)) (if has2 (char alpha (ldb (byte 6 0) triple)) #\=))
             (incf oi 4))
    out))

(defun %fnv1a-rgba-hash (octets)
  "Compute a deterministic 32-bit FNV-1a hash over RGBA OCTETS."
  (let ((h #x811c9dc5))
    (declare (type (unsigned-byte 32) h))
    (dotimes (i (length octets))
      (setf h (logand #xffffffff (* (logxor h (aref octets i)) #x01000193))))
    h))

(defun %write-octets-file (path octets)
  "Write OCTETS to PATH, creating parent directories if needed, and return namestring."
  (let ((pn (pathname path)))
    (ensure-directories-exist pn)
    (with-open-file (out pn :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede :if-does-not-exist :create)
      (write-sequence octets out))
    (namestring pn)))

(defun %default-mcp-screenshot-path (mode-str)
  "Generate a unique temporary PNG path for an MCP desktop screenshot."
  (namestring
   (merge-pathnames
    (format nil "generix-screenshot-~A-~D-~D.png"
            mode-str (get-universal-time)
            (sb-ext:atomic-incf (car *%screenshot-seq*)))
    (uiop:temporary-directory))))

(defun %capture-output-pixels (session backend engine target-out)
  "Capture output RGBA on the desktop main thread, honoring TARGET-OUT when multi-monitor."
  (let* ((out-id (if target-out (tier:output-entry-id target-out) (tier:engine-output-id engine)))
         (ow (max 64 (if target-out (tier:output-entry-width target-out) (tier:engine-output-width engine))))
         (oh (max 64 (if target-out (tier:output-entry-height target-out) (tier:engine-output-height engine))))
         (primary-id (tier:engine-output-id engine)))
    (if (and target-out backend out-id (/= out-id hal:+hal-handle-null+) (/= out-id primary-id))
        (let ((direct (ignore-errors (multiple-value-list (hal:backend-capture-rgba backend out-id)))))
          (if (and (consp direct) (first direct)
                   (integerp (second direct)) (integerp (third direct))
                   (plusp (second direct)) (plusp (third direct))
                   (= (length (first direct)) (* 4 (second direct) (third direct))))
              (values (copy-seq (first direct)) (second direct) (third direct))
              (shot:capture-compositor-rgba session backend engine :width ow :height oh)))
        (shot:capture-compositor-rgba session backend engine :width ow :height oh))))

(defun take-screenshot (args)
  "Capture the live Generix desktop (screen, active/specific window, or region) as PNG.
Grabs the framebuffer quickly on the desktop main thread and runs cropping, PNG
encoding, file I/O, and optional base64 encoding off the compositor thread."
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
    ;; Phase 1: fast framebuffer capture + geometry snapshot on desktop main thread.
    (let ((snap
            (desktop-call
             (lambda ()
               (let* ((s session:*active-session*)
                      (engine (and s (session:session-engine s)))
                      (backend (and s (session:session-backend s))))
                 (unless (and s engine backend)
                   (error "No desktop session"))
                 (let* ((entries (live-windows))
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
                        (need-flush nil))
                   (when (and entry (not (eq (tier:surface-entry-activity entry) active-ws)))
                     (if focus-p
                         (progn
                           (%switch-to-window-workspace engine entry)
                           (invoke-command 'focus-window entry)
                           (setf active-ws (tier:engine-active-activity engine)
                                 need-flush t))
                         (error "Window ~S (id ~D) is on workspace ~(~A~); focus it first or pass focus=true"
                                (live-window-title entry)
                                (mcp-window-id (tier:surface-entry-id entry))
                                (tier:surface-entry-activity entry))))
                   (when (and entry focus-p (not need-flush))
                     (invoke-command 'focus-window entry)
                     (setf need-flush t))
                   ;; Commit any workspace switch, focus change, or pending dirty frame to Tier 0
                   ;; BEFORE reading back output pixels so capture never sees the prior workspace.
                   (when (or need-flush (tier:engine-scene-dirty-p engine))
                     (%flush-compositor-frame s engine))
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
                     (multiple-value-bind (rgba bw bh) (%capture-output-pixels s backend engine out)
                       (let* ((sx (/ (float bw 1.0d0) (float ow 1.0d0)))
                              (sy (/ (float bh 1.0d0) (float oh 1.0d0))))
                         (multiple-value-bind (lx ly lw lh px py pw ph)
                             (ecase mode-kw
                               (:screen
                                (values 0 0 ow oh 0 0 bw bh))
                               (:window
                                (let* ((wlx (max 0 (- (tier:surface-entry-x entry) ox)))
                                       (wly (max 0 (- (tier:surface-entry-y entry) oy)))
                                       (wlw (max 1 (tier:surface-entry-width entry)))
                                       (wlh (max 1 (tier:surface-entry-height entry)))
                                       (cpx (max 0 (min (1- bw) (round (* wlx sx)))))
                                       (cpy (max 0 (min (1- bh) (round (* wly sy)))))
                                       (cpw (max 1 (min (- bw cpx) (round (* wlw sx)))))
                                       (cph (max 1 (min (- bh cpy) (round (* wlh sy))))))
                                  (values wlx wly wlw wlh cpx cpy cpw cph)))
                               (:region
                                (let* ((rlx (max 0 (or req-x 0)))
                                       (rly (max 0 (or req-y 0)))
                                       (cpx (max 0 (min (1- bw) (round (* rlx sx)))))
                                       (cpy (max 0 (min (1- bh) (round (* rly sy)))))
                                       (cpw (max 1 (min (- bw cpx) (round (* req-w sx)))))
                                       (cph (max 1 (min (- bh cpy) (round (* req-h sy))))))
                                  (values rlx rly req-w req-h cpx cpy cpw cph))))
                           (let ((cap-sid (and entry (tier:surface-entry-id entry))))
                             (list rgba bw bh px py pw ph lx ly lw lh
                                   (and cap-sid (mcp-window-id cap-sid))
                                   (and cap-sid (princ-to-string cap-sid))
                                   (and entry (live-window-title entry))
                                   (string-downcase active-ws)
                                   out-id out-scale))))))))))))
      ;; Phase 2: crop, PNG encode, disk write, and base64 encode off the compositor thread.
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
                               "width" fw
                               "height" fh
                               "logical_x" lx
                               "logical_y" ly
                               "logical_width" lw
                               "logical_height" lh
                               "output_id" out-id
                               "scale" out-scale
                               "workspace" ws
                               "bytes" (length png)
                               "pixel_hash" (format nil "~8,'0x" hash-u32)
                               "copied" (boolean-value copied)
                               "image_included" (boolean-value include-image))))
            (when cap-win-id
              (setf (gethash "window_id" meta) cap-win-id
                    (gethash "surface_id" meta) cap-sid
                    (gethash "window_title" meta) (or cap-win-title "")))
            (let* ((text-block (object "type" "text" "text" (encode-json meta)))
                   (content (if include-image
                                (vector text-block
                                        (object "type" "image"
                                                "data" (%base64-encode-octets png)
                                                "mimeType" "image/png"))
                                (vector text-block))))
              (values (object "content" content
                              "isError" :false
                              "structuredContent" meta)
                      :mcp))))))))

(register-bus-tool "sys_status" "Desktop, outputs, applications, agents and merge trains."
                   (schema) #'system-status)
(register-bus-tool "sys_list_windows" "List windows across all workspaces." (schema)
  (lambda (args) (declare (ignore args))
    (desktop-call (lambda () (object "windows" (map 'vector #'window-json (live-windows)))))))
(register-bus-tool "sys_focus_window" "Focus a window by id (or surface_id) or live/base title (exact or substring match)."
                   (schema '("id" "integer") '("title" "string")) #'focus-target)
(register-bus-tool "sys_notify" "Post a desktop toast."
  (schema '("summary" "string" t) '("body" "string"))
  (lambda (args)
    (desktop-call
     (lambda ()
       (object "id" (toast:notification-id
                     (toast:push-notification :app-name "Generix MCP" :summary (gethash "summary" args)
                                              :body (gethash "body" args ""))))))))
(register-bus-tool "sys_list_apps" "List registered desktop apps." (schema)
  (lambda (args) (declare (ignore args)) (desktop-call (lambda () (object "apps" (app-catalog))))))
(register-bus-tool "sys_launch_app" "Launch a registered application by name or title."
                   (schema '("name" "string" t)) #'launch-app)
(register-bus-tool "sys_screenshot"
  "Capture the live Generix desktop (screen, active/target window, or region) as PNG and return metadata plus an inline MCP image/png block by default."
  (schema '("mode" "string") '("window_id" "integer") '("window_title" "string")
          '("output_id" "integer") '("x" "integer") '("y" "integer")
          '("width" "integer") '("height" "integer") '("path" "string")
          '("focus" "boolean") '("copy_to_clipboard" "boolean") '("include_image" "boolean"))
  #'take-screenshot)

(register-bus-tool "bus_register_agent" "Register or update an agent by its stable id."
  (schema '("id" "string" t) '("name" "string") '("harness" "string") '("state" "string")
          '("pid" "integer") '("cwd" "string") '("repo" "string") '("worktree" "string")
          '("branch" "string") '("detail" "string"))
  (lambda (a)
    (record-json
     (bus-register-agent (gethash "id" a) :name (gethash "name" a)
       :harness (choice (gethash "harness" a "mcp") '(:claude :codex :agy :opencode :mcp :unknown))
       :state (choice (gethash "state" a "idle") '(:working :idle :blocked :waiting :exited))
       :pid (gethash "pid" a) :cwd (gethash "cwd" a) :repo (gethash "repo" a)
       :worktree (gethash "worktree" a) :branch (gethash "branch" a) :detail (gethash "detail" a))))
  :namespace "bus")
(register-bus-tool "bus_unregister_agent" "Remove one registered agent." (schema '("id" "string" t))
  (lambda (a) (object "removed" (boolean-value (bus-unregister-agent (gethash "id" a))))) :namespace "bus")
(register-bus-tool "bus_list_agents" "List agents, optionally refreshing local processes."
  (schema '("refresh_proc" "boolean"))
  (lambda (a) (object "agents" (map 'vector #'record-json
                                     (bus-list-agents :refresh-proc-p (eq t (gethash "refresh_proc" a))))))
  :namespace "bus")
(register-bus-tool "bus_post_event" "Append a system, agent, merge or tool-call event."
  (schema '("kind" "string") '("source" "string" t) '("summary" "string" t) '("detail" "string"))
  (lambda (a)
    (record-json (bus-post-event (choice (gethash "kind" a "agent") '(:tool-call :agent :merge :system))
                                 (gethash "source" a) (gethash "summary" a) :detail (gethash "detail" a))))
  :namespace "bus")
(register-bus-tool "bus_list_events" "Read recent events, newest first." (schema '("limit" "integer"))
  (lambda (a) (object "events" (map 'vector #'record-json (bus-list-events :limit (gethash "limit" a 80)))))
  :namespace "bus")

;;; Newline-delimited UTF-8 JSON-RPC. Socket threads own all transport work.
(defstruct bus-server path socket inode thread store (running t) clients
  (lock (sb-thread:make-mutex :name "Agent bus clients")))
(defvar *server* nil)
(defvar *server-lock* (sb-thread:make-mutex :name "Agent bus listener"))
(defconstant +maximum-frame+ (* 4 1024 1024))

(defun agent-bus-socket-path ()
  (or (and *server* (bus-server-path *server*))
      (nonempty (uiop:getenv "GENERIX_MCP_SOCKET"))
      (let ((dir (nonempty (uiop:getenv "XDG_RUNTIME_DIR"))))
        (when dir (format nil "~A/generix/generix-mcp.sock" (string-right-trim "/" dir))))
      "/tmp/generix-mcp.sock"))

(defun agent-bus-running-p ()
  (let ((s *server*))
    (and s (bus-server-running s) (sb-thread:thread-alive-p (bus-server-thread s)))))

(defun send-frame (client text)
  (let* ((data (sb-ext:string-to-octets (format nil "~A~%" text) :external-format :utf-8))
         (size (length data)) (start 0))
    (sb-ext:with-timeout 5
      (loop while (< start size)
            for block = (if (zerop start) data (subseq data start))
            for n = (net:socket-send client block (length block) :nosignal t)
            do (unless (and n (plusp n)) (error "Socket closed")) (incf start n)))))

(defun serve-client (server client)
  (let ((fd (net:socket-file-descriptor client))
        (chunk (make-array 8192 :element-type '(unsigned-byte 8)))
        (line (make-array 512 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (deadline nil)
        (*socket-worker* t)
        (*merge-train-store-path* (bus-server-store server)))
    (loop while (bus-server-running server) do
      (when (and deadline (>= (get-internal-real-time) deadline)) (return))
      (when (sb-sys:wait-until-fd-usable fd :input 0.2)
        (let ((count (nth-value 1 (net:socket-receive client chunk (length chunk)))))
          (unless (and count (plusp count)) (return))
          (dotimes (i count)
            (let ((byte (aref chunk i)))
              (cond
                ((= byte 10)
                 (unless (bus-server-running server) (return-from serve-client))
                 (let ((reply (handler-case
                                  (handle-bus-mcp-json-line (sb-ext:octets-to-string line :external-format :utf-8))
                                (error () (encode-json (rpc-error nil -32700 "Invalid UTF-8"))))))
                   (when reply (send-frame client reply)))
                 (setf (fill-pointer line) 0 deadline nil))
                ((>= (length line) +maximum-frame+)
                 (send-frame client (encode-json (rpc-error nil -32600 "Request exceeds 4 MiB")))
                 (return-from serve-client))
                (t
                 (unless deadline
                   (setf deadline (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
                 (vector-push-extend byte line))))))))))

(defun start-client (server client)
  (sb-thread:with-mutex ((bus-server-lock server))
    (if (>= (length (bus-server-clients server)) 32)
        (net:socket-close client)
        (push (sb-thread:make-thread
               (lambda ()
                 (unwind-protect
                      (handler-case (serve-client server client)
                        (sb-ext:timeout () nil) (error () nil))
                   (ignore-errors (net:socket-close client))
                   (sb-thread:with-mutex ((bus-server-lock server))
                     (setf (bus-server-clients server)
                           (delete sb-thread:*current-thread* (bus-server-clients server))))))
               :name "Generix MCP client")
              (bus-server-clients server)))))

(defun listen-for-clients (server)
  (let* ((socket (bus-server-socket server)) (fd (net:socket-file-descriptor socket)))
    (loop while (bus-server-running server) do
      (handler-case
          (when (and (sb-sys:wait-until-fd-usable fd :input 0.2) (bus-server-running server))
            (let ((client (net:socket-accept socket)))
              (when client
                (handler-case (progn (setf (net:non-blocking-mode client) nil)
                                     (start-client server client))
                  (error () (net:socket-close client))))))
        (net:socket-error () (sleep 0.02))))))

(defun owned-socket-inode (path)
  (let ((st (ignore-errors (sb-posix:lstat path))))
    (when st
      (unless (and (sb-posix:s-issock (sb-posix:stat-mode st))
                   (= (sb-posix:stat-uid st) (sb-posix:geteuid)))
        (error "Refusing to replace ~A" path))
      (sb-posix:stat-ino st))))

(defun clear-stale-socket (path)
  (let ((inode (owned-socket-inode path)))
    (when inode
      (let ((probe (make-instance 'net:local-socket :type :stream)))
        (unwind-protect
             (handler-case
                 (progn (net:socket-connect probe path) (error "Socket already in use at ~A" path))
               (net:connection-refused-error ()
                 (when (eql inode (owned-socket-inode path)) (sb-posix:unlink path))))
          (net:socket-close probe))))))

(defun close-listener (s)
  (setf (bus-server-running s) nil)
  (ignore-errors (net:socket-close (bus-server-socket s)))
  (let ((path (bus-server-path s)))
    (when (and (bus-server-inode s)
               (eql (bus-server-inode s) (ignore-errors (owned-socket-inode path))))
      (ignore-errors (sb-posix:unlink path)))))

(defun start-agent-bus-server (&key socket-path)
  (sb-thread:with-mutex (*server-lock*)
    (let ((path (namestring (or socket-path (agent-bus-socket-path)))))
      (when (agent-bus-running-p)
        (unless (equal path (bus-server-path *server*)) (error "Agent bus already running"))
        (return-from start-agent-bus-server *server*))
      (ensure-directories-exist (uiop:parse-native-namestring path))
      (clear-stale-socket path)
      (let* ((sock (make-instance 'net:local-socket :type :stream))
             (s (make-bus-server :path path :socket sock :store *merge-train-store-path*)))
        (unwind-protect
             (progn
               (net:socket-bind sock path)
               (setf (bus-server-inode s) (owned-socket-inode path))
               (sb-posix:chmod path #o600)
               (net:socket-listen sock 16)
               (setf (net:non-blocking-mode sock) t
                     (bus-server-thread s) (sb-thread:make-thread (lambda () (listen-for-clients s))
                                                                  :name "Generix MCP listener")
                     *server* s))
          (unless (eq s *server*) (close-listener s)))))))

(defun stop-agent-bus-server ()
  (sb-thread:with-mutex (*server-lock*)
    (let ((s *server*))
      (when s
        (setf (bus-server-running s) nil)
        (sb-thread:join-thread (bus-server-thread s) :timeout 1 :default nil)
        (close-listener s)
        (let ((clients (sb-thread:with-mutex ((bus-server-lock s)) (copy-list (bus-server-clients s)))))
          ;; Never asynchronously terminate a thread in a Git transaction.
          (dolist (thread clients)
            (unless (eq thread sb-thread:*current-thread*)
              (sb-thread:join-thread thread :timeout 0.25 :default nil))))
        (setf *server* nil))))
  nil)
