;;;; Lean JSON-RPC 2.0 Model Context Protocol (MCP) tool provider for Generix Super-Workbench.
;;;;
;;;; Protocol version: 2025-06-18
;;;; Exposes 6 coherent, consolidated Workbench tools (federated into the single
;;;; unified `generix` desktop MCP server on $XDG_RUNTIME_DIR/generix/generix-mcp.sock):
;;;;   1. wb_status      -- Workbench mode, chrome layout, fonts, buffers/pins summary
;;;;   2. wb_ui          -- Read/update mode, rail/drawer/notes/zen/side2-focus, fonts, pins
;;;;   3. wb_eval_lisp   -- Sandbox (off-compositor-thread default) or live SBCL evaluation
;;;;   4. wb_buffers     -- Unified live Editor buffers: list | open | read | edit | save
;;;;   5. wb_query_logs  -- Structured lilac-logd log query with offline fallback
;;;;   6. wb_handbook    -- Read-only Generix Handbook info, search, chapter read & reference lookup

(in-package #:generix.workbench)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (export '(workbench-mcp-socket-path
            start-workbench-mcp-server
            stop-workbench-mcp-server
            workbench-mcp-running-p
            register-workbench-mcp-tool
            list-workbench-mcp-tools
            dispatch-workbench-mcp-request
            handle-workbench-mcp-json-line)))

;;; ---------------------------------------------------------------------------
;;; 1. State, Socket Path & Marshalling (Delegates to GENERIX.MCP-CORE)
;;; ---------------------------------------------------------------------------

(defparameter *%wb-mcp-server-name* "generix-workbench"
  "Standalone serverInfo name when Workbench MCP is invoked directly.")
(defparameter *%wb-mcp-server-version* "0.2.0"
  "Standalone serverInfo version for the consolidated Workbench MCP surface.")
(defparameter *workbench-mcp-max-line-bytes* (* 4 1024 1024)
  "Maximum allowed UTF-8 byte length of a single JSON-RPC request line (4 MiB).")
(defparameter *workbench-mcp-line-timeout* 10.0d0
  "Maximum seconds to wait for the remainder of a partial JSON-RPC request line.")

(defvar *workbench-mcp-socket-path* nil
  "Optional Lisp-side override Unix socket path for standalone Workbench MCP testing.")
(defvar *workbench-mcp-server* nil
  "Active standalone MCP-SOCKET-SERVER instance when started directly, or NIL.")
(defvar *mcp-workbench-app* nil
  "Optional explicit WORKBENCH-APP bound to Workbench MCP calls.")
(defvar *workbench-mcp-dispatch-lock* (sb-thread:make-mutex :name "generix-workbench-mcp-dispatch")
  "Recursive lock serializing Workbench MCP dispatch.")
(defvar *workbench-mcp-eval-lock* (sb-thread:make-mutex :name "generix-workbench-mcp-eval")
  "Mutex serializing isolated sandbox evaluation requests.")
(defvar *workbench-mcp-sandbox-evaluator* nil
  "Lazily created lightweight :BARE evaluator for wb_eval_lisp sandbox execution.")
(defvar *%wb-extra-mcp-tools* nil
  "Extension tools registered via REGISTER-WORKBENCH-MCP-TOOL: list of (name descriptor . handler).")
(defvar *%wb-handbook-cache* nil
  "Cached (path mtime . edition) for read-only wb_handbook queries.")

(defun workbench-mcp-socket-path ()
  "Return the Unix domain socket path for Workbench MCP.
When running inside the unified Generix desktop without an explicit override, returns
the unified generix-mcp.sock path."
  (cond
    ((and (stringp *workbench-mcp-socket-path*)
          (plusp (length (string-trim '(#\Space #\Tab) *workbench-mcp-socket-path*))))
     (string-trim '(#\Space #\Tab) *workbench-mcp-socket-path*))
    ((pathnamep *workbench-mcp-socket-path*)
     (namestring *workbench-mcp-socket-path*))
    (*workbench-mcp-server*
     (generix.mcp-core:mcp-socket-server-path *workbench-mcp-server*))
    (t
     (let* ((bus-pkg (find-package :generix.agent-bus))
            (bus-path-fn (and bus-pkg (find-symbol "AGENT-BUS-SOCKET-PATH" bus-pkg))))
       (if (and bus-path-fn (fboundp bus-path-fn))
           (funcall bus-path-fn)
           (let ((env (sb-ext:posix-getenv "GENERIX_MCP_SOCKET")))
             (if (and (stringp env) (plusp (length (string-trim '(#\Space #\Tab) env))))
                 (string-trim '(#\Space #\Tab) env)
                 (let ((xdg (sb-ext:posix-getenv "XDG_RUNTIME_DIR")))
                   (if (and (stringp xdg) (plusp (length (string-trim '(#\Space #\Tab) xdg))))
                       (format nil "~A/generix/generix-mcp.sock"
                               (string-right-trim "/" (string-trim '(#\Space #\Tab) xdg)))
                       "/tmp/generix-mcp.sock")))))))))

(defun workbench-mcp-running-p (&optional (server *workbench-mcp-server*))
  "Return T when either a standalone Workbench MCP socket or the unified Generix MCP server is running."
  (or (and server (generix.mcp-core:mcp-socket-server-running-p server))
      (let* ((bus-pkg (find-package :generix.agent-bus))
             (fn (and bus-pkg (find-symbol "AGENT-BUS-RUNNING-P" bus-pkg))))
        (and fn (fboundp fn) (not (null (funcall fn)))))))

(define-condition %wb-mcp-no-workbench (error)
  ((message :initarg :message :initform "No live Generix Super-Workbench is open."
            :reader %wb-mcp-error-message))
  (:report (lambda (c s) (write-string (%wb-mcp-error-message c) s))))

(defun %wb-invalid-params (fmt &rest args)
  (apply #'generix.mcp-core:signal-mcp-invalid-params fmt args))

(defun %wb-jobj (&rest pairs) (apply #'generix.json:json-object pairs))
(defun %wb-jarr (&rest elements) (apply #'generix.json:json-array elements))
(defun %wb-jbool (val) (generix.json:json-bool val))
(defun %wb-json-truthy-p (val) (generix.json:json-truthy-p val))

(defun %resolve-mcp-workbench (&optional app)
  "A pinned target must still be live. Never retarget a closed Workbench.
Stowing a window keeps its app in the live table."
  (let ((target (or app *mcp-workbench-app*)))
    (flet ((live (candidate)
             (and (typep candidate 'workbench-app)
                  (gethash candidate *live-workbenches*)
                  candidate)))
      (if target
          (live target)
          (let* ((session (current-session))
                 (win (and session (generix.session:session-workbench-win session))))
            (or (and (native-window-live-p win) (live (native-window-app win)))
                (loop for candidate being the hash-keys of *live-workbenches*
                      thereis (live candidate))))))))

(defun %require-mcp-workbench (&optional app)
  (or (%resolve-mcp-workbench app)
      (error '%wb-mcp-no-workbench
             :message "No live Super-Workbench window. Launch it via sys_launch_app(name=\"workbench\").")))

(defun %wb-sandbox-eval-request-p (parsed)
  "True when PARSED is a tools/call for wb_eval_lisp targeting the isolated sandbox worker."
  (when (and (hash-table-p parsed)
             (equal (gethash "method" parsed) "tools/call"))
    (let ((params (gethash "params" parsed)))
      (when (and (hash-table-p params)
                 (equal (gethash "name" params) "wb_eval_lisp"))
        (let* ((args (gethash "arguments" params))
               (target (and (hash-table-p args) (gethash "target" args))))
          (or (null target)
              (and (stringp target)
                   (string= (string-downcase (string-trim '(#\Space #\Tab) target))
                            "sandbox"))))))))

(defun %wb-call-in-context (thunk &key off-desktop-thread-p)
  "Execute THUNK under the dispatch lock. Unless OFF-DESKTOP-THREAD-P is true, marshal
worker-thread calls onto the active desktop main loop."
  (if off-desktop-thread-p
      (funcall thunk)
      (sb-thread:with-recursive-lock (*workbench-mcp-dispatch-lock*)
        (generix.mcp-core:mcp-call-on-desktop thunk))))

;;; ---------------------------------------------------------------------------
;;; 2. Domain Helpers & Safety Guards
;;; ---------------------------------------------------------------------------

(defun %wb-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (if (and found-p (not (null v))) v default))
      default))

(defun %wb-arg-present-p (args key)
  (and (hash-table-p args) (nth-value 1 (gethash key args))))

(defun %wb-require-string (args key)
  (let ((v (%wb-arg args key)))
    (unless (and (stringp v) (plusp (length v)))
      (%wb-invalid-params "'~A' must be a non-empty string" key))
    v))

(defun %wb-active-editor-buffer (app)
  (let ((view (and app (slot-boundp app 'code) (workbench-code app))))
    (and view (slot-boundp view 'buffer) (code-buffer view))))

(defun %wb-remote-note-p (app buffer)
  (let ((page (and (notes-model app) (note-buffer-p app buffer))))
    (and page (not (eq :local (page-kind page))))))

(defun %wb-find-buffer (app &optional name)
  "Resolve an open Editor buffer by NAME (or active Editor buffer when NAME is NIL)."
  (if (or (null name) (and (stringp name) (zerop (length (string-trim '(#\Space #\Tab) name)))))
      (or (%wb-active-editor-buffer app)
          (first (documents app))
          (%wb-invalid-params "No active Editor buffer is open"))
      (progn
        (unless (stringp name)
          (%wb-invalid-params "'name' must be a string"))
        (flet ((one (key &optional (test #'equal))
                 (let ((matches (loop for buffer in (documents app)
                                      when (funcall test name (funcall key buffer)) collect buffer)))
                   (when (rest matches)
                     (%wb-invalid-params "Ambiguous buffer name ~S. Use a unique full path." name))
                   (first matches))))
          (or (one #'ed:buffer-pathname
                   (lambda (needle path)
                     (and path (or (equal needle (sb-ext:native-namestring path))
                                   (equal needle (namestring path))))))
              (one #'ed:buffer-name)
              (one #'ed:buffer-name #'string-equal)
              (one (lambda (b) (when (ed:buffer-pathname b) (file-namestring (ed:buffer-pathname b)))))
              (%wb-invalid-params "Buffer not found: ~A" name))))))

(defun %wb-editable-buffer (app name)
  (let ((buffer (%wb-find-buffer app name)))
    (when (%wb-remote-note-p app buffer)
      (%wb-invalid-params "Remote note. Review changes and sync explicitly in Notes."))
    buffer))

(defun %wb-buffer-summary-json (app buf active-buf)
  (let ((path (ed:buffer-pathname buf)))
    (%wb-jobj "name" (ed:buffer-name buf)
              "path" (and path (sb-ext:native-namestring path))
              "modified" (%wb-jbool (ed:buffer-modified-p buf))
              "lines" (length (ed:buffer-lines buf))
              "cursor_line" (1+ (ed:buffer-cursor-line buf))
              "cursor_col" (ed:buffer-cursor-col buf)
              "remote_note" (%wb-jbool (%wb-remote-note-p app buf))
              "active" (%wb-jbool (eq buf active-buf)))))

(defun %wb-font-sizes-json (app)
  (if app
      (%wb-jobj "ui" (%current-element-font-size app :ui)
                "code" (%current-element-font-size app :code)
                "notes" (%current-element-font-size app :notes)
                "repl" (%current-element-font-size app :repl)
                "lisp_shell" (%current-element-font-size app :lisp-shell))
      (%wb-jobj "ui" generix.canvas:*ui-font-size*
                "code" 13
                "notes" 13
                "repl" generix.shell:*shell-font-size*
                "lisp_shell" *lisp-shell-default-font-size*)))

(defun %wb-parse-mode (app mode-str)
  (unless (and (stringp mode-str) (plusp (length (string-trim '(#\Space #\Tab) mode-str))))
    (%wb-invalid-params "'mode' must be a non-empty string"))
  (let* ((raw (string-downcase (string-left-trim ":" (string-trim '(#\Space #\Tab) mode-str))))
         (norm (substitute #\- #\_ raw))
         (mapped (cond
                   ((string= norm "editor") "code")
                   ((string= norm "shell") "repl")
                   ((member norm '("glish" "term" "terminal") :test #'string=) "lisp-shell")
                   ((string= norm "merge-train") "agent-bus")
                   (t norm)))
         (modes (or (and app (published-modes app)) (list-workbench-modes)))
         (spec (find mapped modes :key (lambda (s) (string-downcase (symbol-name (extension-id s))))
                                  :test #'string=)))
    (unless spec
      (%wb-invalid-params "Unknown Workbench mode ~S (available: ~{~A~^, ~})"
                          mode-str
                          (mapcar (lambda (s) (string-downcase (symbol-name (extension-id s)))) modes)))
    (extension-id spec)))

(defun %wb-pin->json (pin)
  (let ((target (workbench-pin-target pin)))
    (%wb-jobj "id" (workbench-pin-id pin)
              "kind" (string-downcase (symbol-name (workbench-pin-kind pin)))
              "target" (if (listp target) (coerce target 'vector) target)
              "label" (workbench-pin-label pin))))

(defun %wb-resolve-side2-target (&optional app)
  (let ((pkg (find-package :generix.side2-ui)))
    (when pkg
      (let* ((mounted-sym (find-symbol "*MOUNTED-CONTROLS*" pkg))
             (mounted (and mounted-sym (boundp mounted-sym) (symbol-value mounted-sym)))
             (root (and app (ui-app-root app))))
        (or (and root mounted
                 (find-if (lambda (v) (ignore-errors (eq root (ui-root-of v)))) mounted))
            (first mounted)
            (let* ((spkg (find-package :generix.session))
                   (active-sym (and spkg (find-symbol "*ACTIVE-SESSION*" spkg)))
                   (s2-win-fn (and spkg (find-symbol "SESSION-SIDE2-WIN" spkg)))
                   (sess (and active-sym (boundp active-sym) (symbol-value active-sym)))
                   (win (and sess s2-win-fn (fboundp s2-win-fn)
                             (ignore-errors (funcall s2-win-fn sess)))))
              (and win (ignore-errors (native-window-app win)))))))))

(defun %wb-side2-focused-p (target)
  (let* ((pkg (and target (find-package :generix.side2-ui)))
         (fn (and pkg (find-symbol "SIDE2-TERMINAL-FOCUSED-P" pkg))))
    (and fn (fboundp fn) (not (null (funcall fn target))))))

(defun %wb-set-side2-focus (target focused-p)
  (let* ((pkg (and target (find-package :generix.side2-ui)))
         (fn (and pkg (find-symbol "SET-SIDE2-TERMINAL-FOCUS" pkg))))
    (when (and fn (fboundp fn))
      (funcall fn target (not (null focused-p))))))

(defun %wb-existing-file (raw)
  "Resolve literal OS filename RAW to an existing regular file pathname."
  (flet ((existing (file)
           (when (and file (not (wild-pathname-p file)))
             (let ((actual (probe-file file)))
               (when (and actual (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat actual))))
                 actual)))))
    (let ((native (ignore-errors (existing (sb-ext:parse-native-namestring raw))))
          (legacy (and (find #\\ raw)
                       (ignore-errors
                         (let ((file (pathname raw)))
                           (when (equal raw (namestring file)) (existing file)))))))
      (when (and native legacy (not (equal native legacy)))
        (%wb-invalid-params "Ambiguous path matches two files: ~A" raw))
      (or native legacy (%wb-invalid-params "File does not exist or is not a regular file: ~A" raw)))))

(defun %wb-splice-buffer-lines (lines start-line end-line replacement)
  (let ((n (length lines)))
    (unless (and (integerp start-line) (<= 1 start-line (1+ n)))
      (%wb-invalid-params "'start_line' (~S) out of range 1..~D" start-line (1+ n)))
    (unless (and (integerp end-line) (<= (1- start-line) end-line n))
      (%wb-invalid-params "'end_line' (~S) out of range ~D..~D" end-line (1- start-line) n))
    (let ((parts nil))
      (loop for i from 0 below (1- start-line) do (push (aref lines i) parts))
      (push replacement parts)
      (loop for i from end-line below n do (push (aref lines i) parts))
      (setf parts (nreverse parts))
      (with-output-to-string (out)
        (loop for p in parts
              for i from 0
              do (when (plusp i) (write-char #\Newline out))
                 (write-string p out))))))

(defun %wb-logd-entry->json (plist)
  (let ((src (getf plist :source))
        (lvl (getf plist :level))
        (sub (getf plist :subsystem))
        (data (getf plist :data)))
    (%wb-jobj "seq" (getf plist :seq)
              "timestamp" (getf plist :timestamp)
              "source" (and src (string-downcase (symbol-name src)))
              "level" (and lvl (string-downcase (symbol-name lvl)))
              "subsystem" (cond ((symbolp sub) (string-downcase (symbol-name sub)))
                                ((stringp sub) sub)
                                (t nil))
              "message" (or (getf plist :message) "")
              "data" (cond
                       ((null data) nil)
                       ((consp data) data)
                       (t (princ-to-string data))))))

;;; ---------------------------------------------------------------------------
;;; 3. Sandboxed & Live Lisp Evaluation
;;; ---------------------------------------------------------------------------

(defun %wb-ensure-sandbox-evaluator ()
  (or (and *workbench-mcp-sandbox-evaluator*
           (not (generix.workbench-eval::evaluator-closed-p *workbench-mcp-sandbox-evaluator*))
           *workbench-mcp-sandbox-evaluator*)
      (setf *workbench-mcp-sandbox-evaluator* (ev:make-evaluator :sandbox-mode :bare))))

(defun %wb-close-sandbox-evaluator ()
  (sb-thread:with-mutex (*workbench-mcp-eval-lock*)
    (when *workbench-mcp-sandbox-evaluator*
      (ignore-errors (ev:close-evaluator *workbench-mcp-sandbox-evaluator*))
      (setf *workbench-mcp-sandbox-evaluator* nil))))

(defun %wb-eval-sandbox (code timeout-ms &optional package)
  (sb-thread:with-mutex (*workbench-mcp-eval-lock*)
    (let* ((owner (%wb-ensure-sandbox-evaluator))
           (pkg-name (if (and (stringp package)
                              (plusp (length (string-trim '(#\Space #\Tab) package))))
                         (string-upcase (string-left-trim ":" (string-trim '(#\Space #\Tab) package)))
                         "CL-USER"))
           (timeout-sec (/ (float timeout-ms 1.0d0) 1000.0d0))
           (job (ev:submit-evaluation owner code :target :sandbox :package pkg-name
                                      :timeout timeout-sec))
           (deadline (+ (get-internal-real-time)
                        (ceiling (* (+ timeout-sec 3.0d0) internal-time-units-per-second)))))
      (loop
        (let* ((model (ev:job-snapshot job))
               (state (getf model :state)))
          (cond
            ((eq state :ok)
             (return (%wb-jobj "ok" t
                               "target" "sandbox"
                               "value" (getf model :value)
                               "error" nil)))
            ((eq state :stopped)
             (let* ((stop (getf model :stop))
                    (msg (or (getf stop :message) "Evaluation stopped on condition"))
                    (restarts (getf stop :restarts))
                    (abort-row (or (find "ABORT" restarts :key (lambda (r) (getf r :name)) :test #'string-equal)
                                   (car (last restarts)))))
               (when abort-row
                 (ev:resume-job job (getf model :id) (getf model :generation) (getf abort-row :index)))
               (let ((abort-deadline (+ (get-internal-real-time)
                                        (ceiling (* 0.5d0 internal-time-units-per-second)))))
                 (loop while (member (getf (ev:job-snapshot job) :state) '(:running :stopped))
                       when (>= (get-internal-real-time) abort-deadline)
                         do (ev:cancel-job job) (return)
                       do (sleep 0.005)))
               (return (%wb-jobj "ok" :false
                                 "target" "sandbox"
                                 "value" nil
                                 "error" msg))))
            ((not (eq state :running))
             (return (%wb-jobj "ok" :false
                               "target" "sandbox"
                               "value" nil
                               "error" (or (getf model :value)
                                           (format nil "Evaluation ~(~A~)" state)))))
            ((>= (get-internal-real-time) deadline)
             (ev:cancel-job job)
             (return (%wb-jobj "ok" :false
                               "target" "sandbox"
                               "value" nil
                               "error" "Evaluation timed out")))
            (t (sleep 0.005))))))))

(defun %wb-eval-live (code timeout-ms &optional package)
  (let* ((pkg-req (and (stringp package)
                       (let ((s (string-left-trim ":" (string-trim '(#\Space #\Tab) package))))
                         (when (plusp (length s)) (string-upcase s)))))
         (pkg (if pkg-req
                  (find-package pkg-req)
                  (or (find-package :generix.session) (find-package :cl-user))))
         (timeout-sec (/ (float timeout-ms 1.0d0) 1000.0d0))
         (out (make-string-output-stream)))
    (unless pkg
      (return-from %wb-eval-live
        (%wb-jobj "ok" :false
                  "target" "live"
                  "value" nil
                  "values" (%wb-jarr)
                  "output" ""
                  "error" (format nil "Package not found: ~A" pkg-req))))
    (handler-case
        (sb-ext:with-timeout timeout-sec
          (let* ((*package* pkg)
                 (*read-eval* nil)
                 (*standard-output* out)
                 (*error-output* out)
                 (*trace-output* out)
                 (eof (gensym "EOF"))
                 (last-values nil))
            (with-input-from-string (in code)
              (loop for form = (read in nil eof)
                    until (eq form eof)
                    do (setf last-values (multiple-value-list (eval form)))))
            (let* ((*print-circle* t)
                   (*print-length* 128)
                   (*print-level* 16)
                   (printed (mapcar #'prin1-to-string last-values)))
              (%wb-jobj "ok" t
                        "target" "live"
                        "value" (if printed (first printed) "NIL")
                        "values" (coerce printed 'vector)
                        "output" (get-output-stream-string out)
                        "error" nil))))
      (sb-ext:timeout ()
        (%wb-jobj "ok" :false
                  "target" "live"
                  "value" nil
                  "values" (%wb-jarr)
                  "output" (get-output-stream-string out)
                  "error" (format nil "Evaluation timed out after ~D ms" timeout-ms)))
      (error (c)
        (%wb-jobj "ok" :false
                  "target" "live"
                  "value" nil
                  "values" (%wb-jarr)
                  "output" (get-output-stream-string out)
                  "error" (princ-to-string c))))))

;;; ---------------------------------------------------------------------------
;;; 4. Tool Descriptors (6 Lean, Coherent Tools + Extension Hook)
;;; ---------------------------------------------------------------------------

(defun register-workbench-mcp-tool (name description input-schema handler)
  "Register or replace an extension MCP tool for Super-Workbench.
HANDLER takes (APP ARGS-HASH) and returns a JSON-encodable hash-table/value."
  (check-type name string)
  (check-type description string)
  (check-type handler (or function symbol))
  (let ((desc (%wb-jobj "name" name
                        "description" description
                        "inputSchema" (or input-schema (generix.mcp-core:mcp-schema-obj (%wb-jobj))))))
    (setf *%wb-extra-mcp-tools* (remove name *%wb-extra-mcp-tools* :key #'car :test #'string=))
    (setf *%wb-extra-mcp-tools* (append *%wb-extra-mcp-tools* (list (list* name desc handler))))
    name))

(defun list-workbench-mcp-tools ()
  "Return the vector of built-in (6) plus registered extension Workbench MCP tool descriptors."
  (let ((base
          (list
           (%wb-jobj
            "name" "wb_status"
            "description" "Inspect active Generix Super-Workbench state: mode, layout chrome, font sizes, open buffer count, pins count, active buffer, available modes, and socket path."
            "inputSchema" (generix.mcp-core:mcp-schema-obj (%wb-jobj)))
           (%wb-jobj
            "name" "wb_ui"
            "description" "Read or update Super-Workbench chrome in one call: switch mode, adjust rail_mode/drawer_open/notes_sidebar_open/zen_mode/side2_terminal_focus, update font sizes, or list/pin/unpin left-rail pins."
            "inputSchema"
            (generix.mcp-core:mcp-schema-obj
             (%wb-jobj
              "mode" (%wb-jobj "type" "string"
                               "description" "Switch workspace mode (code, repl, notes, docs, lisp-shell, logs, settings, agent-bus/merge-train, side2, switchyard, shaders).")
              "rail_mode" (%wb-jobj "type" "string" "enum" (%wb-jarr "full" "slim" "hidden")
                                    "description" "Left mode rail presentation.")
              "drawer_open" (%wb-jobj "type" "boolean" "description" "Show or collapse the right-hand context drawer.")
              "notes_sidebar_open" (%wb-jobj "type" "boolean" "description" "Show or collapse the Notes page tree sidebar.")
              "zen_mode" (%wb-jobj "type" "boolean" "description" "Enable or exit distraction-free Zen mode.")
              "side2_terminal_focus" (%wb-jobj "type" "boolean" "description" "Expand or restore Side2 terminal focus if Side2 UI is active.")
              "fonts" (%wb-jobj "type" "object"
                                "description" "Optional font pixel sizes: {scale_all?, ui? (9..22), code?, notes?, repl?, lisp_shell? (9..28)}.")
              "pin_action" (%wb-jobj "type" "string" "enum" (%wb-jarr "list" "pin" "unpin")
                                     "description" "Optional left-rail pin action.")
              "pin_kind" (%wb-jobj "type" "string" "enum" (%wb-jarr "file" "note" "program" "command" "reference")
                                   "description" "Pin category (for pin_action=pin|unpin).")
              "pin_target" (%wb-jobj "description" "Pin target string (or argv string array for program).")
              "pin_label" (%wb-jobj "type" "string" "description" "Optional display label when pinning."))))
           (%wb-jobj
            "name" "wb_eval_lisp"
            "description" "Evaluate Common Lisp in an isolated off-compositor sandbox worker (default) or in the live Generix SBCL image with bounded timeout."
            "inputSchema"
            (generix.mcp-core:mcp-schema-obj
             (%wb-jobj
              "code" (%wb-jobj "type" "string" "minLength" 1 "description" "Common Lisp expression(s) to evaluate.")
              "target" (%wb-jobj "type" "string" "enum" (%wb-jarr "sandbox" "live") "default" "sandbox"
                                 "description" "'sandbox' (isolated worker off desktop thread, default) or 'live' (in-process generix.session).")
              "package" (%wb-jobj "type" "string" "minLength" 1
                                  "description" "Optional package name for evaluation (defaults to GENERIX.SESSION for live, CL-USER for sandbox).")
              "timeout_ms" (%wb-jobj "type" "integer" "minimum" 100 "maximum" 60000 "default" 5000
                                     "description" "Evaluation timeout in milliseconds (100..60000)."))
             :required '("code")))
           (%wb-jobj
            "name" "wb_buffers"
            "description" "Manage live Super-Workbench Editor buffers (including unsaved edits): action=list|open|read|edit|save. Remote notes are read-only here."
            "inputSchema"
            (generix.mcp-core:mcp-schema-obj
             (%wb-jobj
              "action" (%wb-jobj "type" "string" "enum" (%wb-jarr "list" "open" "read" "edit" "save") "default" "list"
                                 "description" "Buffer operation to perform.")
              "name" (%wb-jobj "type" "string" "description" "Buffer name or full path (defaults to active Editor buffer).")
              "path" (%wb-jobj "type" "string" "description" "Literal filesystem path to open (for action=open).")
              "line" (%wb-jobj "type" "integer" "minimum" 1 "description" "Optional 1-based line number (for action=open).")
              "start_line" (%wb-jobj "type" "integer" "minimum" 1 "description" "1-based inclusive start line (for read/edit).")
              "end_line" (%wb-jobj "type" "integer" "minimum" 0 "description" "1-based inclusive end line (for read/edit; start_line - 1 inserts before start_line).")
              "text" (%wb-jobj "type" "string" "description" "Full replacement buffer text (for action=edit).")
              "replacement" (%wb-jobj "type" "string" "description" "Replacement text for start_line..end_line (for action=edit).")
              "save" (%wb-jobj "type" "boolean" "default" :false "description" "Save to disk after editing (for action=edit).")
              "force" (%wb-jobj "type" "boolean" "default" :false "description" "Force save if changed on disk (for action=save)."))))
           (%wb-jobj
            "name" "wb_query_logs"
            "description" "Query lilac-logd structured logs with optional source/min_level/subsystem/contains filters; returns a clean offline fallback if lilac-logd is not running."
            "inputSchema"
            (generix.mcp-core:mcp-schema-obj
             (%wb-jobj
              "source" (%wb-jobj "type" "string" "enum" (%wb-jarr "cl-init" "kernel" "app" "service-event" "uevent" "generation")
                                 "description" "Optional log source filter.")
              "min_level" (%wb-jobj "type" "string" "enum" (%wb-jarr "debug" "info" "warn" "error")
                                    "description" "Optional minimum severity filter.")
              "subsystem" (%wb-jobj "type" "string" "description" "Optional subsystem name filter.")
              "contains" (%wb-jobj "type" "string" "description" "Optional substring filter on message text.")
              "limit" (%wb-jobj "type" "integer" "minimum" 1 "maximum" 2000 "default" 200
                                "description" "Maximum log records to return (1..2000)."))))
           (%wb-jobj
            "name" "wb_handbook"
            "description" "Read-only lookup over the local Generix Handbook edition: action=info|search|read|reference across chapters, shortcuts, and the reference catalog."
            "inputSchema"
            (generix.mcp-core:mcp-schema-obj
             (%wb-jobj
              "action" (%wb-jobj "type" "string" "enum" (%wb-jarr "info" "search" "read" "reference") "default" "search"
                                 "description" "info (volumes/chapters summary), search (full-text + catalog), read (chapter text), or reference (exact/fuzzy catalog lookup).")
              "query" (%wb-jobj "type" "string" "description" "Search terms or reference address (e.g. 'cmd:open-handbook' or 'shadow realm').")
              "chapter_id" (%wb-jobj "type" "string" "description" "Chapter id or exact manual name to read (for action=read).")
              "depth" (%wb-jobj "type" "string" "enum" (%wb-jarr "user" "hacker" "designer") "default" "hacker"
                                "description" "Maximum reading depth for action=read.")
              "limit" (%wb-jobj "type" "integer" "minimum" 1 "maximum" 50 "default" 15
                                "description" "Maximum matches or chapters returned (1..50).")))))))
    (coerce (append base (mapcar #'cadr *%wb-extra-mcp-tools*)) 'vector)))

;;; ---------------------------------------------------------------------------
;;; 5. Built-in Tool Implementations (6 Tools)
;;; ---------------------------------------------------------------------------

(defun %tool-wb-status (app args)
  (declare (ignore args))
  (let* ((wb (%require-mcp-workbench app))
         (active (%wb-active-editor-buffer wb))
         (active-path (and active (ed:buffer-pathname active)))
         (modes (mapcar (lambda (s) (string-downcase (symbol-name (extension-id s))))
                        (or (published-modes wb) (list-workbench-modes)))))
    (%wb-jobj "mode" (string-downcase (symbol-name (workbench-mode wb)))
              "rail_mode" (string-downcase (symbol-name (rail-mode wb)))
              "drawer_open" (%wb-jbool (drawer-open-p wb))
              "notes_sidebar_open" (%wb-jbool (notes-sidebar-open-p wb))
              "zen_mode" (%wb-jbool (zen-mode-p wb))
              "fonts" (%wb-font-sizes-json wb)
              "buffer_count" (length (documents wb))
              "pins_count" (length (list-workbench-pins))
              "active_buffer" (when active (%wb-buffer-summary-json wb active active))
              "active_buffer_name" (and active (ed:buffer-name active))
              "active_buffer_path" (and active-path (sb-ext:native-namestring active-path))
              "socket_path" (workbench-mcp-socket-path)
              "server_pid" (sb-posix:getpid)
              "available_modes" (coerce modes 'vector))))

(defun %wb-apply-fonts-object (wb fonts-obj)
  (unless (hash-table-p fonts-obj)
    (%wb-invalid-params "'fonts' must be an object"))
  (let ((fields '(("scale_all" . :all) ("ui" . :ui) ("code" . :code)
                  ("notes" . :notes) ("repl" . :repl)
                  ("lisp_shell" . :lisp-shell) ("terminal" . :terminal))))
    (maphash (lambda (k _v)
               (declare (ignore _v))
               (unless (assoc k fields :test #'string=)
                 (%wb-invalid-params "Unknown font key ~S" k)))
             fonts-obj)
    (dolist (field fields)
      (multiple-value-bind (px supplied) (gethash (car field) fonts-obj)
        (let ((max-px (if (eq :ui (cdr field)) 22 28)))
          (when (and supplied (not (and (integerp px) (<= 9 px max-px))))
            (%wb-invalid-params "fonts.~A must be an integer in 9..~D" (car field) max-px)))))
    (dolist (field fields)
      (let ((px (gethash (car field) fonts-obj)))
        (when px
          (if (eq :all (cdr field))
              (workbench-apply-font-scale wb px)
              (workbench-set-font-size wb (cdr field) px)))))))

(defun %wb-apply-pin-action (args)
  (let* ((action (string-downcase (string-trim '(#\Space #\Tab) (%wb-arg args "pin_action")))))
    (cond
      ((string= action "list")
       (let ((items (mapcar #'%wb-pin->json (list-workbench-pins))))
         (%wb-jobj "action" "list" "count" (length items) "pins" (coerce items 'vector))))
      ((member action '("pin" "unpin") :test #'string=)
       (let* ((kind-raw (%wb-require-string args "pin_kind"))
              (target-raw (gethash "pin_target" args))
              (label (%wb-arg args "pin_label"))
              (kind-str (string-downcase (string-trim '(#\Space #\Tab) kind-raw)))
              (kind-kw (cond
                         ((string= kind-str "file")      :file)
                         ((string= kind-str "note")      :note)
                         ((string= kind-str "program")   :program)
                         ((string= kind-str "command")   :command)
                         ((string= kind-str "reference") :reference)
                         (t (%wb-invalid-params "Unknown pin_kind ~S" kind-raw)))))
         (unless (or (and (stringp target-raw) (plusp (length target-raw)))
                     (and (vectorp target-raw) (not (stringp target-raw))
                          (plusp (length target-raw)) (every #'stringp target-raw)))
           (%wb-invalid-params "'pin_target' must be a non-empty string or string array"))
         (let ((target (if (and (vectorp target-raw) (not (stringp target-raw)))
                           (coerce target-raw 'list)
                           target-raw)))
           (if (string= action "pin")
               (%wb-jobj "action" "pin"
                         "pin" (%wb-pin->json (pin-workbench-item kind-kw target :label label)))
               (%wb-jobj "action" "unpin"
                         "removed" (%wb-jbool (unpin-workbench-item target kind-kw))
                         "kind" kind-str
                         "target" (if (listp target) (coerce target 'vector) target))))))
      (t (%wb-invalid-params "Unknown pin_action ~S" action)))))

(defun %tool-wb-ui (app args)
  (let* ((wb (%require-mcp-workbench app))
         (mode-raw (%wb-arg args "mode"))
         (mode-kw (when mode-raw (%wb-parse-mode wb mode-raw)))
         (rail-raw (%wb-arg args "rail_mode"))
         (rail-kw (when rail-raw
                    (let ((s (string-downcase (string-trim '(#\Space #\Tab) rail-raw))))
                      (cond ((string= s "full") :full)
                            ((string= s "slim") :slim)
                            ((string= s "hidden") :hidden)
                            (t (%wb-invalid-params "Unknown rail_mode ~S" rail-raw))))))
         (fonts-obj (%wb-arg args "fonts"))
         (pin-result nil))
    ;; Validate fonts before any mutations.
    (when fonts-obj (%wb-apply-fonts-object wb fonts-obj))
    (when mode-kw (select-mode wb mode-kw))
    (when (and (%wb-arg-present-p args "zen_mode") (not (null (gethash "zen_mode" args))))
      (let ((want (%wb-json-truthy-p (gethash "zen_mode" args))))
        (unless (eq (not (null want)) (not (null (zen-mode-p wb))))
          (toggle-zen-mode wb))))
    (when rail-kw (setf (rail-mode wb) rail-kw))
    (when (and (%wb-arg-present-p args "drawer_open") (not (null (gethash "drawer_open" args))))
      (setf (drawer-open-p wb) (%wb-json-truthy-p (gethash "drawer_open" args))))
    (when (and (%wb-arg-present-p args "notes_sidebar_open") (not (null (gethash "notes_sidebar_open" args))))
      (setf (notes-sidebar-open-p wb) (%wb-json-truthy-p (gethash "notes_sidebar_open" args))))
    (let ((side2-target (%wb-resolve-side2-target wb)))
      (when (and (%wb-arg-present-p args "side2_terminal_focus")
                 (not (null (gethash "side2_terminal_focus" args)))
                 side2-target)
        (%wb-set-side2-focus side2-target (%wb-json-truthy-p (gethash "side2_terminal_focus" args))))
      (when (%wb-arg args "pin_action")
        (setf pin-result (%wb-apply-pin-action args)))
      (let ((out (%wb-jobj "ok" t
                           "mode" (string-downcase (symbol-name (workbench-mode wb)))
                           "rail_mode" (string-downcase (symbol-name (rail-mode wb)))
                           "drawer_open" (%wb-jbool (drawer-open-p wb))
                           "notes_sidebar_open" (%wb-jbool (notes-sidebar-open-p wb))
                           "zen_mode" (%wb-jbool (zen-mode-p wb))
                           "fonts" (%wb-font-sizes-json wb)
                           "pins_count" (length (list-workbench-pins))
                           "side2_available" (%wb-jbool side2-target)
                           "side2_terminal_focus" (when side2-target (%wb-jbool (%wb-side2-focused-p side2-target))))))
        (when pin-result (setf (gethash "pins" out) pin-result))
        out))))

(defun %tool-wb-eval-lisp (app args)
  (declare (ignore app))
  (let* ((code (%wb-require-string args "code"))
         (target-raw (or (%wb-arg args "target") "sandbox"))
         (pkg-raw (%wb-arg args "package"))
         (timeout-ms (or (%wb-arg args "timeout_ms") 5000)))
    (let ((target (string-downcase (string-trim '(#\Space #\Tab) target-raw))))
      (cond
        ((string= target "sandbox") (%wb-eval-sandbox code timeout-ms pkg-raw))
        ((string= target "live")    (%wb-eval-live code timeout-ms pkg-raw))
        (t (%wb-invalid-params "Unknown eval target ~S (expected \"sandbox\" or \"live\")" target-raw))))))

(defun %tool-wb-buffers (app args)
  (let* ((wb (%require-mcp-workbench app))
         (action (string-downcase (string-trim '(#\Space #\Tab) (or (%wb-arg args "action") "list")))))
    (cond
      ((string= action "list")
       (let* ((active (%wb-active-editor-buffer wb))
              (items (loop for b in (documents wb)
                           collect (%wb-buffer-summary-json wb b active))))
         (%wb-jobj "action" "list" "count" (length items) "buffers" (coerce items 'vector))))
      ((string= action "open")
       (let* ((path (%wb-require-string args "path"))
              (line (%wb-arg args "line"))
              (buf (nth-value 1 (open-file-at-line wb (%wb-existing-file path) line))))
         (%wb-jobj "ok" t "action" "open"
                   "name" (ed:buffer-name buf)
                   "path" (sb-ext:native-namestring (ed:buffer-pathname buf))
                   "line" (1+ (ed:buffer-cursor-line buf))
                   "lines" (length (ed:buffer-lines buf))
                   "mode" (string-downcase (symbol-name (workbench-mode wb))))))
      ((string= action "read")
       (let* ((buf (%wb-find-buffer wb (%wb-arg args "name")))
              (lines (ed:buffer-lines buf))
              (total (length lines))
              (start-raw (%wb-arg args "start_line"))
              (end-raw (%wb-arg args "end_line"))
              (s (if start-raw (min start-raw (max 1 total)) 1))
              (e (if end-raw (min end-raw total) total)))
         (when (and start-raw end-raw (< end-raw start-raw))
           (%wb-invalid-params "'end_line' (~D) must be >= 'start_line' (~D)" end-raw start-raw))
         (let ((text (if (and (null start-raw) (null end-raw))
                         (ed:buffer-text buf)
                         (with-output-to-string (out)
                           (loop for idx from (1- s) below e
                                 for i from 0
                                 do (when (plusp i) (write-char #\Newline out))
                                    (write-string (aref lines idx) out)))))
               (bpath (ed:buffer-pathname buf)))
           (%wb-jobj "action" "read"
                     "name" (ed:buffer-name buf)
                     "path" (and bpath (sb-ext:native-namestring bpath))
                     "modified" (%wb-jbool (ed:buffer-modified-p buf))
                     "remote_note" (%wb-jbool (%wb-remote-note-p wb buf))
                     "total_lines" total
                     "start_line" s
                     "end_line" e
                     "text" text))))
      ((string= action "edit")
       (let* ((buf (%wb-editable-buffer wb (%wb-arg args "name")))
              (has-text (%wb-arg-present-p args "text"))
              (has-range (or (%wb-arg-present-p args "start_line")
                             (%wb-arg-present-p args "end_line")
                             (%wb-arg-present-p args "replacement")))
              (save-p (%wb-json-truthy-p (%wb-arg args "save" :false))))
         (when (and has-text has-range)
           (%wb-invalid-params "Provide either 'text' or ('start_line', 'end_line', 'replacement'), not both"))
         (unless (or has-text has-range)
           (%wb-invalid-params "wb_buffers(action=\"edit\") requires 'text' or ('start_line', 'end_line', 'replacement')"))
         (let ((new-text
                 (if has-text
                     (let ((txt (gethash "text" args)))
                       (unless (stringp txt) (%wb-invalid-params "'text' must be a string"))
                       txt)
                     (let ((s (gethash "start_line" args))
                           (e (gethash "end_line" args))
                           (rep (gethash "replacement" args)))
                       (unless (and (integerp s) (integerp e) (stringp rep))
                         (%wb-invalid-params "Range edit requires integer 'start_line', integer 'end_line', and string 'replacement'"))
                       (%wb-splice-buffer-lines (ed:buffer-lines buf) s e rep)))))
           (ed:buffer-replace-text buf new-text)
           (let ((code-view (workbench-code wb))
                 (note-view (widget wb :note-view)))
             (cond
               ((and code-view (slot-boundp code-view 'buffer) (eq buf (code-buffer code-view)))
                (edited code-view))
               ((and note-view (slot-boundp note-view 'buffer) (eq buf (code-buffer note-view)))
                (edited note-view))
               (t (refresh-buffer-list wb) (refresh-file-indicator wb))))
           (let ((saved-path (when save-p (save-document wb buf))))
             (%wb-jobj "ok" t "action" "edit"
                       "name" (ed:buffer-name buf)
                       "path" (and (ed:buffer-pathname buf) (sb-ext:native-namestring (ed:buffer-pathname buf)))
                       "modified" (%wb-jbool (ed:buffer-modified-p buf))
                       "lines" (length (ed:buffer-lines buf))
                       "saved" (%wb-jbool (not (null saved-path)))
                       "saved_path" (and saved-path (sb-ext:native-namestring saved-path)))))))
      ((string= action "save")
       (let* ((buf (%wb-editable-buffer wb (%wb-arg args "name")))
              (force-p (%wb-json-truthy-p (%wb-arg args "force" :false)))
              (saved (save-document wb buf :force force-p)))
         (%wb-jobj "ok" t "action" "save"
                   "name" (ed:buffer-name buf)
                   "path" (and saved (sb-ext:native-namestring saved))
                   "modified" (%wb-jbool (ed:buffer-modified-p buf)))))
      (t (%wb-invalid-params "Unknown buffer action ~S" action)))))

(defun %tool-wb-query-logs (app args)
  (declare (ignore app))
  (let* ((src-raw (%wb-arg args "source"))
         (lvl-raw (%wb-arg args "min_level"))
         (sub-raw (%wb-arg args "subsystem"))
         (contains (%wb-arg args "contains"))
         (limit (or (%wb-arg args "limit") 200))
         (src-kw (when src-raw
                   (let* ((norm (substitute #\- #\_ (string-downcase (string-trim '(#\Space #\Tab) src-raw))))
                          (kw (find norm (remove nil *logd-sources*)
                                    :key (lambda (s) (string-downcase (symbol-name s))) :test #'string=)))
                     (unless kw (%wb-invalid-params "Unknown log source ~S" src-raw))
                     kw)))
         (lvl-kw (when lvl-raw
                   (let* ((norm (string-downcase (string-trim '(#\Space #\Tab) lvl-raw)))
                          (kw (find norm (remove nil *logd-levels*)
                                    :key (lambda (s) (string-downcase (symbol-name s))) :test #'string=)))
                     (unless kw (%wb-invalid-params "Unknown log min_level ~S" lvl-raw))
                     kw)))
         (sub (%parse-subsystem-filter sub-raw))
         (sock (effective-logd-socket-path)))
    (handler-case
        (let* ((rows (logd-query :limit limit :source src-kw :min-level lvl-kw
                                 :subsystem (when (keywordp sub) sub)
                                 :contains (when (and contains (plusp (length contains))) contains)))
               (filtered (if (stringp sub)
                             (remove-if-not
                              (lambda (row)
                                (let ((s (getf row :subsystem)))
                                  (and s (string-equal sub (if (symbolp s) (symbol-name s) (princ-to-string s))))))
                              rows)
                             rows)))
          (%wb-jobj "online" t "socket_path" sock "count" (length filtered)
                    "entries" (coerce (mapcar #'%wb-logd-entry->json filtered) 'vector) "error" nil))
      (error (c)
        (%wb-jobj "online" :false "socket_path" sock "count" 0 "entries" (%wb-jarr)
                  "error" (princ-to-string c))))))

(defun %wb-load-handbook-edition ()
  (let ((pkg (find-package :generix.handbook)))
    (unless pkg (error "generix/handbook system is not loaded"))
    (let* ((path-fn (find-symbol "HANDBOOK-PATH" pkg))
           (read-fn (find-symbol "READ-EDITION" pkg))
           (path (and path-fn (fboundp path-fn) (funcall path-fn))))
      (unless (and path read-fn (fboundp read-fn))
        (error "No local Handbook edition found"))
      (let* ((native (sb-ext:native-namestring path))
             (mtime (ignore-errors (file-write-date path))))
        (if (and *%wb-handbook-cache*
                 (equal native (first *%wb-handbook-cache*))
                 (eql mtime (second *%wb-handbook-cache*)))
            (cddr *%wb-handbook-cache*)
            (let ((ed (funcall read-fn path)))
              (setf *%wb-handbook-cache* (list* native mtime ed))
              ed))))))

(defun %tool-wb-handbook (app args)
  (declare (ignore app))
  (let* ((action (string-downcase (string-trim '(#\Space #\Tab) (or (%wb-arg args "action") "search"))))
         (query (%wb-arg args "query"))
         (chapter-id (%wb-arg args "chapter_id"))
         (depth-str (string-downcase (string-trim '(#\Space #\Tab) (or (%wb-arg args "depth") "hacker"))))
         (max-depth (cond ((string= depth-str "user") 0)
                          ((string= depth-str "hacker") 1)
                          ((string= depth-str "designer") 2)
                          (t (%wb-invalid-params "Unknown depth ~S" depth-str))))
         (limit (or (%wb-arg args "limit") 15))
         (book (%wb-load-handbook-edition))
         (pkg (find-package :generix.handbook))
         (jf #'generix.json:json-field))
    (unless (typep limit '(integer 1 50))
      (%wb-invalid-params "Handbook limit must be an integer in 1..50"))
    (flet ((fboundp-in-package (name package)
             (let ((symbol (find-symbol name package))) (and symbol (fboundp symbol))))
           (hb (name &rest fn-args)
             (apply (symbol-function (find-symbol name pkg)) fn-args))
           (ref-json (r)
             (%wb-jobj "kind" (funcall jf r "kind")
                       "target" (funcall jf r "target")
                       "owner" (funcall jf r "owner")
                       "label" (funcall jf r "label")
                       "doc" (funcall jf r "doc")
                       "source" (funcall jf r "source")
                       "source_line" (funcall jf r "source-line")
                       "chapters" (funcall jf r "chapters")
                       "guide" (funcall jf r "guide")
                       "chords" (or (funcall jf r "chords") #()))))
      (cond
        ((string= action "info")
         (let ((vols (hb "EDITION-VOLUMES" book))
               (pages (hb "EDITION-PAGES" book))
               (cat (hb "EDITION-CATALOG" book)))
           (%wb-jobj "action" "info"
                     "path" (sb-ext:native-namestring (hb "EDITION-PATH" book))
                     "revision" (hb "EDITION-REVISION" book)
                     "volume_count" (length vols)
                     "chapter_count" (length pages)
                     "catalog_count" (length cat)
                     "volumes" (map 'vector (lambda (v)
                                              (%wb-jobj "id" (funcall jf v "id")
                                                        "label" (funcall jf v "label")))
                                    vols)
                     "chapters" (coerce
                                 (loop for p across pages repeat limit
                                       collect (%wb-jobj "id" (funcall jf p "id")
                                                         "volume" (funcall jf p "volume")
                                                         "title" (funcall jf p "title")
                                                         "precis" (funcall jf p "precis")))
                                 'vector))))
        ((string= action "read")
         (unless (and (stringp chapter-id) (plusp (length chapter-id)))
           (%wb-invalid-params "wb_handbook(action=\"read\") requires 'chapter_id'"))
         (let ((page (if (fboundp-in-package "MANUAL-PAGE" pkg)
                         (hb "MANUAL-PAGE" book chapter-id)
                         (hb "FIND-PAGE" book chapter-id))))
           (unless page (%wb-invalid-params "Unknown Handbook chapter ~S" chapter-id))
           (let* ((keys (hb "GLOBAL-CHORDS"))
                  (text (with-output-to-string (out)
                          (loop for line across (hb "CHAPTER-LINES" page)
                                when (<= (hb "LINE-DEPTH" line) max-depth)
                                  do (write-line (hb "LINE-TEXT" line keys) out)))))
             (%wb-jobj "action" "read"
                       "id" (funcall jf page "id")
                       "volume" (funcall jf page "volume")
                       "title" (funcall jf page "title")
                       "precis" (funcall jf page "precis")
                       "status" (funcall jf page "status")
                       "depth" depth-str
                       "content" text))))
        ((string= action "reference")
         (unless (and (stringp query) (plusp (length query)))
           (%wb-invalid-params "wb_handbook(action=\"reference\") requires 'query'"))
         (let ((matches (hb "CATALOG-MATCHES" book query)))
           (%wb-jobj "action" "reference"
                     "query" query
                     "count" (length matches)
                     "matches" (coerce (loop for r in matches repeat limit collect (ref-json r)) 'vector))))
        ((string= action "search")
         (unless (and (stringp query) (plusp (length query)))
           (%wb-invalid-params "wb_handbook(action=\"search\") requires 'query'"))
         (let* ((keys (hb "GLOBAL-CHORDS"))
                (chap-hits
                  (loop for p across (if (fboundp-in-package "RANKED-PAGES" pkg)
                                         (hb "RANKED-PAGES" book query)
                                         (hb "EDITION-PAGES" book))
                        for hit = (hb "CHAPTER-MATCH" p query keys)
                        when hit
                          collect (%wb-jobj "id" (funcall jf p "id")
                                            "volume" (funcall jf p "volume")
                                            "title" (funcall jf p "title")
                                            "precis" (funcall jf p "precis")
                                            "snippet" (if (eq hit :title)
                                                          (funcall jf p "precis")
                                                          (hb "LINE-TEXT" hit keys)))))
                (ref-hits (hb "CATALOG-MATCHES" book query)))
           (%wb-jobj "action" "search"
                     "query" query
                     "chapter_count" (length chap-hits)
                     "chapters" (coerce (subseq chap-hits 0 (min limit (length chap-hits))) 'vector)
                     "reference_count" (length ref-hits)
                     "references" (coerce (loop for r in ref-hits repeat limit collect (ref-json r)) 'vector))))
        (t (%wb-invalid-params "Unknown handbook action ~S" action))))))

(defparameter *%wb-mcp-tool-dispatch*
  '(("wb_status"     . %tool-wb-status)
    ("wb_ui"         . %tool-wb-ui)
    ("wb_eval_lisp"  . %tool-wb-eval-lisp)
    ("wb_buffers"    . %tool-wb-buffers)
    ("wb_query_logs" . %tool-wb-query-logs)
    ("wb_handbook"   . %tool-wb-handbook)))

;;; ---------------------------------------------------------------------------
;;; 6. JSON-RPC 2.0 Request Dispatcher & Standalone Socket Lifecycle
;;; ---------------------------------------------------------------------------

(defun %wb-find-tool-descriptor (name)
  (let ((tools (list-workbench-mcp-tools)))
    (loop for desc across tools
          when (equal name (gethash "name" desc)) return desc)))

(defun %dispatch-wb-mcp-request-inner (request-hash &optional app)
  (unless (hash-table-p request-hash)
    (return-from %dispatch-wb-mcp-request-inner
      (generix.mcp-core:mcp-rpc-error nil -32600 "Invalid Request: expected JSON object")))
  (multiple-value-bind (id has-id-p) (gethash "id" request-hash)
    (let ((method (gethash "method" request-hash))
          (params (gethash "params" request-hash)))
      (unless (stringp method)
        (return-from %dispatch-wb-mcp-request-inner
          (when has-id-p
            (generix.mcp-core:mcp-rpc-error id -32600 "Invalid Request: missing string 'method'"))))
      (when (and (not has-id-p)
                 (member method '("notifications/initialized" "initialized" "notifications/cancelled")
                         :test #'string=))
        (return-from %dispatch-wb-mcp-request-inner nil))
      (handler-case
          (let ((result
                  (cond
                    ((string= method "initialize")
                     (%wb-jobj "protocolVersion" generix.mcp-core:*mcp-protocol-version*
                               "capabilities" (%wb-jobj "tools" (%wb-jobj "listChanged" :false))
                               "serverInfo" (%wb-jobj "name" *%wb-mcp-server-name*
                                                      "version" *%wb-mcp-server-version*)))
                    ((member method '("notifications/initialized" "initialized" "ping") :test #'string=)
                     (%wb-jobj))
                    ((string= method "tools/list")
                     (%wb-jobj "tools" (list-workbench-mcp-tools)))
                    ((string= method "tools/call")
                     (unless (hash-table-p params)
                       (%wb-invalid-params "tools/call requires object 'params'"))
                     (let* ((name (gethash "name" params))
                            (args (or (gethash "arguments" params) (%wb-jobj))))
                       (unless (stringp name)
                         (%wb-invalid-params "tools/call requires string 'name'"))
                       (unless (hash-table-p args)
                         (%wb-invalid-params "tools/call 'arguments' must be an object"))
                       (let* ((entry (assoc name *%wb-mcp-tool-dispatch* :test #'string=))
                              (handler (if entry
                                           (cdr entry)
                                           (cddr (assoc name *%wb-extra-mcp-tools* :test #'string=))))
                              (desc (%wb-find-tool-descriptor name)))
                         (unless handler
                           (%wb-invalid-params "Unknown tool: ~A" name))
                         (when desc
                           (generix.mcp-core:mcp-validate-args args (gethash "inputSchema" desc)))
                         (handler-case
                             (generix.mcp-core:mcp-tool-result (funcall handler app args))
                           (generix.mcp-core:mcp-invalid-params (e) (error e))
                           (%wb-mcp-no-workbench (e)
                             (generix.mcp-core:mcp-tool-error (%wb-mcp-error-message e) "no_workbench"))
                           (error (e)
                             (generix.mcp-core:mcp-tool-error (princ-to-string e)))))))
                    (t
                     (return-from %dispatch-wb-mcp-request-inner
                       (when has-id-p
                         (generix.mcp-core:mcp-rpc-error id -32601 (format nil "Method not found: ~A" method))))))))
            (when has-id-p
              (generix.mcp-core:mcp-rpc-result id result)))
        (generix.mcp-core:mcp-invalid-params (e)
          (when has-id-p
            (generix.mcp-core:mcp-rpc-error id -32602 (generix.mcp-core:mcp-invalid-params-message e))))
        (error (e)
          (when has-id-p
            (generix.mcp-core:mcp-rpc-error id -32603 (princ-to-string e))))))))

(defun dispatch-workbench-mcp-request (request &key app)
  "Synchronously dispatch a parsed JSON-RPC REQUEST hash-table against Workbench MCP tools.
Runs sandbox wb_eval_lisp off the compositor main thread."
  (%wb-call-in-context
   (lambda () (%dispatch-wb-mcp-request-inner request app))
   :off-desktop-thread-p (%wb-sandbox-eval-request-p request)))

(defun handle-workbench-mcp-json-line (line &key app)
  "Parse and dispatch one JSON-RPC LINE synchronously, returning encoded JSON or NIL."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
    (when (zerop (length trimmed))
      (return-from handle-workbench-mcp-json-line nil))
    (when (> (length (sb-ext:string-to-octets trimmed :external-format :utf-8))
             (max 1024 *workbench-mcp-max-line-bytes*))
      (return-from handle-workbench-mcp-json-line
        (generix.json:encode-json
         (generix.mcp-core:mcp-rpc-error nil -32600 "Invalid Request: line exceeds maximum byte limit"))))
    (let ((parsed (handler-case (generix.json:parse-json trimmed)
                    (error (e)
                      (return-from handle-workbench-mcp-json-line
                        (generix.json:encode-json
                         (generix.mcp-core:mcp-rpc-error nil -32700 (format nil "Parse error: ~A" e))))))))
      (let ((resp (dispatch-workbench-mcp-request parsed :app app)))
        (when resp
          (generix.json:encode-json resp))))))

(defun start-workbench-mcp-server (&key socket-path app)
  "Start the desktop MCP server. When SOCKET-PATH is omitted and the unified Generix
desktop MCP server is loaded, starts the unified generix-mcp.sock listener instead of
opening a second duplicate socket."
  (when app (setf *mcp-workbench-app* app))
  (let* ((bus-pkg (find-package :generix.agent-bus))
         (start-bus (and (null socket-path) (null *workbench-mcp-socket-path*)
                         bus-pkg (find-symbol "START-AGENT-BUS-SERVER" bus-pkg))))
    (if (and start-bus (fboundp start-bus))
        (funcall start-bus)
        (progn
          (when *workbench-mcp-server*
            (stop-workbench-mcp-server *workbench-mcp-server*))
          (let ((path (or socket-path (workbench-mcp-socket-path))))
            (setf *workbench-mcp-server*
                  (generix.mcp-core:start-mcp-socket-server
                   path
                   (lambda (line) (handle-workbench-mcp-json-line line :app app))
                   :name "Generix Workbench MCP"
                   :max-clients 32
                   :max-line-bytes *workbench-mcp-max-line-bytes*
                   :line-timeout *workbench-mcp-line-timeout*)))))))

(defun stop-workbench-mcp-server (&optional (server *workbench-mcp-server*))
  "Stop SERVER cleanly (or stop the unified desktop MCP server if no standalone server is active)."
  (cond
    (server
     (generix.mcp-core:stop-mcp-socket-server server)
     (when (eq *workbench-mcp-server* server)
       (setf *workbench-mcp-server* nil)))
    (t
     (let* ((bus-pkg (find-package :generix.agent-bus))
            (stop-bus (and bus-pkg (find-symbol "STOP-AGENT-BUS-SERVER" bus-pkg))))
       (when (and stop-bus (fboundp stop-bus))
         (funcall stop-bus)))))
  (setf *mcp-workbench-app* nil)
  (%wb-close-sandbox-evaluator)
  t)

(defun workbench-package-version ()
  "Return the active Workbench feature package version."
  "0.1.0")

(defun workbench-package-self-check ()
  "Check that a worker can enumerate Workbench tools without a desktop."
  (assert (find "wb_handbook" (list-workbench-mcp-tools)
                :key (lambda (row) (gethash "name" row)) :test #'equal))
  (list :ok t :app :workbench :version (workbench-package-version)))

(export '(workbench-package-version workbench-package-self-check))
