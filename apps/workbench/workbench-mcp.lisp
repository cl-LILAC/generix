;;;; Pure-SBCL JSON-RPC 2.0 Model Context Protocol (MCP) Server for Generix Super-Workbench.
;;;;
;;;; Protocol version: 2025-06-18
;;;; Server: generix-workbench 0.1.0
;;;; Transport: newline-delimited JSON-RPC over a local Unix domain socket
;;;; ($GENERIX_WORKBENCH_MCP_SOCKET -> $XDG_RUNTIME_DIR/generix/workbench-mcp.sock ->
;;;; /tmp/generix-workbench-mcp.sock) plus synchronous in-process entrypoints
;;;; HANDLE-WORKBENCH-MCP-JSON-LINE and DISPATCH-WORKBENCH-MCP-REQUEST for
;;;; deterministic unit testing.

(in-package #:generix.workbench)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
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
;;; 1. Clean JSON Serializer (Matches GENERIX.JSON:PARSE-JSON Conventions)
;;; ---------------------------------------------------------------------------

(defun %wb-jobj (&rest pairs)
  "Construct a JSON object as an EQUAL hash-table from alternating key/value PAIRS."
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash (if (stringp k) k (string-downcase (symbol-name k))) ht) v))
    ht))

(defun %wb-jarr (&rest elements)
  "Construct a JSON array as a simple-vector."
  (coerce elements 'vector))

(defun %wb-jbool (val)
  "Convert a Lisp generalized boolean to JSON true (T) or false (:FALSE)."
  (if val t :false))

(defun %wb-json-truthy-p (val)
  "True unless VAL is NIL (JSON null) or :FALSE (JSON false)."
  (and val (not (eq val :false))))

(defun %wb-write-json-string (string stream)
  (write-char #\" stream)
  (loop for ch across string
        for code = (char-code ch)
        do (cond
             ((char= ch #\") (write-string "\\\"" stream))
             ((char= ch #\\) (write-string "\\\\" stream))
             ((char= ch #\Backspace) (write-string "\\b" stream))
             ((char= ch #\Page) (write-string "\\f" stream))
             ((char= ch #\Newline) (write-string "\\n" stream))
             ((char= ch #\Return) (write-string "\\r" stream))
             ((char= ch #\Tab) (write-string "\\t" stream))
             ((< code 32) (format stream "\\u~4,'0X" code))
             (t (write-char ch stream))))
  (write-char #\" stream))

(defun %wb-write-json-float (num stream)
  (let ((d (float num 1.0d0)))
    (cond
      ((or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
       (write-string "null" stream))
      ((zerop d)
       (write-string "0.0" stream))
      (t
       (let* ((*read-default-float-format* 'double-float)
              (*print-base* 10)
              (*print-radix* nil)
              (raw (prin1-to-string d))
              (clean (map 'string
                          (lambda (c)
                            (if (find c "dDfFsSlLE") #\e c))
                          raw)))
         (write-string clean stream))))))

(defun %wb-json-plist-p (list)
  (let ((len (ignore-errors (list-length list))))
    (and len (plusp len) (evenp len)
         (loop for k in list by #'cddr always (keywordp k)))))

(defun %wb-json-alist-p (list)
  (let ((len (ignore-errors (list-length list))))
    (and len (plusp len)
         (every (lambda (entry)
                  (and (consp entry)
                       (or (stringp (car entry))
                           (and (symbolp (car entry)) (not (null (car entry)))))))
                list))))

(defun %wb-json-key-string (key)
  (cond
    ((stringp key) key)
    ((symbolp key) (string-downcase (symbol-name key)))
    (t (princ-to-string key))))

(defun %wb-write-json-object-pairs (pairs stream)
  (write-char #\{ stream)
  (loop for (k . v) in pairs
        for i from 0
        do (when (plusp i) (write-char #\, stream))
           (%wb-write-json-string (%wb-json-key-string k) stream)
           (write-char #\: stream)
           (%wb-write-json v stream))
  (write-char #\} stream))

(defun %wb-write-json (obj stream)
  (cond
    ((null obj) (write-string "null" stream))
    ((eq obj t) (write-string "true" stream))
    ((eq obj :false) (write-string "false" stream))
    ((eq obj :null) (write-string "null" stream))
    ((stringp obj) (%wb-write-json-string obj stream))
    ((integerp obj)
     (let ((*print-base* 10) (*print-radix* nil))
       (format stream "~D" obj)))
    ((floatp obj) (%wb-write-json-float obj stream))
    ((rationalp obj) (%wb-write-json-float obj stream))
    ((hash-table-p obj)
     (let ((pairs nil))
       (maphash (lambda (k v) (push (cons (%wb-json-key-string k) v) pairs)) obj)
       (setf pairs (sort pairs #'string< :key #'car))
       (%wb-write-json-object-pairs pairs stream)))
    ((vectorp obj)
     (write-char #\[ stream)
     (loop for i from 0 below (length obj)
           do (when (plusp i) (write-char #\, stream))
              (%wb-write-json (aref obj i) stream))
     (write-char #\] stream))
    ((consp obj)
     (cond
       ((%wb-json-plist-p obj)
        (%wb-write-json-object-pairs
         (loop for (k v) on obj by #'cddr collect (cons (%wb-json-key-string k) v))
         stream))
       ((%wb-json-alist-p obj)
        (%wb-write-json-object-pairs obj stream))
       (t
        (write-char #\[ stream)
        (loop for elem in obj
              for i from 0
              do (when (plusp i) (write-char #\, stream))
                 (%wb-write-json elem stream))
        (write-char #\] stream))))
    ((symbolp obj)
     (%wb-write-json-string (string-downcase (symbol-name obj)) stream))
    (t
     (%wb-write-json-string (princ-to-string obj) stream))))

(defun %wb-json-encode (obj)
  "Serialize OBJ to a RFC 8259 JSON string."
  (with-output-to-string (out)
    (%wb-write-json obj out)))

;;; ---------------------------------------------------------------------------
;;; 2. MCP Server State, Socket Path & Session Marshaling
;;; ---------------------------------------------------------------------------

(defparameter *%wb-mcp-protocol-version* "2025-06-18")
(defparameter *%wb-mcp-server-name* "generix-workbench")
(defparameter *%wb-mcp-server-version* "0.1.0")
(defparameter *workbench-mcp-max-line-bytes* (* 4 1024 1024)
  "Maximum allowed UTF-8 byte length of a single JSON-RPC request line (4 MiB).")
(defparameter *workbench-mcp-line-timeout* 5.0d0
  "Maximum seconds to wait for the remainder of a partial JSON-RPC request line.")

(defvar *workbench-mcp-socket-path* nil
  "Optional Lisp-side override Unix socket path for Generix Workbench MCP server.")
(defvar *workbench-mcp-server* nil
  "The active WORKBENCH-MCP-SERVER instance, if running.")
(defvar *mcp-workbench-app* nil
  "Optional explicit WORKBENCH-APP bound to the MCP server.")
(defvar *workbench-mcp-dispatch-lock* (sb-thread:make-mutex :name "generix-workbench-mcp-dispatch")
  "Mutex serializing synchronous/in-process MCP dispatch when no server instance is active.")
(defvar *workbench-mcp-eval-lock* (sb-thread:make-mutex :name "generix-workbench-mcp-eval")
  "Mutex serializing isolated sandbox evaluation requests.")
(defvar *workbench-mcp-sandbox-evaluator* nil
  "Lazily created lightweight :BARE evaluator for wb_eval_lisp sandbox execution.")
(defvar *%wb-extra-mcp-tools* nil
  "Extension tools registered via REGISTER-WORKBENCH-MCP-TOOL: list of (name descriptor . handler).")

(defun workbench-mcp-socket-path ()
  "Return the Unix domain socket path for the Generix Super-Workbench MCP server.
Precedence: *WORKBENCH-MCP-SOCKET-PATH* -> $GENERIX_WORKBENCH_MCP_SOCKET ->
$XDG_RUNTIME_DIR/generix/workbench-mcp.sock -> /tmp/generix-workbench-mcp.sock."
  (cond
    ((and (stringp *workbench-mcp-socket-path*)
          (plusp (length (string-trim '(#\Space #\Tab) *workbench-mcp-socket-path*))))
     (string-trim '(#\Space #\Tab) *workbench-mcp-socket-path*))
    ((pathnamep *workbench-mcp-socket-path*)
     (namestring *workbench-mcp-socket-path*))
    (t
     (let ((env (sb-ext:posix-getenv "GENERIX_WORKBENCH_MCP_SOCKET")))
       (if (and (stringp env) (plusp (length (string-trim '(#\Space #\Tab) env))))
           (string-trim '(#\Space #\Tab) env)
           (let ((xdg (sb-ext:posix-getenv "XDG_RUNTIME_DIR")))
             (if (and (stringp xdg) (plusp (length (string-trim '(#\Space #\Tab) xdg))))
                 (format nil "~A/generix/workbench-mcp.sock"
                         (string-right-trim "/" (string-trim '(#\Space #\Tab) xdg)))
                 "/tmp/generix-workbench-mcp.sock")))))))

(defclass workbench-mcp-server ()
  ((app            :initarg :app         :initform nil :accessor %wb-mcp-server-app)
   (socket-path    :initarg :socket-path :initform nil :accessor %wb-mcp-server-socket-path)
   (running-p      :initform nil         :accessor %wb-mcp-server-running-p)
   (socket         :initform nil         :accessor %wb-mcp-server-socket)
   (thread         :initform nil         :accessor %wb-mcp-server-thread)
   (lock           :initform (sb-thread:make-mutex :name "generix-workbench-mcp") :reader %wb-mcp-server-lock)
   (client-threads :initform nil         :accessor %wb-mcp-server-client-threads)
   (initialized-p  :initform nil         :accessor %wb-mcp-server-initialized-p)))

(defun workbench-mcp-running-p (&optional (server *workbench-mcp-server*))
  "Return T when the Workbench MCP server is running, NIL otherwise."
  (and server (not (null (%wb-mcp-server-running-p server)))))

(define-condition %wb-mcp-invalid-params (error)
  ((message :initarg :message :reader %wb-mcp-error-message))
  (:report (lambda (c s) (write-string (%wb-mcp-error-message c) s))))

(define-condition %wb-mcp-no-workbench (error)
  ((message :initarg :message :initform "No live Generix Super-Workbench is open."
            :reader %wb-mcp-error-message))
  (:report (lambda (c s) (write-string (%wb-mcp-error-message c) s))))

(defun %wb-invalid-params (fmt &rest args)
  (error '%wb-mcp-invalid-params :message (apply #'format nil fmt args)))

(defun %wb-active-socket-path (&optional (server *workbench-mcp-server*))
  (or (and server (%wb-mcp-server-socket-path server))
      (workbench-mcp-socket-path)))

(defun %resolve-mcp-workbench (&optional app)
  "A pinned target must still be live. Never retarget a closed Workbench.
Stowing a window keeps its app in the live table."
  (let ((target (or app *mcp-workbench-app*
                    (and *workbench-mcp-server* (%wb-mcp-server-app *workbench-mcp-server*)))))
    (flet ((live (candidate)
             (and (typep candidate 'workbench-app)
                  (gethash candidate *live-workbenches*) candidate)))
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
             :message "No live target. Open Workbench or restart the Workbench MCP server from the intended window.")))

(defun %wb-live-session-for-marshal ()
  (let* ((pkg (find-package :generix.session))
         (active-sym (and pkg (find-symbol "*ACTIVE-SESSION*" pkg)))
         (running-fn (and pkg (find-symbol "SESSION-RUNNING-P" pkg)))
         (enqueue-fn (and pkg (find-symbol "%SESSION-ENQUEUE-EVAL" pkg)))
         (sess (and active-sym (boundp active-sym) (symbol-value active-sym))))
    (when (and sess running-fn (fboundp running-fn)
               enqueue-fn (fboundp enqueue-fn)
               (ignore-errors (funcall running-fn sess)))
      (values sess enqueue-fn))))

(defun %wb-call-in-context (server thunk &key from-worker-thread)
  "Execute THUNK serialized with SERVER's lock (or global dispatch lock). When called
from a background socket worker thread while a live session is running, marshal
through the compositor main-loop eval mailbox."
  (let ((lock (if server (%wb-mcp-server-lock server) *workbench-mcp-dispatch-lock*)))
    (sb-thread:with-recursive-lock (lock)
      (multiple-value-bind (sess enqueue-fn)
          (and from-worker-thread (%wb-live-session-for-marshal))
        (if sess
            (multiple-value-bind (vals err)
                (funcall enqueue-fn sess `(funcall ,thunk))
              (when err (error "~A" err))
              (first vals))
            (funcall thunk))))))

;;; ---------------------------------------------------------------------------
;;; 3. Argument Parsing, Security Guards & Domain Helpers
;;; ---------------------------------------------------------------------------

(defun %wb-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (if (and found-p (not (null v))) v default))
      default))

(defun %wb-arg-present-p (args key)
  (and (hash-table-p args)
       (multiple-value-bind (v found-p) (gethash key args)
         (declare (ignore v))
         found-p)))

(defun %wb-schema-obj (properties &key required)
  (let ((ht (%wb-jobj "type" "object"
                      "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %wb-require-string (args key)
  (let ((v (%wb-arg args key)))
    (unless (and (stringp v) (plusp (length v)))
      (%wb-invalid-params "'~A' must be a non-empty string" key))
    v))

(defun %wb-active-editor-buffer (app)
  (let ((view (and app (slot-boundp app 'code) (workbench-code app))))
    (and view (slot-boundp view 'buffer) (code-buffer view))))

(defun %wb-find-buffer (app &optional name)
  "Resolve an open Editor buffer by NAME (or return active Editor buffer when NAME is NIL)."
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
                   (lambda (name path)
                     (and path (or (equal name (sb-ext:native-namestring path))
                                   (equal name (namestring path))))))
              (one #'ed:buffer-name)
              (one #'ed:buffer-name #'string-equal)
              (one (lambda (b) (when (ed:buffer-pathname b) (file-namestring (ed:buffer-pathname b)))))
              (%wb-invalid-params "Buffer not found: ~A" name))))))

(defun %wb-remote-note-p (app buffer)
  (let ((page (and (notes-model app) (note-buffer-p app buffer))))
    (and page (not (eq :local (page-kind page))))))

(defun %wb-editable-buffer (app name)
  ;; EDITED on a remote note can journal and sync even with save=false.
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
                "lisp_shell" (%current-element-font-size app :lisp-shell)
                "terminal" (%current-element-font-size app :terminal))
      (%wb-jobj "ui" generix.canvas:*ui-font-size*
                "code" 13
                "notes" 13
                "repl" generix.shell:*shell-font-size*
                "lisp_shell" *lisp-shell-default-font-size*
                "terminal" *terminal-default-font-size*)))

(defun %wb-parse-mode (app mode-str)
  (unless (and (stringp mode-str) (plusp (length (string-trim '(#\Space #\Tab) mode-str))))
    (%wb-invalid-params "'mode' must be a non-empty string"))
  (let* ((raw (string-downcase (string-left-trim ":" (string-trim '(#\Space #\Tab) mode-str))))
         (norm (substitute #\- #\_ raw))
         (mapped (cond
                   ((string= norm "editor") "code")
                   ((string= norm "shell") "repl")
                   ((member norm '("glish" "term" "terminal") :test #'string=) "lisp-shell")
                   (t norm)))
         (modes (or (and app (published-modes app)) (list-workbench-modes)))
         (spec (find mapped modes :key (lambda (s) (string-downcase (symbol-name (extension-id s))))
                                  :test #'string=)))
    (unless spec
      (%wb-invalid-params "Unknown Workbench mode ~S (available: ~{~A~^, ~})"
                          mode-str
                          (mapcar (lambda (s) (string-downcase (symbol-name (extension-id s)))) modes)))
    (extension-id spec)))

(defun %wb-parse-terminal-kind (val)
  (if (null val)
      :lisp-shell
      (progn
        (unless (stringp val)
          (%wb-invalid-params "'kind' must be a string (\"lisp-shell\" or \"terminal\")"))
        (let ((s (substitute #\- #\_ (string-downcase (string-trim '(#\Space #\Tab) val)))))
          (cond
            ((or (string= s "lisp-shell") (string= s "glish")) :lisp-shell)
            ((or (string= s "terminal") (string= s "term") (string= s "shell")) :terminal)
            (t (%wb-invalid-params "Unknown terminal kind ~S (expected \"lisp-shell\" or \"terminal\")" val)))))))

(defun %wb-note-extension-p (name)
  "Whether NAME ends in the optional case-insensitive Markdown suffix."
  (and (> (length name) 3) (string-equal ".md" name :start2 (- (length name) 3))))

(defun %wb-validate-note-relative-id (id)
  "Validate ID as a safe relative Markdown page identifier inside *NOTES-DIR*.
Rejects empty strings, NULs, backslashes, absolute paths, '..'/'.' traversal,
empty path segments, and hidden segments starting with '.' or '_'.
Preserve literal whitespace in names, removing only the optional Markdown suffix."
  (unless (and (stringp id) (plusp (length id)))
    (%wb-invalid-params "Note 'id' must be a non-empty string"))
  (when (or (find #\Nul id)
            (find #\\ id)
            (char= (char id 0) #\/)
            (char= (char id (1- (length id))) #\/))
    (%wb-invalid-params "Invalid note id ~S: absolute paths, backslashes, or trailing slashes are forbidden" id))
  (let* ((stem (if (%wb-note-extension-p id) (subseq id 0 (- (length id) 3)) id))
         (segments (uiop:split-string stem :separator "/")))
    ;; Reject a blank stem without redirecting a spaced name to a sibling.
    (when (or (zerop (length (string-trim '(#\Space #\Tab) stem))) (null segments))
      (%wb-invalid-params "Invalid note id ~S" id))
    (dolist (seg segments)
      (when (or (zerop (length seg))
                (string= seg ".")
                (string= seg "..")
                (hidden-note-name-p seg))
        (%wb-invalid-params "Invalid note id ~S: path traversal or hidden segment ~S is forbidden" id seg)))
    stem))

(defun %wb-local-note-id (stem)
  "Keep the .md suffix for repeated extensions and visible trailing whitespace."
  (if (or (%wb-note-extension-p stem)
          (member (char stem (1- (length stem))) '(#\Space #\Tab)))
      (concatenate 'string stem ".md")
      stem))

(defun %wb-note-target (root stem)
  "Resolve the validated relative STEM literally, including wildcard characters."
  (merge-pathnames (sb-ext:parse-native-namestring (concatenate 'string stem ".md")) root))

(defun %wb-path-has-symlink-ancestor-p (root-truename target-path)
  "Return T if any existing path component between ROOT-TRUENAME and TARGET-PATH is a symlink."
  (let* ((rel (or (uiop:subpathp target-path root-truename)
                  (return-from %wb-path-has-symlink-ancestor-p t)))
         (parts (uiop:split-string (sb-ext:native-namestring rel) :separator "/"))
         (cur (uiop:ensure-directory-pathname root-truename)))
    (loop for (part . rest) on parts
          do (let* ((name (if rest (concatenate 'string part "/") part))
                    (next (merge-pathnames (sb-ext:parse-native-namestring name) cur))
                    (raw-str (string-right-trim "/" (sb-ext:native-namestring next)))
                    (st (ignore-errors (sb-posix:lstat raw-str))))
               (when st
                 (let ((mode (sb-posix:stat-mode st)))
                   (when (sb-posix:s-islnk mode)
                     (return-from %wb-path-has-symlink-ancestor-p t))
                   (let ((real (ignore-errors (truename next))))
                     (when (and real (not (uiop:subpathp real root-truename)))
                       (return-from %wb-path-has-symlink-ancestor-p t)))))
               (setf cur next)))
    nil))

(defun %wb-pin->json (pin)
  (let ((target (workbench-pin-target pin)))
    (%wb-jobj "id" (workbench-pin-id pin)
              "kind" (string-downcase (symbol-name (workbench-pin-kind pin)))
              "target" (if (listp target) (coerce target 'vector) target)
              "label" (workbench-pin-label pin))))

(defun %wb-resolve-side2-target (&optional app)
  "Safely locate an active Side2 Mission Control app or embedded Workbench view, if GENERIX.SIDE2-UI is loaded."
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
                       ((%wb-json-plist-p data) data)
                       (t (princ-to-string data))))))

;;; ---------------------------------------------------------------------------
;;; 4. Sandboxed & Live Lisp Evaluation Helpers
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

(defun %wb-eval-sandbox (code timeout-ms)
  (sb-thread:with-mutex (*workbench-mcp-eval-lock*)
    (let* ((owner (%wb-ensure-sandbox-evaluator))
           (timeout-sec (/ (float timeout-ms 1.0d0) 1000.0d0))
           (job (ev:submit-evaluation owner code :target :sandbox :package "CL-USER"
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
               ;; Cleanly unwind the stopped job via its ABORT restart so the worker stays reusable.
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

(defun %wb-eval-live (code timeout-ms)
  (let* ((pkg (or (find-package :generix.session) (find-package :cl-user)))
         (timeout-sec (/ (float timeout-ms 1.0d0) 1000.0d0))
         (out (make-string-output-stream)))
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
;;; 5. MCP Tool Definitions (All 18 Built-in Tools) & Registration
;;; ---------------------------------------------------------------------------

(defun register-workbench-mcp-tool (name description input-schema handler)
  "Register or replace an extension MCP tool for Super-Workbench.
HANDLER takes (APP ARGS-HASH) and returns a JSON-encodable hash-table/value."
  (check-type name string)
  (check-type description string)
  (check-type handler (or function symbol))
  (let ((desc (%wb-jobj "name" name
                        "description" description
                        "inputSchema" (or input-schema (%wb-schema-obj (%wb-jobj))))))
    (setf *%wb-extra-mcp-tools* (remove name *%wb-extra-mcp-tools* :key #'car :test #'string=))
    (setf *%wb-extra-mcp-tools* (append *%wb-extra-mcp-tools* (list (list* name desc handler))))
    name))

(defun list-workbench-mcp-tools ()
  "Return the vector of all built-in (18) plus registered extension MCP tool descriptors."
  (let ((base
          (list
           (%wb-jobj "name" "wb_status"
                     "description" "Inspect active Generix Super-Workbench status: mode, rail_mode, drawer_open, notes_sidebar_open, zen_mode, font sizes, open buffer count, pins count, active buffer, and MCP socket path."
                     "inputSchema" (%wb-schema-obj (%wb-jobj)))
           (%wb-jobj "name" "wb_select_mode"
                     "description" "Select a published Workbench mode. Both terminal and term select lisp-shell (glish), which may start a process."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "mode" (%wb-jobj "type" "string"
                                                               "description" "Target mode name (e.g. code, repl, notes, docs, lisp-shell, terminal, logs, settings)."))
                                    :required '("mode")))
           (%wb-jobj "name" "wb_list_buffers"
                     "description" "List open Super-Workbench Editor buffers with name, path, modified flag, line count, 1-based cursor_line, 0-based cursor_col, and active flag."
                     "inputSchema" (%wb-schema-obj (%wb-jobj)))
           (%wb-jobj "name" "wb_open_file"
                     "description" "Open a regular file by its literal filesystem path in Editor or its retained Notes view, optionally jumping to a 1-based line number. Check the returned mode and path."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "path" (%wb-jobj "type" "string" "description" "Filesystem path to open.")
                                              "line" (%wb-jobj "type" "integer" "minimum" 1
                                                               "description" "Optional 1-based line number to jump to."))
                                    :required '("path")))
           (%wb-jobj "name" "wb_read_buffer"
                     "description" "Read text and 1-based inclusive line range from the active or named Editor buffer."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "name" (%wb-jobj "type" "string" "description" "Optional buffer name or file path; defaults to active Editor buffer.")
                                              "start_line" (%wb-jobj "type" "integer" "minimum" 1 "description" "Optional 1-based start line (inclusive).")
                                              "end_line" (%wb-jobj "type" "integer" "minimum" 1 "description" "Optional 1-based end line (inclusive)."))))
           (%wb-jobj "name" "wb_edit_buffer"
                     "description" "Replace full buffer text ('text') or a 1-based inclusive line range ('start_line', 'end_line', 'replacement') in the active or named Editor buffer, optionally saving. Remote notes are read-only here. Use a full path for duplicate names."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "name" (%wb-jobj "type" "string" "description" "Optional buffer name or file path; defaults to active Editor buffer.")
                                              "text" (%wb-jobj "type" "string" "description" "Full replacement text for the buffer.")
                                              "start_line" (%wb-jobj "type" "integer" "minimum" 1 "description" "1-based start line for line-range replacement.")
                                              "end_line" (%wb-jobj "type" "integer" "minimum" 0 "description" "1-based inclusive end line for line-range replacement (or start_line - 1 to insert before start_line).")
                                              "replacement" (%wb-jobj "type" "string" "description" "Replacement text for lines start_line..end_line.")
                                              "save" (%wb-jobj "type" "boolean" "default" :false "description" "When true, save the buffer after editing."))))
           (%wb-jobj "name" "wb_save_buffer"
                     "description" "Save the active or named Editor buffer to disk (supports force=true for externally modified local notes). Remote notes require an explicit sync in Notes."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "name" (%wb-jobj "type" "string" "description" "Optional buffer name or file path; defaults to active Editor buffer.")
                                              "force" (%wb-jobj "type" "boolean" "default" :false "description" "Force save even if a local note changed on disk."))))
           (%wb-jobj "name" "wb_eval_lisp"
                     "description" "Evaluate Common Lisp code cleanly in an isolated sandbox worker (default) or safely in the live image with bounded timeout."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "code" (%wb-jobj "type" "string" "description" "Common Lisp source expression(s) to evaluate.")
                                              "target" (%wb-jobj "type" "string"
                                                                 "enum" (%wb-jarr "sandbox" "live")
                                                                 "default" "sandbox"
                                                                 "description" "Evaluation target: 'sandbox' (isolated worker, default) or 'live' (in-process generix.session/cl-user).")
                                              "timeout_ms" (%wb-jobj "type" "integer" "minimum" 100 "maximum" 60000 "default" 5000
                                                                     "description" "Evaluation timeout in milliseconds (100..60000)."))
                                    :required '("code")))
           (%wb-jobj "name" "wb_list_notes"
                     "description" "List local SilverBullet Markdown pages under *notes-dir* and any cached remote Switchyard notes, optionally filtered by query."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "query" (%wb-jobj "type" "string" "description" "Optional case-insensitive substring filter over note id and title."))))
           (%wb-jobj "name" "wb_read_note"
                     "description" "Read a local Markdown page by exact relative path, then by unique case-insensitive id or title. Use the returned local path to verify the destination before writing."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "id" (%wb-jobj "type" "string" "description" "Relative note id (e.g. 'Projects/plan') or page title."))
                                    :required '("id")))
           (%wb-jobj "name" "wb_write_note"
                     "description" "Create or fully replace a local Markdown page under *notes-dir* by literal relative id only. No title lookup or revision check against earlier reads."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "id" (%wb-jobj "type" "string" "description" "Literal relative id (e.g. 'Projects/plan' or 'Projects/plan.md'), never a title.")
                                              "content" (%wb-jobj "type" "string" "description" "Full UTF-8 Markdown content to write."))
                                    :required '("id" "content")))
           (%wb-jobj "name" "wb_list_pins"
                     "description" "List all persisted left-rail pins (kind, target, label)."
                     "inputSchema" (%wb-schema-obj (%wb-jobj)))
           (%wb-jobj "name" "wb_pin_item"
                     "description" "Pin or unpin a file, note, program, command, or reference in the persisted Workbench left rail."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "action" (%wb-jobj "type" "string"
                                                                 "enum" (%wb-jarr "pin" "unpin")
                                                                 "description" "Whether to 'pin' or 'unpin' the item.")
                                              "kind" (%wb-jobj "type" "string"
                                                               "enum" (%wb-jarr "file" "note" "program" "command" "reference")
                                                               "description" "Pin category.")
                                              "target" (%wb-jobj "description" "Target string (path, note id, command, symbol) or argv string array for 'program'.")
                                              "label" (%wb-jobj "type" "string" "description" "Optional short display label for the rail pin."))
                                    :required '("action" "kind" "target")))
           (%wb-jobj "name" "wb_send_to_shell"
                     "description" "Send text or a command to the active Super-Workbench Lisp Shell (glish) or Terminal ($SHELL) PTY."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "text" (%wb-jobj "type" "string" "description" "Text or command to send.")
                                              "kind" (%wb-jobj "type" "string"
                                                               "enum" (%wb-jarr "lisp-shell" "terminal")
                                                               "default" "lisp-shell"
                                                               "description" "Target shell pane: 'lisp-shell' (default) or 'terminal'.")
                                              "newline" (%wb-jobj "type" "boolean" "default" t
                                                                  "description" "When true (default), append carriage return to execute the command."))
                                    :required '("text")))
           (%wb-jobj "name" "wb_read_terminal"
                     "description" "Read visible screen text and metadata (cols, rows, cwd, pid, title, font_size) from the active Lisp Shell or Terminal tab."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "kind" (%wb-jobj "type" "string"
                                                               "enum" (%wb-jarr "lisp-shell" "terminal")
                                                               "default" "lisp-shell"
                                                               "description" "Terminal pane to read: 'lisp-shell' (default) or 'terminal'."))))
           (%wb-jobj "name" "wb_query_logs"
                     "description" "Query lilac-logd structured logs with optional filters; returns a clean offline fallback if lilac-logd is not running."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "source" (%wb-jobj "type" "string"
                                                                 "enum" (%wb-jarr "cl-init" "kernel" "app" "service-event" "uevent" "generation")
                                                                 "description" "Optional log source filter.")
                                              "min_level" (%wb-jobj "type" "string"
                                                                    "enum" (%wb-jarr "debug" "info" "warn" "error")
                                                                    "description" "Optional minimum severity filter.")
                                              "subsystem" (%wb-jobj "type" "string" "description" "Optional subsystem name filter.")
                                              "contains" (%wb-jobj "type" "string" "description" "Optional substring filter on message text.")
                                              "limit" (%wb-jobj "type" "integer" "minimum" 1 "maximum" 2000 "default" 200
                                                                "description" "Maximum log records to return (1..2000)."))))
           (%wb-jobj "name" "wb_set_fonts"
                     "description" "Read or live-update Super-Workbench font pixel sizes across all elements (scale_all) or individually (ui, code, notes, repl, lisp_shell, terminal)."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "scale_all" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 28 "description" "Set all 6 Workbench font elements uniformly to this pixel size.")
                                              "ui" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 22 "description" "UI chrome font size (9..22 px).")
                                              "code" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 28 "description" "Code Editor font size (9..28 px).")
                                              "notes" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 28 "description" "Notes Editor font size (9..28 px).")
                                              "repl" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 28 "description" "REPL transcript font size (9..28 px).")
                                              "lisp_shell" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 28 "description" "Lisp Shell (glish) font size (9..28 px).")
                                              "terminal" (%wb-jobj "type" "integer" "minimum" 9 "maximum" 28 "description" "Alias for lisp_shell (9..28 px). Applied last."))))
           (%wb-jobj "name" "wb_layout"
                     "description" "Read or update Super-Workbench layout chrome: rail_mode, drawer_open, notes_sidebar_open, zen_mode, and optional side2_terminal_focus."
                     "inputSchema" (%wb-schema-obj
                                    (%wb-jobj "rail_mode" (%wb-jobj "type" "string"
                                                                    "enum" (%wb-jarr "full" "slim" "hidden")
                                                                    "description" "Left mode rail presentation.")
                                              "drawer_open" (%wb-jobj "type" "boolean" "description" "Show or collapse the right-hand context drawer.")
                                              "notes_sidebar_open" (%wb-jobj "type" "boolean" "description" "Show or collapse the Notes page tree sidebar.")
                                              "zen_mode" (%wb-jobj "type" "boolean" "description" "Enable or exit distraction-free Zen mode.")
                                              "side2_terminal_focus" (%wb-jobj "type" "boolean" "description" "Expand or restore Side2 Mission Control terminal focus if Side2 UI is active.")))))))
    (coerce (append base (mapcar #'cadr *%wb-extra-mcp-tools*)) 'vector)))

;;; ---------------------------------------------------------------------------
;;; 6. Built-in Tool Implementations (18 Tools)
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
              "socket_path" (%wb-active-socket-path)
              "available_modes" (coerce modes 'vector))))

(defun %tool-wb-select-mode (app args)
  (let* ((wb (%require-mcp-workbench app))
         (mode-str (%wb-require-string args "mode"))
         (prev (workbench-mode wb))
         (target (%wb-parse-mode wb mode-str)))
    (select-mode wb target)
    (%wb-jobj "ok" t
              "mode" (string-downcase (symbol-name (workbench-mode wb)))
              "previous_mode" (string-downcase (symbol-name prev)))))

(defun %tool-wb-list-buffers (app args)
  (declare (ignore args))
  (let* ((wb (%require-mcp-workbench app))
         (active (%wb-active-editor-buffer wb))
         (items (loop for b in (documents wb)
                      collect (%wb-buffer-summary-json wb b active))))
    (%wb-jobj "count" (length items)
              "buffers" (coerce items 'vector))))

(defun %wb-existing-file (raw)
  ;; JSON paths are literal OS filenames. Older buffer replies returned
  ;; Lisp namestrings, which can contain escapes for [, * and friends.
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

(defun %tool-wb-open-file (app args)
  (let* ((wb (%require-mcp-workbench app))
         (path (%wb-require-string args "path"))
         (line (when (%wb-arg-present-p args "line")
                 (gethash "line" args))))
    (when (and line (not (and (integerp line) (plusp line))))
      (%wb-invalid-params "'line' must be a positive integer"))
    (let ((buf (nth-value 1 (open-file-at-line wb (%wb-existing-file path) line))))
      (%wb-jobj "ok" t
                "name" (ed:buffer-name buf)
                "path" (sb-ext:native-namestring (ed:buffer-pathname buf))
                "line" (1+ (ed:buffer-cursor-line buf))
                "lines" (length (ed:buffer-lines buf))
                "mode" (string-downcase (symbol-name (workbench-mode wb)))))))

(defun %tool-wb-read-buffer (app args)
  (let* ((wb (%require-mcp-workbench app))
         (name (%wb-arg args "name"))
         (buf (%wb-find-buffer wb name))
         (lines (ed:buffer-lines buf))
         (total (length lines))
         (has-start (%wb-arg-present-p args "start_line"))
         (has-end (%wb-arg-present-p args "end_line"))
         (start-raw (when has-start (gethash "start_line" args)))
         (end-raw (when has-end (gethash "end_line" args))))
    (when (and start-raw (not (and (integerp start-raw) (>= start-raw 1))))
      (%wb-invalid-params "'start_line' must be a positive integer"))
    (when (and end-raw (not (and (integerp end-raw) (>= end-raw 1))))
      (%wb-invalid-params "'end_line' must be a positive integer"))
    (let* ((s (if start-raw (min start-raw (max 1 total)) 1))
           (e (if end-raw (min end-raw total) total)))
      (when (and start-raw end-raw (< end-raw start-raw))
        (%wb-invalid-params "'end_line' (~D) must be >= 'start_line' (~D)" end-raw start-raw))
      (let* ((text (if (and (null start-raw) (null end-raw))
                       (ed:buffer-text buf)
                       (with-output-to-string (out)
                         (loop for idx from (1- s) below e
                               for i from 0
                               do (when (plusp i) (write-char #\Newline out))
                                  (write-string (aref lines idx) out)))))
             (bpath (ed:buffer-pathname buf)))
        (%wb-jobj "name" (ed:buffer-name buf)
                  "path" (and bpath (sb-ext:native-namestring bpath))
                  "modified" (%wb-jbool (ed:buffer-modified-p buf))
                  "remote_note" (%wb-jbool (%wb-remote-note-p wb buf))
                  "total_lines" total
                  "start_line" s
                  "end_line" e
                  "text" text)))))

(defun %wb-splice-buffer-lines (lines start-line end-line replacement)
  "Return new full buffer string replacing 1-based inclusive START-LINE..END-LINE
in vector LINES with REPLACEMENT."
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

(defun %tool-wb-edit-buffer (app args)
  (let* ((wb (%require-mcp-workbench app))
         (name (%wb-arg args "name"))
         (buf (%wb-editable-buffer wb name))
         (has-text (%wb-arg-present-p args "text"))
         (has-range (or (%wb-arg-present-p args "start_line")
                        (%wb-arg-present-p args "end_line")
                        (%wb-arg-present-p args "replacement")))
         (save-p (%wb-json-truthy-p (%wb-arg args "save" :false))))
    (when (and has-text has-range)
      (%wb-invalid-params "Provide either 'text' or ('start_line', 'end_line', 'replacement'), not both"))
    (unless (or has-text has-range)
      (%wb-invalid-params "wb_edit_buffer requires 'text' or ('start_line', 'end_line', 'replacement')"))
    (let ((new-text
            (if has-text
                (let ((txt (gethash "text" args)))
                  (unless (stringp txt)
                    (%wb-invalid-params "'text' must be a string"))
                  txt)
                (let ((s (gethash "start_line" args))
                      (e (gethash "end_line" args))
                      (rep (gethash "replacement" args)))
                  (unless (and (integerp s) (integerp e) (stringp rep))
                    (%wb-invalid-params "Range edit requires integer 'start_line', integer 'end_line', and string 'replacement'"))
                  (%wb-splice-buffer-lines (ed:buffer-lines buf) s e rep)))))
      (ed:buffer-replace-text buf new-text)
      ;; Notify UI widgets that the buffer changed.
      (let ((code-view (workbench-code wb))
            (note-view (widget wb :note-view)))
        (cond
          ((and code-view (slot-boundp code-view 'buffer) (eq buf (code-buffer code-view)))
           (edited code-view))
          ((and note-view (slot-boundp note-view 'buffer) (eq buf (code-buffer note-view)))
           (edited note-view))
          (t
           (refresh-buffer-list wb)
           (refresh-file-indicator wb))))
      (let ((saved-path nil))
        (when save-p
          (setf saved-path (save-document wb buf)))
        (%wb-jobj "ok" t
                  "name" (ed:buffer-name buf)
                  "path" (and (ed:buffer-pathname buf) (sb-ext:native-namestring (ed:buffer-pathname buf)))
                  "modified" (%wb-jbool (ed:buffer-modified-p buf))
                  "lines" (length (ed:buffer-lines buf))
                  "saved" (%wb-jbool (not (null saved-path)))
                  "saved_path" (and saved-path (sb-ext:native-namestring saved-path)))))))

(defun %tool-wb-save-buffer (app args)
  (let* ((wb (%require-mcp-workbench app))
         (name (%wb-arg args "name"))
         (force-p (%wb-json-truthy-p (%wb-arg args "force" :false)))
         (buf (%wb-editable-buffer wb name))
         (saved (save-document wb buf :force force-p)))
    (%wb-jobj "ok" t
              "name" (ed:buffer-name buf)
              "path" (and saved (sb-ext:native-namestring saved))
              "modified" (%wb-jbool (ed:buffer-modified-p buf)))))

(defun %tool-wb-eval-lisp (app args)
  (declare (ignore app))
  (let* ((code (%wb-require-string args "code"))
         (target-raw (or (%wb-arg args "target") "sandbox"))
         (timeout-ms (or (%wb-arg args "timeout_ms") 5000)))
    (unless (stringp target-raw)
      (%wb-invalid-params "'target' must be a string (\"sandbox\" or \"live\")"))
    (unless (and (integerp timeout-ms) (<= 100 timeout-ms 60000))
      (%wb-invalid-params "'timeout_ms' must be an integer in 100..60000"))
    (let ((target (string-downcase (string-trim '(#\Space #\Tab) target-raw))))
      (cond
        ((string= target "sandbox") (%wb-eval-sandbox code timeout-ms))
        ((string= target "live")    (%wb-eval-live code timeout-ms))
        (t (%wb-invalid-params "Unknown eval target ~S (expected \"sandbox\" or \"live\")" target-raw))))))

(defun %wb-page-id (page)
  "Return the ID to display, filter and pass back in MCP calls."
  (if (eq :local (page-kind page))
      (%wb-local-note-id (page-id page))
      (page-id page)))

(defun %tool-wb-list-notes (app args)
  (let* ((wb (%resolve-mcp-workbench app))
         (query-raw (%wb-arg args "query"))
         (query (when query-raw
                  (unless (stringp query-raw)
                    (%wb-invalid-params "'query' must be a string"))
                  (string-trim '(#\Space #\Tab) query-raw)))
         (local (scan-pages))
         (remote (let ((state (and wb (notes-model wb))))
                   (when state
                     (append (remote-pages state)
                             (ignore-errors (external-note-pages wb))))))
         (seen (make-hash-table :test 'equal))
         (all nil))
    (dolist (p (append local remote))
      (let* ((id (%wb-page-id p))
             (k (cons (page-kind p) (or id (page-title p)))))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (when (or (null query) (zerop (length query))
                    (search query (or id "") :test #'char-equal)
                    (search query (or (page-title p) "") :test #'char-equal))
            (push p all)))))
    (setf all (nreverse all))
    (%wb-jobj "count" (length all)
              "notes_dir" (sb-ext:native-namestring (uiop:ensure-directory-pathname *notes-dir*))
              "notes"
              (coerce
               (loop for p in all
                     collect (%wb-jobj "id" (%wb-page-id p)
                                       "title" (page-title p)
                                       "kind" (string-downcase (symbol-name (page-kind p)))
                                       "path" (and (page-path p) (sb-ext:native-namestring (page-path p)))))
               'vector))))

(defun %wb-unique-note-match (pages value key)
  "Return the sole local page matching VALUE under KEY, or NIL for no match."
  (let ((match nil))
    (dolist (page pages match)
      (when (string-equal value (funcall key page))
        (when match
          (%wb-invalid-params "Ambiguous note ~S. Use wb_list_notes and supply the exact local relative id." value))
        (setf match page)))))

(defun %tool-wb-read-note (app args)
  (declare (ignore app))
  (let* ((raw-id (%wb-require-string args "id"))
         (root (uiop:ensure-directory-pathname *notes-dir*))
         (real-root (probe-file root)))
    ;; A title need not be a legal pathname. Reject traversal before trying
    ;; either interpretation, but allow repeated dots inside a segment.
    (when (or (zerop (length (string-trim '(#\Space #\Tab) raw-id))) (find #\Nul raw-id)
              (find #\\ raw-id) (char= (char raw-id 0) #\/)
              (member ".." (uiop:split-string raw-id :separator "/") :test #'string=))
      (%wb-invalid-params "Invalid note id ~S" raw-id))
    (unless real-root
      (%wb-invalid-params "Notes directory does not exist: ~A" (namestring root)))
    (let* ((clean (handler-case (%wb-validate-note-relative-id raw-id)
                    (%wb-mcp-invalid-params () nil)))
           (candidate-path
             (when clean
               (let ((p (%wb-note-target real-root clean)))
                 (when (and (not (%wb-path-has-symlink-ancestor-p real-root p))
                            (probe-file p))
                   p))))
           (matched-page
             (unless candidate-path
               (let ((pages (scan-pages)))
                 (or (and clean (%wb-unique-note-match pages clean #'page-id))
                     (%wb-unique-note-match pages raw-id #'page-title)))))
           (final-path (or candidate-path (and matched-page (page-path matched-page)))))
      (unless final-path
        (%wb-invalid-params "Note not found: ~A" raw-id))
      ;; Final containment + symlink verification.
      (let* ((st (ignore-errors (sb-posix:lstat (sb-ext:native-namestring final-path))))
             (real-path (ignore-errors (truename final-path))))
        (unless (and st (sb-posix:s-isreg (sb-posix:stat-mode st))
                     real-path (uiop:subpathp real-path real-root)
                     (note-path-under-root-p final-path))
          (%wb-invalid-params "Refused to read note outside *notes-dir*: ~A" raw-id))
        (let ((id (%wb-local-note-id (local-note-id real-path real-root)))
              (content (uiop:read-file-string real-path :external-format :utf-8)))
          (%wb-jobj "id" id
                    "title" (markdown-title real-path)
                    "kind" "local"
                    "path" (sb-ext:native-namestring real-path)
                    "content" content))))))

(defun %wb-note-lstat (target)
  "Inspect TARGET without following a final symlink. Only ENOENT means absent."
  (handler-case (sb-posix:lstat (sb-ext:native-namestring target))
    (sb-posix:syscall-error (e)
      (unless (= sb-posix:enoent (sb-posix:syscall-errno e)) (error e)))))

(defun %tool-wb-write-note (app args)
  (let* ((raw-id (%wb-require-string args "id"))
         (content (gethash "content" args)))
    (unless (stringp content)
      (%wb-invalid-params "'content' must be a string"))
    (let* ((clean-id (%wb-validate-note-relative-id raw-id))
           (root (uiop:ensure-directory-pathname *notes-dir*)))
      (ensure-directories-exist root)
      (let* ((real-root (truename root))
             (target (%wb-note-target real-root clean-id)))
        (when (%wb-path-has-symlink-ancestor-p real-root target)
          (%wb-invalid-params "Refused to write note through symlink outside *notes-dir*: ~A" raw-id))
        ;; The base belongs to this request only. As in the Notes editor,
        ;; a last check before rename is advisory, not a cross-process lock.
        (let ((existing-st (%wb-note-lstat target)))
          (cond (existing-st
                 (unless (and (sb-posix:s-isreg (sb-posix:stat-mode existing-st))
                              (note-path-under-root-p target))
                   (%wb-invalid-params "Refused to overwrite non-regular or out-of-root note: ~A" raw-id))
                 (atomic-note-save target content
                                   (file-version existing-st
                                                 (uiop:read-file-string target :external-format :utf-8))))
                (t
                 (write-note-atomically
                  target content :create-only t
                  :before-rename (lambda ()
                                   (when (or (%wb-path-has-symlink-ancestor-p real-root target)
                                             (%wb-note-lstat target))
                                     (error "Note appeared during creation. Read it before replacing it.")))))))
        (let ((real-target (truename target)))
          (unless (and (uiop:subpathp real-target real-root)
                       (note-path-under-root-p real-target))
            (%wb-invalid-params "Note path escaped *notes-dir*: ~A" raw-id))
          ;; Refresh open Notes model if present.
          (let ((wb (%resolve-mcp-workbench app)))
            (when (and wb (notes-model wb))
              (ignore-errors
                (setf (local-pages (notes-model wb)) (scan-pages))
                (update-note-rows wb))))
          (%wb-jobj "ok" t
                    "id" (%wb-local-note-id clean-id)
                    "title" (markdown-title real-target)
                    "kind" "local"
                    "path" (sb-ext:native-namestring real-target)
                    "bytes" (length (sb-ext:string-to-octets content :external-format :utf-8))))))))

(defun %tool-wb-list-pins (app args)
  (declare (ignore app args))
  (let* ((pins (list-workbench-pins))
         (items (mapcar #'%wb-pin->json pins)))
    (%wb-jobj "count" (length items)
              "pins" (coerce items 'vector))))

(defun %tool-wb-pin-item (app args)
  (declare (ignore app))
  (let* ((action-raw (%wb-require-string args "action"))
         (kind-raw (%wb-require-string args "kind"))
         (target-raw (gethash "target" args))
         (label (%wb-arg args "label"))
         (action (string-downcase (string-trim '(#\Space #\Tab) action-raw)))
         (kind-str (string-downcase (string-trim '(#\Space #\Tab) kind-raw)))
         (kind-kw (cond
                    ((string= kind-str "file")      :file)
                    ((string= kind-str "note")      :note)
                    ((string= kind-str "program")   :program)
                    ((string= kind-str "command")   :command)
                    ((string= kind-str "reference") :reference)
                    (t (%wb-invalid-params "Unknown pin kind ~S (expected file|note|program|command|reference)" kind-raw)))))
    (unless (or (and (stringp target-raw) (plusp (length target-raw)))
                (and (vectorp target-raw) (not (stringp target-raw))
                     (plusp (length target-raw))
                     (every #'stringp target-raw)))
      (%wb-invalid-params "'target' must be a non-empty string (or non-empty array of strings for program)"))
    (when (and label (not (stringp label)))
      (%wb-invalid-params "'label' must be a string"))
    (let ((target (if (and (vectorp target-raw) (not (stringp target-raw)))
                      (coerce target-raw 'list)
                      target-raw)))
      (cond
        ((string= action "pin")
         (let ((pin (pin-workbench-item kind-kw target :label label)))
           (%wb-jobj "ok" t
                     "action" "pin"
                     "pin" (%wb-pin->json pin))))
        ((string= action "unpin")
         (let ((removed (unpin-workbench-item target kind-kw)))
           (%wb-jobj "ok" t
                     "action" "unpin"
                     "removed" (%wb-jbool removed)
                     "kind" kind-str
                     "target" (if (listp target) (coerce target 'vector) target))))
        (t (%wb-invalid-params "Unknown pin action ~S (expected \"pin\" or \"unpin\")" action-raw))))))

(defun %tool-wb-send-to-shell (app args)
  (let* ((wb (%require-mcp-workbench app))
         (text (gethash "text" args))
         (kind-kw (%wb-parse-terminal-kind (%wb-arg args "kind")))
         (newline-p (if (and (%wb-arg-present-p args "newline")
                             (not (null (gethash "newline" args))))
                        (%wb-json-truthy-p (gethash "newline" args))
                        t)))
    (unless (stringp text)
      (%wb-invalid-params "'text' must be a string"))
    (let ((view (or (active-terminal-view wb kind-kw)
                    (progn
                      (enter-terminal-mode wb kind-kw)
                      (active-terminal-view wb kind-kw)))))
      (unless view
        (error "No active ~(~A~) terminal view is available" kind-kw))
      (let ((payload (if newline-p
                         (format nil "~A~C" text #\Return)
                         text)))
        (term:terminal-write-string view payload)
        (%wb-jobj "ok" t
                  "kind" (string-downcase (symbol-name kind-kw))
                  "bytes_sent" (length (sb-ext:string-to-octets payload :external-format :utf-8))
                  "newline" (%wb-jbool newline-p))))))

(defun %tool-wb-read-terminal (app args)
  (let* ((wb (%require-mcp-workbench app))
         (kind-kw (%wb-parse-terminal-kind (%wb-arg args "kind")))
         (view (active-terminal-view wb kind-kw)))
    (if (null view)
        (%wb-jobj "active" :false
                  "kind" (string-downcase (symbol-name kind-kw))
                  "text" ""
                  "cols" 0
                  "rows" 0
                  "cwd" ""
                  "pid" 0
                  "title" ""
                  "font_size" (%default-term-font-size kind-kw))
        (progn
          (ignore-errors (term:terminal-poll view))
          (%wb-jobj "active" t
                    "kind" (string-downcase (symbol-name kind-kw))
                    "text" (or (ignore-errors (term:terminal-screen-text view)) "")
                    "cols" (term:terminal-cols view)
                    "rows" (term:terminal-rows view)
                    "cwd" (or (term:terminal-cwd view) "")
                    "pid" (term:terminal-child-pid view)
                    "title" (or (term:terminal-title view) "")
                    "font_size" (term:terminal-font-size view))))))

(defun %tool-wb-query-logs (app args)
  (declare (ignore app))
  (let* ((src-raw (%wb-arg args "source"))
         (lvl-raw (%wb-arg args "min_level"))
         (sub-raw (%wb-arg args "subsystem"))
         (contains (%wb-arg args "contains"))
         (limit (or (%wb-arg args "limit") 200)))
    (unless (and (integerp limit) (<= 1 limit 2000))
      (%wb-invalid-params "'limit' must be an integer in 1..2000"))
    (when (and contains (not (stringp contains)))
      (%wb-invalid-params "'contains' must be a string"))
    (when (and sub-raw (not (stringp sub-raw)))
      (%wb-invalid-params "'subsystem' must be a string"))
    (let* ((src-kw (when src-raw
                     (unless (stringp src-raw) (%wb-invalid-params "'source' must be a string"))
                     (let* ((norm (substitute #\- #\_ (string-downcase (string-trim '(#\Space #\Tab) src-raw))))
                            (kw (find norm (remove nil *logd-sources*)
                                      :key (lambda (s) (string-downcase (symbol-name s))) :test #'string=)))
                       (unless kw
                         (%wb-invalid-params "Unknown log source ~S" src-raw))
                       kw)))
           (lvl-kw (when lvl-raw
                     (unless (stringp lvl-raw) (%wb-invalid-params "'min_level' must be a string"))
                     (let* ((norm (string-downcase (string-trim '(#\Space #\Tab) lvl-raw)))
                            (kw (find norm (remove nil *logd-levels*)
                                      :key (lambda (s) (string-downcase (symbol-name s))) :test #'string=)))
                       (unless kw
                         (%wb-invalid-params "Unknown log min_level ~S (expected debug|info|warn|error)" lvl-raw))
                       kw)))
           (sub (%parse-subsystem-filter sub-raw))
           (sock (effective-logd-socket-path)))
      (handler-case
          (let* ((rows (logd-query :limit limit
                                   :source src-kw
                                   :min-level lvl-kw
                                   :subsystem (when (keywordp sub) sub)
                                   :contains (when (and contains (plusp (length contains))) contains)))
                 (filtered (if (stringp sub)
                               (remove-if-not
                                (lambda (row)
                                  (let ((s (getf row :subsystem)))
                                    (and s (string-equal sub (if (symbolp s) (symbol-name s) (princ-to-string s))))))
                                rows)
                               rows)))
            (%wb-jobj "online" t
                      "socket_path" sock
                      "count" (length filtered)
                      "entries" (coerce (mapcar #'%wb-logd-entry->json filtered) 'vector)
                      "error" nil))
        (error (c)
          (%wb-jobj "online" :false
                    "socket_path" sock
                    "count" 0
                    "entries" (%wb-jarr)
                    "error" (princ-to-string c)))))))

(defun %tool-wb-set-fonts (app args)
  (let ((wb (%require-mcp-workbench app))
        (fields '(("scale_all" . :all) ("ui" . :ui) ("code" . :code)
                  ("notes" . :notes) ("repl" . :repl)
                  ("lisp_shell" . :lisp-shell) ("terminal" . :terminal))))
    ;; Some setters update shared desktop settings immediately. Validate
    ;; the whole request before applying the scale or any override.
    (dolist (field fields)
      (multiple-value-bind (px supplied) (gethash (car field) args)
        (let ((max-px (if (eq :ui (cdr field)) 22 28)))
          (when (and supplied (not (and (integerp px) (<= 9 px max-px))))
            (%wb-invalid-params "'~A' must be an integer in 9..~D" (car field) max-px)))))
    (dolist (field fields)
      (let ((px (gethash (car field) args)))
        (when px
          (if (eq :all (cdr field))
              (workbench-apply-font-scale wb px)
              (workbench-set-font-size wb (cdr field) px)))))
    (%wb-jobj "ok" t
              "fonts" (%wb-font-sizes-json wb))))

(defun %tool-wb-layout (app args)
  (let ((wb (%require-mcp-workbench app)))
    ;; Validate rail_mode up front before mutating any UI state.
    (let ((rail-kw
            (when (and (%wb-arg-present-p args "rail_mode")
                       (not (null (gethash "rail_mode" args))))
              (let ((raw (gethash "rail_mode" args)))
                (unless (stringp raw)
                  (%wb-invalid-params "'rail_mode' must be a string (\"full\", \"slim\", or \"hidden\")"))
                (let ((s (string-downcase (string-trim '(#\Space #\Tab) raw))))
                  (cond
                    ((string= s "full")   :full)
                    ((string= s "slim")   :slim)
                    ((string= s "hidden") :hidden)
                    (t (%wb-invalid-params "Unknown rail_mode ~S (expected full|slim|hidden)" raw))))))))
      (when (and (%wb-arg-present-p args "zen_mode")
                 (not (null (gethash "zen_mode" args))))
        (let ((want (%wb-json-truthy-p (gethash "zen_mode" args))))
          (unless (eq (not (null want)) (not (null (zen-mode-p wb))))
            (toggle-zen-mode wb))))
      (when rail-kw
        (setf (rail-mode wb) rail-kw))
      (when (and (%wb-arg-present-p args "drawer_open")
                 (not (null (gethash "drawer_open" args))))
        (setf (drawer-open-p wb) (%wb-json-truthy-p (gethash "drawer_open" args))))
      (when (and (%wb-arg-present-p args "notes_sidebar_open")
                 (not (null (gethash "notes_sidebar_open" args))))
        (setf (notes-sidebar-open-p wb) (%wb-json-truthy-p (gethash "notes_sidebar_open" args))))
      (let ((side2-target (%wb-resolve-side2-target wb)))
        (when (and (%wb-arg-present-p args "side2_terminal_focus")
                   (not (null (gethash "side2_terminal_focus" args)))
                   side2-target)
          (%wb-set-side2-focus side2-target (%wb-json-truthy-p (gethash "side2_terminal_focus" args))))
        (%wb-jobj "ok" t
                  "rail_mode" (string-downcase (symbol-name (rail-mode wb)))
                  "drawer_open" (%wb-jbool (drawer-open-p wb))
                  "notes_sidebar_open" (%wb-jbool (notes-sidebar-open-p wb))
                  "zen_mode" (%wb-jbool (zen-mode-p wb))
                  "side2_available" (%wb-jbool side2-target)
                  "side2_terminal_focus" (when side2-target (%wb-jbool (%wb-side2-focused-p side2-target))))))))

(defparameter *%wb-mcp-tool-dispatch*
  '(("wb_status"        . %tool-wb-status)
    ("wb_select_mode"   . %tool-wb-select-mode)
    ("wb_list_buffers"  . %tool-wb-list-buffers)
    ("wb_open_file"     . %tool-wb-open-file)
    ("wb_read_buffer"   . %tool-wb-read-buffer)
    ("wb_edit_buffer"   . %tool-wb-edit-buffer)
    ("wb_save_buffer"   . %tool-wb-save-buffer)
    ("wb_eval_lisp"     . %tool-wb-eval-lisp)
    ("wb_list_notes"    . %tool-wb-list-notes)
    ("wb_read_note"     . %tool-wb-read-note)
    ("wb_write_note"    . %tool-wb-write-note)
    ("wb_list_pins"     . %tool-wb-list-pins)
    ("wb_pin_item"      . %tool-wb-pin-item)
    ("wb_send_to_shell" . %tool-wb-send-to-shell)
    ("wb_read_terminal" . %tool-wb-read-terminal)
    ("wb_query_logs"    . %tool-wb-query-logs)
    ("wb_set_fonts"     . %tool-wb-set-fonts)
    ("wb_layout"        . %tool-wb-layout)))

;;; ---------------------------------------------------------------------------
;;; 7. JSON-RPC 2.0 Request Dispatcher
;;; ---------------------------------------------------------------------------

(defun %wb-jsonrpc-result (id result)
  (%wb-jobj "jsonrpc" "2.0"
            "id" id
            "result" result))

(defun %wb-jsonrpc-error (id code message &optional data)
  (let ((err (%wb-jobj "code" code "message" message)))
    (when data (setf (gethash "data" err) data))
    (%wb-jobj "jsonrpc" "2.0"
              "id" id
              "error" err)))

(defun %wb-tool-error-result (message &optional code)
  (let ((payload (%wb-jobj "ok" :false "error" message)))
    (when code (setf (gethash "code" payload) code))
    (%wb-jobj "content" (%wb-jarr (%wb-jobj "type" "text" "text" (%wb-json-encode payload)))
              "structuredContent" payload
              "isError" t)))

(defun %dispatch-wb-mcp-request-inner (server request-hash &optional app)
  (unless (hash-table-p request-hash)
    (return-from %dispatch-wb-mcp-request-inner
      (%wb-jsonrpc-error nil -32600 "Invalid Request: expected JSON object")))
  (multiple-value-bind (id has-id-p) (gethash "id" request-hash)
    (let ((method (gethash "method" request-hash))
          (params (gethash "params" request-hash)))
      (unless (stringp method)
        (return-from %dispatch-wb-mcp-request-inner
          (when has-id-p
            (%wb-jsonrpc-error id -32600 "Invalid Request: missing string 'method'"))))
      ;; Notifications without an "id" field produce no JSON-RPC response.
      (when (and (not has-id-p)
                 (or (string= method "notifications/initialized")
                     (string= method "initialized")
                     (string= method "notifications/cancelled")))
        (when (and server (or (string= method "notifications/initialized")
                              (string= method "initialized")))
          (setf (%wb-mcp-server-initialized-p server) t))
        (return-from %dispatch-wb-mcp-request-inner nil))
      (handler-case
          (let ((result
                  (cond
                    ((string= method "initialize")
                     (when server (setf (%wb-mcp-server-initialized-p server) t))
                     (%wb-jobj "protocolVersion" *%wb-mcp-protocol-version*
                               "capabilities" (%wb-jobj "tools" (%wb-jobj "listChanged" :false))
                               "serverInfo" (%wb-jobj "name" *%wb-mcp-server-name*
                                                      "version" *%wb-mcp-server-version*)))
                    ((or (string= method "notifications/initialized")
                         (string= method "initialized"))
                     (when server (setf (%wb-mcp-server-initialized-p server) t))
                     (%wb-jobj))
                    ((string= method "ping")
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
                                           (cddr (assoc name *%wb-extra-mcp-tools* :test #'string=)))))
                         (unless handler
                           (%wb-invalid-params "Unknown tool: ~A" name))
                         (handler-case
                             (let* ((resolved-app (or app (and server (%wb-mcp-server-app server))))
                                    (payload (funcall handler resolved-app args))
                                    (json-text (%wb-json-encode payload)))
                               (%wb-jobj "content" (%wb-jarr (%wb-jobj "type" "text" "text" json-text))
                                         "structuredContent" payload
                                         "isError" :false))
                           (%wb-mcp-invalid-params (e) (error e))
                           (%wb-mcp-no-workbench (e)
                             (%wb-tool-error-result (%wb-mcp-error-message e) "no_workbench"))
                           (error (e)
                             (%wb-tool-error-result (princ-to-string e)))))))
                    (t
                     (return-from %dispatch-wb-mcp-request-inner
                       (when has-id-p
                         (%wb-jsonrpc-error id -32601 (format nil "Method not found: ~A" method))))))))
            (when has-id-p
              (%wb-jsonrpc-result id result)))
        (%wb-mcp-invalid-params (e)
          (when has-id-p
            (%wb-jsonrpc-error id -32602 (%wb-mcp-error-message e))))
        (error (e)
          (when has-id-p
            (%wb-jsonrpc-error id -32603 (princ-to-string e))))))))

(defun dispatch-workbench-mcp-request (request &key app)
  "Synchronously dispatch a parsed JSON-RPC REQUEST hash-table against the Workbench MCP server.
Returns the response hash-table, or NIL for notifications."
  (let ((server *workbench-mcp-server*))
    (%wb-call-in-context
     server
     (lambda () (%dispatch-wb-mcp-request-inner server request app))
     :from-worker-thread nil)))

(defun %handle-wb-mcp-json-line-internal (server line &key app from-worker-thread)
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
    (when (zerop (length trimmed))
      (return-from %handle-wb-mcp-json-line-internal nil))
    (when (> (length (sb-ext:string-to-octets trimmed :external-format :utf-8))
             (max 1024 *workbench-mcp-max-line-bytes*))
      (return-from %handle-wb-mcp-json-line-internal
        (%wb-json-encode (%wb-jsonrpc-error nil -32600
                                            "Invalid Request: line exceeds maximum byte limit"))))
    (let ((parsed (handler-case (generix.json:parse-json trimmed)
                    (error (e)
                      (return-from %handle-wb-mcp-json-line-internal
                        (%wb-json-encode (%wb-jsonrpc-error nil -32700
                                                            (format nil "Parse error: ~A" e))))))))
      (let ((resp (%wb-call-in-context
                   server
                   (lambda () (%dispatch-wb-mcp-request-inner server parsed app))
                   :from-worker-thread from-worker-thread)))
        (when resp
          (%wb-json-encode resp))))))

(defun handle-workbench-mcp-json-line (line &key app)
  "Parse and dispatch one JSON-RPC LINE synchronously.
Returns the encoded JSON response string, or NIL for notifications/blank lines."
  (%handle-wb-mcp-json-line-internal *workbench-mcp-server* line
                                     :app app :from-worker-thread nil))

;;; ---------------------------------------------------------------------------
;;; 8. Unix Domain Socket Listener Lifecycle (0 B Impact on Idle Workbench UI)
;;; ---------------------------------------------------------------------------

(defun %wb-mcp-monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

(defun %wb-mcp-send-octets (sock octets)
  (let ((total (length octets))
        (sent 0)
        (fd (sb-bsd-sockets:socket-file-descriptor sock))
        (deadline (+ (%wb-mcp-monotonic-seconds) *workbench-mcp-line-timeout*)))
    (loop while (< sent total) do
      (let ((rem (- deadline (%wb-mcp-monotonic-seconds))))
        (when (<= rem 0.0d0) (error "Timed out writing Workbench MCP response"))
        (sb-sys:wait-until-fd-usable fd :output (min 0.25d0 rem)))
      (let* ((slice (if (zerop sent) octets (subseq octets sent)))
             (n (handler-case (sb-bsd-sockets:socket-send sock slice (length slice) :nosignal t)
                  (sb-bsd-sockets:interrupted-error () nil)
                  (sb-bsd-sockets:try-again-error () nil))))
        (cond ((null n))
              ((> n 0) (incf sent n))
              (t (error "Short write to Workbench MCP client")))))))

(defun %wb-serve-mcp-client (server client-sock)
  (let ((fd (sb-bsd-sockets:socket-file-descriptor client-sock))
        (line-buf (make-array 512 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
        (chunk-pos 0)
        (chunk-end 0)
        (max-bytes (max 1024 *workbench-mcp-max-line-bytes*)))
    (labels ((send-line (text)
               (let ((octets (sb-ext:string-to-octets
                              (concatenate 'string text (string #\Newline))
                              :external-format :utf-8)))
                 (%wb-mcp-send-octets client-sock octets)))
             (read-bounded-line ()
               (setf (fill-pointer line-buf) 0)
               (let ((partial-deadline nil))
                 (loop
                   (loop while (< chunk-pos chunk-end) do
                     (let ((b (aref chunk chunk-pos)))
                       (incf chunk-pos)
                       (when (= b 10)
                         (return-from read-bounded-line
                           (sb-ext:octets-to-string line-buf :external-format :utf-8)))
                       (when (>= (fill-pointer line-buf) max-bytes)
                         (return-from read-bounded-line :oversized))
                       (vector-push-extend b line-buf)
                       (unless partial-deadline
                         (setf partial-deadline (+ (%wb-mcp-monotonic-seconds) *workbench-mcp-line-timeout*)))))
                   (unless (%wb-mcp-server-running-p server)
                     (return-from read-bounded-line :eof))
                   (when (and partial-deadline (>= (%wb-mcp-monotonic-seconds) partial-deadline))
                     (return-from read-bounded-line :timeout))
                   (let ((wait-sec (if partial-deadline
                                       (min 0.1d0 (max 0.005d0 (- partial-deadline (%wb-mcp-monotonic-seconds))))
                                       0.1d0)))
                     (when (sb-sys:wait-until-fd-usable fd :input wait-sec)
                       (multiple-value-bind (_data n)
                           (handler-case (sb-bsd-sockets:socket-receive client-sock chunk (length chunk))
                             (sb-bsd-sockets:interrupted-error () (values nil :retry))
                             (sb-bsd-sockets:try-again-error () (values nil :retry))
                             (sb-bsd-sockets:socket-error () (values nil 0)))
                         (declare (ignore _data))
                         (cond
                           ((or (null n) (eq n :retry)))
                           ((zerop n)
                            (return-from read-bounded-line
                              (if (plusp (fill-pointer line-buf))
                                  (sb-ext:octets-to-string line-buf :external-format :utf-8)
                                  :eof)))
                           (t
                            (setf chunk-pos 0 chunk-end n))))))))))
      (unwind-protect
           (handler-case
               (progn
                 (setf (sb-bsd-sockets:non-blocking-mode client-sock) t)
                 (loop while (%wb-mcp-server-running-p server)
                       for line = (read-bounded-line)
                       until (member line '(:eof :timeout))
                       do (cond
                            ((eq line :oversized)
                             (send-line (%wb-json-encode
                                         (%wb-jsonrpc-error nil -32600
                                                            "Invalid Request: line exceeds maximum byte limit")))
                             (return))
                            (t
                             (let ((resp (%handle-wb-mcp-json-line-internal
                                          server line :from-worker-thread t)))
                               (when resp (send-line resp)))))))
             (error () nil))
        (ignore-errors (sb-bsd-sockets:socket-close client-sock))))))

(defun %wb-mcp-accept-loop (server)
  (let ((sock (%wb-mcp-server-socket server)))
    (loop while (%wb-mcp-server-running-p server) do
      (handler-case
          (let ((fd (sb-bsd-sockets:socket-file-descriptor sock)))
            (when (and fd (>= fd 0)
                       (sb-sys:wait-until-fd-usable fd :input 0.05))
              (when (%wb-mcp-server-running-p server)
                (let ((client (handler-case (sb-bsd-sockets:socket-accept sock)
                                (sb-bsd-sockets:interrupted-error () nil)
                                (sb-bsd-sockets:socket-error () nil))))
                  (when client
                    (let ((th (sb-thread:make-thread
                               (lambda ()
                                 (unwind-protect (%wb-serve-mcp-client server client)
                                   (sb-thread:with-recursive-lock ((%wb-mcp-server-lock server))
                                     (setf (%wb-mcp-server-client-threads server)
                                           (delete sb-thread:*current-thread*
                                                   (%wb-mcp-server-client-threads server))))))
                               :name "generix-workbench-mcp-client")))
                      (sb-thread:with-recursive-lock ((%wb-mcp-server-lock server))
                        (push th (%wb-mcp-server-client-threads server)))))))))
        (error ()
          (unless (%wb-mcp-server-running-p server) (return))
          (sleep 0.02))))))

(defun start-workbench-mcp-server (&key socket-path app)
  "Start the Generix Super-Workbench JSON-RPC 2.0 MCP server on a Unix domain socket.
Stops any existing running *WORKBENCH-MCP-SERVER* first to prevent leaked threads/sockets.
Returns the WORKBENCH-MCP-SERVER instance."
  (when *workbench-mcp-server*
    (stop-workbench-mcp-server *workbench-mcp-server*))
  (let* ((path (let ((p (or socket-path (workbench-mcp-socket-path))))
                 (if (pathnamep p) (namestring p) p)))
         (sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (server (make-instance 'workbench-mcp-server
                                :app app
                                :socket-path path))
         (started nil))
    (unwind-protect
         (progn
           (ensure-directories-exist (pathname path))
           (ignore-errors (sb-posix:unlink path))
           (sb-bsd-sockets:socket-bind sock path)
           (sb-bsd-sockets:socket-listen sock 16)
           (setf (sb-bsd-sockets:non-blocking-mode sock) t
                 (%wb-mcp-server-socket server) sock
                 (%wb-mcp-server-running-p server) t
                 (%wb-mcp-server-thread server)
                 (sb-thread:make-thread (lambda () (%wb-mcp-accept-loop server))
                                        :name "generix-workbench-mcp-listener")
                 *workbench-mcp-server* server
                 started t)
           (when app (setf *mcp-workbench-app* app))
           server)
      (unless started
        (setf (%wb-mcp-server-running-p server) nil)
        (ignore-errors (sb-bsd-sockets:socket-close sock))
        (ignore-errors (sb-posix:unlink path))))))

(defun stop-workbench-mcp-server (&optional (server *workbench-mcp-server*))
  "Stop SERVER cleanly, join/teardown threads, close and unlink the Unix domain socket,
and close any lazy sandbox evaluator."
  (when server
    (setf (%wb-mcp-server-running-p server) nil)
    (let ((th (%wb-mcp-server-thread server)))
      (when (and th (sb-thread:thread-alive-p th)
                 (not (eq th sb-thread:*current-thread*)))
        (ignore-errors (sb-thread:join-thread th :timeout 1.0))
        (when (sb-thread:thread-alive-p th)
          (ignore-errors (sb-thread:terminate-thread th))))
      (setf (%wb-mcp-server-thread server) nil))
    (let ((clients (sb-thread:with-recursive-lock ((%wb-mcp-server-lock server))
                     (prog1 (%wb-mcp-server-client-threads server)
                       (setf (%wb-mcp-server-client-threads server) nil)))))
      (dolist (ct clients)
        (when (and ct (sb-thread:thread-alive-p ct)
                   (not (eq ct sb-thread:*current-thread*)))
          (ignore-errors (sb-thread:join-thread ct :timeout 0.5))
          (when (sb-thread:thread-alive-p ct)
            (ignore-errors (sb-thread:terminate-thread ct))))))
    (when (%wb-mcp-server-socket server)
      (ignore-errors (sb-bsd-sockets:socket-close (%wb-mcp-server-socket server)))
      (setf (%wb-mcp-server-socket server) nil))
    (when (%wb-mcp-server-socket-path server)
      (ignore-errors (sb-posix:unlink (%wb-mcp-server-socket-path server))))
    (when (eq *workbench-mcp-server* server)
      (setf *workbench-mcp-server* nil))
    (when (and (%wb-mcp-server-app server) (eq *mcp-workbench-app* (%wb-mcp-server-app server)))
      (setf *mcp-workbench-app* nil))
    (%wb-close-sandbox-evaluator)
    t))
