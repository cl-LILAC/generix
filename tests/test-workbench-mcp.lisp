;;;; Comprehensive Unit & Socket Integration Test Suite for Generix Super-Workbench MCP Server.
;;;;
;;;; Runs both before and after generix.asd integration: explicitly loads
;;;; apps/workbench/workbench-mcp.lisp when START-WORKBENCH-MCP-SERVER is not yet defined.

(require :asdf)
(require :sb-bsd-sockets)
(require :sb-posix)

(let* ((tests-dir (make-pathname :name nil :type nil :version nil :defaults *load-truename*))
       (repo-root (make-pathname :name nil :type nil :version nil
                                 :directory (butlast (pathname-directory tests-dir))
                                 :defaults tests-dir)))
  (asdf:load-asd (merge-pathnames "generix.asd" repo-root))
  (asdf:load-system "generix/core")
  (let* ((wb-pkg (find-package :generix.workbench))
         (start-sym (and wb-pkg (find-symbol "START-WORKBENCH-MCP-SERVER" wb-pkg))))
    (unless (and start-sym (fboundp start-sym))
      (load (merge-pathnames "apps/workbench/workbench-mcp.lisp" repo-root)))))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-mcp-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:json #:generix.json)))

(in-package #:generix.workbench-mcp-tests)

(defun jget (obj &rest path)
  (let ((cur obj))
    (dolist (k path cur)
      (cond
        ((null cur) (return nil))
        ((and (hash-table-p cur) (stringp k))
         (setf cur (gethash k cur)))
        ((and (vectorp cur) (integerp k) (<= 0 k (1- (length cur))))
         (setf cur (aref cur k)))
        (t (return nil))))))

(defun jobj (&rest pairs)
  (apply #'wb::%wb-jobj pairs))

(defun rpc-call (id method &key params app)
  (let ((req (jobj "jsonrpc" "2.0" "id" id "method" method)))
    (when params (setf (gethash "params" req) params))
    (let ((line (wb:handle-workbench-mcp-json-line (wb::%wb-json-encode req) :app app)))
      (when line (json:parse-json line)))))

(defun tool-call (id name &key args app)
  (rpc-call id "tools/call"
            :params (jobj "name" name "arguments" (or args (jobj)))
            :app app))

(defun tool-payload (resp)
  (let ((txt (jget resp "result" "content" 0 "text")))
    (when (stringp txt)
      (json:parse-json txt))))

(defun send-socket-line (sock line)
  (let* ((payload (concatenate 'string line (string #\Newline)))
         (octets (sb-ext:string-to-octets payload :external-format :utf-8)))
    (sb-bsd-sockets:socket-send sock octets (length octets) :nosignal t)))

(defun recv-socket-line (sock &key (timeout 3.0d0))
  (let ((fd (sb-bsd-sockets:socket-file-descriptor sock))
        (buf (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (byte-arr (make-array 1 :element-type '(unsigned-byte 8)))
        (deadline (+ (/ (get-internal-real-time) (float internal-time-units-per-second 1.0d0)) timeout)))
    (loop
      (let ((rem (- deadline (/ (get-internal-real-time) (float internal-time-units-per-second 1.0d0)))))
        (when (<= rem 0.0d0) (error "Timed out reading line from Workbench MCP Unix socket"))
        (when (sb-sys:wait-until-fd-usable fd :input (min 0.1d0 rem))
          (multiple-value-bind (_data n)
              (sb-bsd-sockets:socket-receive sock byte-arr 1)
            (declare (ignore _data))
            (cond
              ((null n))
              ((zerop n) (error "Unexpected EOF from Workbench MCP Unix socket"))
              (t
               (let ((b (aref byte-arr 0)))
                 (if (= b 10)
                     (return (sb-ext:octets-to-string buf :external-format :utf-8))
                     (vector-push-extend b buf)))))))))))

(defparameter *expected-18-tools*
  '("wb_status"
    "wb_select_mode"
    "wb_list_buffers"
    "wb_open_file"
    "wb_read_buffer"
    "wb_edit_buffer"
    "wb_save_buffer"
    "wb_eval_lisp"
    "wb_list_notes"
    "wb_read_note"
    "wb_write_note"
    "wb_list_pins"
    "wb_pin_item"
    "wb_send_to_shell"
    "wb_read_terminal"
    "wb_query_logs"
    "wb_set_fonts"
    "wb_layout"))

(defun check-buffer-targets (app home)
  (let* ((saved-notes (wb::notes-model app))
         (notes (make-instance 'wb::notes-state))
         (page (wb:make-page :kind :switchyard :id "synthetic" :title "Lamp"))
         (buffer (ed:make-editor-buffer :name "Lamp" :text "Unsent"))
         (a (ed:make-editor-buffer :name "count.txt" :text "one"
                                   :pathname (merge-pathnames "a/count.txt" home)))
         (b (ed:make-editor-buffer :name "count.txt" :text "two"
                                   :pathname (merge-pathnames "b/count.txt" home)))
         (old (wb::documents app)))
    ;; Exercise the real note ownership table with no provider or outbox entry.
    (unwind-protect
         (progn
           (setf (wb::notes-model app) notes
                 (gethash buffer (wb::note-buffers notes)) page
                 (wb::documents app) (list* buffer a b old))
           (let ((before (ed:buffer-revision buffer))
                 (read-back (tool-payload (tool-call 77 "wb_read_buffer" :app app
                                                     :args (jobj "name" "Lamp"))))
                 (list-back (tool-payload (tool-call 76 "wb_list_buffers" :app app))))
             (run-check "Remote notes are readable but cannot be edited or synced by Editor tools"
               (and (string= "Unsent" (jget read-back "text"))
                    (eq t (jget read-back "remote_note"))
                    (eq t (jget list-back "buffers" 0 "remote_note"))
                    (eq :false (jget list-back "buffers" 1 "remote_note"))
                    (eql -32602 (jget (tool-call 78 "wb_edit_buffer" :app app
                                                :args (jobj "name" "Lamp" "text" "Changed" "save" :false))
                                      "error" "code"))
                    (eql -32602 (jget (tool-call 82 "wb_edit_buffer" :app app
                                                :args (jobj "name" "Lamp" "text" "Changed" "save" t))
                                      "error" "code"))
                    (eql -32602 (jget (tool-call 79 "wb_save_buffer" :app app
                                                :args (jobj "name" "Lamp" "force" t)) "error" "code"))
                    (string= (ed:buffer-text buffer) "Unsent")
                    (= before (ed:buffer-revision buffer)))))
           (run-check "An ambiguous name cannot pick the first buffer in display order"
             (and (eql -32602 (jget (tool-call 80 "wb_edit_buffer" :app app
                                              :args (jobj "name" "count.txt" "text" "Changed"))
                                    "error" "code"))
                  (string= "one" (ed:buffer-text a))
                  (string= "two" (ed:buffer-text b))
                  (eq b (wb::%wb-find-buffer app (namestring (ed:buffer-pathname b)))))))
      (remhash buffer (wb::note-buffers notes))
      (setf (wb::documents app) old (wb::notes-model app) saved-notes))))

(defun check-note-file-route (app)
  "Return a retained note's unsaved contents and position to its own view."
  (let* ((path (merge-pathnames "Route.md" wb:*notes-dir*))
         (notes (make-instance 'wb::notes-state))
         (old-state (wb::notes-model app))
         (old-docs (wb::documents app))
         (view (wb::widget app :note-view))
         (prior (wb::code-buffer view))
         (editor (wb::%wb-active-editor-buffer app))
         (line (ed:buffer-cursor-line editor))
         (col (ed:buffer-cursor-col editor)))
    (with-open-file (out path :direction :output :if-exists :error)
      (write-string "# Route" out))
    (let* ((file (truename path))
           (page (wb:make-page :id "Route" :kind :local :title "Route" :path file))
           (buffer (ed:make-editor-buffer :name "Route.md" :pathname file
                                          :text (format nil "# Route~%Unsent~%More"))))
      (unwind-protect
           (progn
             ;; Preinstall the model so entering Notes cannot start a provider.
             (setf (wb::notes-model app) notes
                   (wb::local-pages notes) (list page)
                   (gethash buffer (wb::note-buffers notes)) page
                   (wb::documents app) (cons buffer old-docs))
             (let ((reply (tool-payload
                           (tool-call 88 "wb_open_file" :app app
                                      :args (jobj "path" (namestring file) "line" 9)))))
               (run-check "Opening a retained note focuses and reports Notes without moving Editor"
                 (and (equal "notes" (jget reply "mode"))
                      (equal (namestring file) (jget reply "path"))
                      (eql 3 (jget reply "line")) (eql 3 (jget reply "lines"))
                      (eq view (generix.ui:ui-focused-node (generix.ui:ui-app-root app)))
                      (eq buffer (wb::code-buffer view))
                      (= 2 (ed:buffer-cursor-line buffer))
                      (eq editor (wb::%wb-active-editor-buffer app))
                      (= line (ed:buffer-cursor-line editor)) (= col (ed:buffer-cursor-col editor))
                      (equal "# Route" (uiop:read-file-string file))))))
        (wb::select-mode app :code)
        (setf (wb::code-buffer view) prior
              (wb::notes-model app) old-state
              (wb::documents app) old-docs)
        (wb::reset-notes-page app)))))

(defun check-mode-and-font-validation (app)
  (run-check "Terminal aliases resolve to the published glish mode without launching it"
    (every (lambda (name) (eq :lisp-shell (wb::%wb-parse-mode app name)))
           '("glish" "lisp-shell" "terminal" "term")))
  (let* ((before (wb::%wb-font-sizes-json app))
         (size (if (= 17 (jget before "code")) 18 17)))
    (dolist (bad (list (jobj "scale_all" size "terminal" "bad")
                       (jobj "code" size "notes" 8)
                       (jobj "scale_all" size "ui" 23)
                       (jobj "code" size "repl" 13.5)
                       (jobj "code" size "notes" nil)))
      (run-check "Invalid later font fields leave every earlier font unchanged"
        (and (eql -32602 (jget (tool-call 89 "wb_set_fonts" :app app :args bad) "error" "code"))
             (equalp before (wb::%wb-font-sizes-json app)))))))

(defun check-local-note-targets ()
  "Exercise ambiguous reads and literal writes inside the temporary notebook."
  (flet ((put (id text)
           (tool-payload (tool-call 83 "wb_write_note" :args (jobj "id" id "content" text))))
         (fetch (id)
           (tool-call 84 "wb_read_note" :args (jobj "id" id))))
    (let* ((old (format nil "# Lamp~%One~%"))
           (new (format nil "# Lamp~%Two~%"))
           (first (put "Bench/Run..1" old))
           (path (jget first "path")))
      (run-check "Repeated dots inside a segment round-trip through the local note tools"
        (and path (equal old (jget (tool-payload (fetch "Bench/Run..1.md")) "content"))))
      (put "Bench/run..1" "# Lamp")
      (dolist (id '("Lamp" "lamp" "Bench/RUN..1.md"))
        (let ((reply (fetch id)))
          (run-check "Ambiguous note title or folded ID requires a specific destination"
            (and (eql -32602 (jget reply "error" "code"))
                 (search "wb_list_notes" (jget reply "error" "message"))))))
      (run-check "A literal write creates a new page whose exact path wins over duplicate titles"
        (and (equal "Lamp" (jget (put "Lamp" "# Hold") "id"))
             (equal "Hold" (jget (tool-payload (fetch "Lamp")) "title"))
             (equal old (jget (tool-payload (fetch "Bench/Run..1")) "content"))
             (equal "# Lamp" (jget (tool-payload (fetch "Bench/run..1")) "content"))))
      (sb-posix:chmod path #o640)
      (let ((base (wb::file-version (sb-posix:stat path) old)))
        (run-check "Replacement preserves ordinary file permissions"
          (and (eq t (jget (put "Bench/Run..1" new) "ok"))
               (= #o640 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path))))))
        (run-check "A stale Notes save following an MCP replacement cannot silently undo it"
          (and (handler-case (progn (wb::atomic-note-save (pathname path) old base) nil)
                 (error (e) (search "changed on disk" (princ-to-string e))))
               (equal new (jget (tool-payload (fetch "Bench/Run..1")) "content"))))))))

(defun check-shared-note-replacement ()
  (let ((path (merge-pathnames "First.md" wb:*notes-dir*)))
    (run-check "A file created between the last check and publication survives"
      (and (handler-case
               (progn
                 (wb::write-note-atomically path "proposed" :create-only t
                   :before-rename (lambda ()
                                    (with-open-file (out path :direction :output :if-exists :error)
                                      (write-string "arrived" out))))
                 nil)
             (sb-posix:syscall-error (e) (= sb-posix:eexist (sb-posix:syscall-errno e))))
           (equal "arrived" (uiop:read-file-string path)))))
  ;; Some builders have a single group. Never require privilege or change
  ;; anything outside the suite's scratch notebook.
  (flet ((put (text)
           (tool-payload (tool-call 95 "wb_write_note"
                                    :args (jobj "id" "Shared/Plan" "content" text)))))
    (let* ((path (jget (put "first") "path"))
           (st (sb-posix:stat path))
           (uid (sb-posix:stat-uid st))
           (gid (sb-posix:stat-gid st))
           (groups (mapcar #'parse-integer (uiop:split-string
                                            (uiop:run-program '("id" "-G") :output :line)
                                            :separator '(#\Space)))))
      ;; A user namespace can report an unmapped supplementary group as
      ;; 65534 even though the file system cannot assign that ID. Exercise
      ;; the first usable extra group. Always verify the original group
      ;; when the builder has only one.
      (let ((other (loop for n in groups
                         unless (= n gid)
                           do (handler-case
                                  (progn (sb-posix:chown path uid n) (return n))
                                (sb-posix:syscall-error (e)
                                  (unless (member (sb-posix:syscall-errno e)
                                                  (list sb-posix:einval sb-posix:eperm))
                                    (error e)))))))
        (format t "~&  [INFO] Checking note replacement with ~A group.~%"
                (if other "a supplementary" "the original"))
        (sb-posix:chmod path #o640)
        (run-check "Notes replacement retains the file owner and group before granting group read"
          (let* ((result (put "second")) (after (sb-posix:stat path)))
            (and (jget result "ok") (= uid (sb-posix:stat-uid after))
                 (= (or other gid) (sb-posix:stat-gid after))
                 (= #o640 (logand #o777 (sb-posix:stat-mode after)))
                 (equal "second" (uiop:read-file-string path)))))))))

(defun check-native-note-ids ()
  "MCP IDs must survive a round trip without Lisp pathname escaping or suffix loss."
  (flet ((put (id text)
           (tool-call 85 "wb_write_note" :args (jobj "id" id "content" text)))
         (fetch (id)
           (tool-call 86 "wb_read_note" :args (jobj "id" id))))
    (dolist (id '("Bench/Run..1" "Bench/Run.2" "Bench [1]/Run?.*" "Bench/Log" "Bench/Log.md.md"))
      (let* ((receipt (tool-payload (put id id)))
             (listing (tool-payload (tool-call 87 "wb_list_notes" :args (jobj "query" id))))
             (row (find id (jget listing "notes") :key (lambda (r) (jget r "id")) :test #'equal))
             (page (and row (tool-payload (fetch (jget row "id"))))))
        (run-check "Listed local IDs and native paths match both read and write replies"
          (and (equal id (jget receipt "id"))
               (equal id (jget page "id"))
               (equal id (jget page "content"))
               (equal (jget receipt "path") (jget row "path"))
               (equal (jget page "path") (jget row "path"))
               (null (find #\\ (jget row "path")))
               (probe-file (sb-ext:parse-native-namestring (jget row "path")))))))
    (run-check "Single and double Markdown suffixes remain independently addressable"
      (and (equal "Bench/Log" (jget (tool-payload (fetch "Bench/Log.md")) "content"))
           (equal "Bench/Log.md.md" (jget (tool-payload (fetch "Bench/Log.md.md")) "content"))))
    (dolist (id (list "" "   " (string #\Tab) "Bench//Log" "Bench/../Log"))
      (run-check "Empty, blank and invalid note IDs are still refused"
        (and (eql -32602 (jget (fetch id) "error" "code"))
             (eql -32602 (jget (put id "invalid") "error" "code")))))
    (put "Plan" "untouched")
    (dolist (id (list " Plan" (format nil "~CPlan" #\Tab) "Plan " "Bench/Log.md.md"))
      (let* ((receipt (tool-payload (put id "initial")))
             (listing (tool-payload (tool-call 88 "wb_list_notes")))
             (row (find (jget receipt "path") (jget listing "notes")
                        :key (lambda (r) (jget r "path")) :test #'equal))
             (readback (and row (tool-payload (fetch (jget row "id")))))
             (rewrite (and readback (tool-payload (put (jget readback "id") "revised")))))
        (run-check "A listed ID can be read and rewritten without changing its plain sibling"
          (and (equal "initial" (jget readback "content"))
               (equal (jget receipt "path") (jget readback "path"))
               (equal (jget receipt "path") (jget rewrite "path"))
               (equal "revised" (jget (tool-payload (fetch id)) "content"))
               (equal "untouched" (jget (tool-payload (fetch "Plan")) "content"))
               (equal "Bench/Log" (jget (tool-payload (fetch "Bench/Log")) "content"))))))
    (let ((alias (merge-pathnames (sb-ext:parse-native-namestring "Link [1]") wb:*notes-dir*)))
      (sb-posix:symlink "Bench" alias)
      (run-check "Literal escaped characters cannot hide a symlink to another notebook folder"
        (and (eql -32602 (jget (fetch "Link [1]/Log") "error" "code"))
             (eql -32602 (jget (put "Link [1]/Log" "changed") "error" "code"))
             (equal "Bench/Log" (jget (tool-payload (fetch "Bench/Log")) "content")))))))

(defun check-native-open (app)
  (let* ((id "Bench [1]/Run?.*")
         (note (tool-payload (tool-call 94 "wb_read_note" :args (jobj "id" id))))
         (native (jget note "path"))
         (legacy (namestring (sb-ext:parse-native-namestring native))))
    (assert (and native (find #\\ legacy) (not (equal native legacy))))
    (dolist (path (list native legacy))
      (run-check "Both the note path and the older Lisp spelling open the same literal file"
        (let* ((op (tool-payload (tool-call 95 "wb_open_file" :app app :args (jobj "path" path))))
               (rb (tool-payload (tool-call 96 "wb_read_buffer" :app app :args (jobj "name" path))))
               (ls (tool-payload (tool-call 97 "wb_list_buffers" :app app))))
          (and (eq t (jget op "ok")) (equal native (jget op "path"))
               (equal native (jget rb "path")) (equal id (jget rb "text"))
               (= 1 (count native (jget ls "buffers") :key (lambda (b) (jget b "path")) :test #'equal))))))
    (let ((other (sb-ext:parse-native-namestring legacy)))
      (assert (uiop:subpathp other (truename wb:*notes-dir*)))
      (ensure-directories-exist other)
      (with-open-file (out other :direction :output :if-exists :error)
        (write-string "another file" out))
      (run-check "A legacy path which is itself a literal file is ambiguous"
        (eql -32602 (jget (tool-call 98 "wb_open_file" :app app :args (jobj "path" legacy))
                         "error" "code"))))))

(defun check-association (live)
  (let ((closed (make-instance 'wb:workbench-app)))
    (generix.windows:app-window-closing closed nil)
    (let ((wb::*mcp-workbench-app* closed))
      (run-check "A closed Workbench cannot receive requests or redirect them to a different app"
        (and (null (wb::%resolve-mcp-workbench closed))
             (null (wb::%resolve-mcp-workbench))
             (eq live (wb::%resolve-mcp-workbench live))
             (equal "no_workbench" (jget (tool-payload (tool-call 81 "wb_status" :app closed))
                                         "code")))))))

(with-checks ("Generix Super-Workbench MCP Server suite")
  (with-temp-dir (home "workbench-mcp-test-" :in "build/")
    (let* ((wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
           (wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
           (wb::*workbench-pins-loaded-path* :unloaded)
           (wb:*logd-socket-path* (namestring (merge-pathnames "nonexistent-logd.sock" home)))
           (wb:*switchyard-notes-provider* nil)
           (wb::*mcp-workbench-app* nil)
           (wb::*workbench-mcp-socket-path* nil)
           (saved-live (make-hash-table :test #'eq)))
      (ensure-directories-exist wb:*notes-dir*)
      (ensure-directories-exist wb:*notes-outbox-dir*)
      (generix.canvas:ensure-fonts-loaded)
      ;; Snapshot any existing live workbenches so we can test no-workbench mode cleanly.
      (maphash (lambda (k v) (setf (gethash k saved-live) v)) wb::*live-workbenches*)
      (clrhash wb::*live-workbenches*)

      (unwind-protect
           (progn
             ;; ---------------------------------------------------------------
             ;; 1. Protocol Handshake, Notifications, Tools Listing & Errors
             ;; ---------------------------------------------------------------
             (let ((init (rpc-call 1 "initialize"
                                   :params (jobj "protocolVersion" "2025-06-18"
                                                 "clientInfo" (jobj "name" "test" "version" "1")))))
               (run-check "initialize returns protocolVersion 2025-06-18 and generix-workbench serverInfo"
                 (and (eql (jget init "id") 1)
                      (string= (or (jget init "result" "protocolVersion") "") "2025-06-18")
                      (string= (or (jget init "result" "serverInfo" "name") "") "generix-workbench")
                      (string= (or (jget init "result" "serverInfo" "version") "") "0.1.0")
                      (hash-table-p (jget init "result" "capabilities" "tools")))))

             (let ((notif (wb:handle-workbench-mcp-json-line
                           (wb::%wb-json-encode (jobj "jsonrpc" "2.0" "method" "notifications/initialized")))))
               (run-check "notifications/initialized notification produces no response"
                 (null notif)))

             (let ((pong (rpc-call 2 "ping")))
               (run-check "ping returns empty result object"
                 (and (eql (jget pong "id") 2)
                      (hash-table-p (jget pong "result")))))

             (let* ((resp (rpc-call 3 "tools/list"))
                    (tools (jget resp "result" "tools"))
                    (names (when (vectorp tools)
                             (loop for tl across tools collect (jget tl "name")))))
               (run-check "tools/list exposes all 18 Workbench tools with valid JSON schemas"
                 (and (= (length names) 18)
                      (every (lambda (n) (member n names :test #'string=)) *expected-18-tools*)
                      (every (lambda (tl)
                               (and (stringp (jget tl "name"))
                                    (stringp (jget tl "description"))
                                    (string= (or (jget tl "inputSchema" "type") "") "object")
                                    (hash-table-p (jget tl "inputSchema" "properties"))))
                             (coerce tools 'list)))))

             ;; Error codes: invalid JSON (-32700), non-object (-32600), unknown method (-32601), unknown tool (-32602)
             (let ((bad-json (json:parse-json (wb:handle-workbench-mcp-json-line "{not valid json")))
                   (bad-req  (json:parse-json (wb:handle-workbench-mcp-json-line "[1,2,3]")))
                   (bad-meth (rpc-call 4 "unknown/method"))
                   (bad-tool (tool-call 5 "wb_does_not_exist")))
               (run-check "invalid JSON returns JSON-RPC parse error -32700"
                 (eql (jget bad-json "error" "code") -32700))
               (run-check "non-object request returns JSON-RPC invalid request -32600"
                 (eql (jget bad-req "error" "code") -32600))
               (run-check "unknown method returns JSON-RPC method not found -32601"
                 (eql (jget bad-meth "error" "code") -32601))
               (run-check "unknown tool returns JSON-RPC invalid params -32602"
                 (eql (jget bad-tool "error" "code") -32602)))

             ;; ---------------------------------------------------------------
             ;; 2. No-Workbench Behavior (Clean Error vs Workbench-Free Tools)
             ;; ---------------------------------------------------------------
             (let* ((no-wb (tool-call 10 "wb_status"))
                    (no-wb-body (tool-payload no-wb)))
               (run-check "wb_status returns clean structured JSON error when no Workbench is open"
                 (and (eq (jget no-wb "result" "isError") t)
                      (eq (jget no-wb-body "ok") :false)
                      (string= (or (jget no-wb-body "code") "") "no_workbench")
                      (stringp (jget no-wb-body "error")))))

             (let* ((logs-resp (tool-call 11 "wb_query_logs" :args (jobj "limit" 10)))
                    (logs-body (tool-payload logs-resp)))
               (run-check "wb_query_logs returns clean offline fallback without a live Workbench"
                 (and (eq (jget logs-resp "result" "isError") :false)
                      (eq (jget logs-body "online") :false)
                      (eql (jget logs-body "count") 0)
                      (vectorp (jget logs-body "entries"))
                      (stringp (jget logs-body "error")))))

             ;; Notes tools work without a live Workbench + strict path traversal rejection
             (let* ((wn (tool-call 12 "wb_write_note"
                                   :args (jobj "id" "Projects/mcp-plan"
                                               "content" (format nil "# MCP Plan~%Hello from Workbench MCP.~%"))))
                    (wn-body (tool-payload wn))
                    (ln (tool-call 13 "wb_list_notes" :args (jobj "query" "mcp")))
                    (ln-body (tool-payload ln))
                    (rn-id (tool-call 14 "wb_read_note" :args (jobj "id" "Projects/mcp-plan")))
                    (rn-id-body (tool-payload rn-id))
                    (rn-title (tool-call 15 "wb_read_note" :args (jobj "id" "MCP Plan")))
                    (rn-title-body (tool-payload rn-title)))
               (run-check "wb_write_note atomically creates nested note under *notes-dir*"
                 (and (eq (jget wn "result" "isError") :false)
                      (eq (jget wn-body "ok") t)
                      (string= (or (jget wn-body "id") "") "Projects/mcp-plan")
                      (probe-file (jget wn-body "path"))))
               (run-check "wb_list_notes finds newly written note with query filter"
                 (and (= (or (jget ln-body "count") 0) 1)
                      (string= (or (jget ln-body "notes" 0 "id") "") "Projects/mcp-plan")
                      (string= (or (jget ln-body "notes" 0 "title") "") "MCP Plan")))
               (run-check "wb_read_note reads note by relative id and by title"
                 (and (search "Hello from Workbench MCP." (or (jget rn-id-body "content") ""))
                      (search "Hello from Workbench MCP." (or (jget rn-title-body "content") "")))))

             (check-local-note-targets)
             (check-native-note-ids)
             (check-shared-note-replacement)

             ;; Path traversal rejection on both read and write
             (let ((bad-w1 (tool-call 16 "wb_write_note" :args (jobj "id" "../escape" "content" "bad")))
                   (bad-w2 (tool-call 17 "wb_write_note" :args (jobj "id" "/tmp/escape" "content" "bad")))
                   (bad-w3 (tool-call 18 "wb_write_note" :args (jobj "id" "Projects/../../escape" "content" "bad")))
                   (bad-w4 (tool-call 19 "wb_write_note" :args (jobj "id" ".hidden/secret" "content" "bad")))
                   (bad-r1 (tool-call 20 "wb_read_note"  :args (jobj "id" "../escape")))
                   (bad-r2 (tool-call 21 "wb_read_note"  :args (jobj "id" "/etc/passwd"))))
               (run-check "wb_write_note and wb_read_note strictly reject path traversal and hidden paths"
                 (and (eql (jget bad-w1 "error" "code") -32602)
                      (eql (jget bad-w2 "error" "code") -32602)
                      (eql (jget bad-w3 "error" "code") -32602)
                      (eql (jget bad-w4 "error" "code") -32602)
                      (eql (jget bad-r1 "error" "code") -32602)
                      (eql (jget bad-r2 "error" "code") -32602))))

             ;; Pins tools work without a live Workbench
             (let* ((pin-resp (tool-call 22 "wb_pin_item"
                                         :args (jobj "action" "pin"
                                                     "kind" "note"
                                                     "target" "Projects/mcp-plan"
                                                     "label" "MCP Plan")))
                    (list1 (tool-payload (tool-call 23 "wb_list_pins")))
                    (unpin-resp (tool-call 24 "wb_pin_item"
                                           :args (jobj "action" "unpin"
                                                       "kind" "note"
                                                       "target" "Projects/mcp-plan")))
                    (list2 (tool-payload (tool-call 25 "wb_list_pins"))))
               (run-check "wb_pin_item pins and unpins items reflected in wb_list_pins"
                 (and (eq (jget (tool-payload pin-resp) "ok") t)
                      (= (or (jget list1 "count") 0) 1)
                      (string= (or (jget list1 "pins" 0 "kind") "") "note")
                      (string= (or (jget list1 "pins" 0 "target") "") "Projects/mcp-plan")
                      (eq (jget (tool-payload unpin-resp) "removed") t)
                      (= (or (jget list2 "count") -1) 0))))

             ;; ---------------------------------------------------------------
             ;; 3. Live Workbench Tool Tests (All Stateful UI/Buffer/Eval Tools)
             ;; ---------------------------------------------------------------
             (let ((app (make-instance 'wb:workbench-app)))
               (unwind-protect
                    (progn
                      (check-association app)
                      (check-buffer-targets app home)
                      ;; wb_status & wb_select_mode
                      (let ((st (tool-payload (tool-call 30 "wb_status" :app app))))
                        (run-check "wb_status reports mode, layout flags, fonts, counts, and socket_path"
                          (and (stringp (jget st "mode"))
                               (string= (or (jget st "rail_mode") "") "full")
                               (hash-table-p (jget st "fonts"))
                               (integerp (jget st "buffer_count"))
                               (integerp (jget st "pins_count"))
                               (stringp (jget st "socket_path")))))

                      (let* ((sm1 (tool-payload (tool-call 31 "wb_select_mode"
                                                           :args (jobj "mode" "settings") :app app)))
                             (sm2 (tool-payload (tool-call 32 "wb_select_mode"
                                                           :args (jobj "mode" "code") :app app)))
                             (sm-bad (tool-call 33 "wb_select_mode"
                                                :args (jobj "mode" "no-such-mode") :app app)))
                        (run-check "wb_select_mode switches Workbench modes and rejects unknown modes"
                          (and (string= (or (jget sm1 "mode") "") "settings")
                               (string= (or (jget sm2 "mode") "") "code")
                               (eq (wb:workbench-mode app) :code)
                               (eql (jget sm-bad "error" "code") -32602))))

                      (check-note-file-route app)
                      (check-mode-and-font-validation app)
                      (check-native-open app)

                      ;; wb_open_file, wb_list_buffers, wb_read_buffer, wb_edit_buffer, wb_save_buffer
                      (let ((sample-path (namestring (merge-pathnames "sample.lisp" home))))
                        (with-open-file (out sample-path :direction :output :if-exists :supersede
                                                         :external-format :utf-8)
                          (format out "line-one~%line-two~%line-three"))
                        (let* ((op (tool-payload (tool-call 34 "wb_open_file"
                                                            :args (jobj "path" sample-path "line" 2) :app app)))
                               (lb (tool-payload (tool-call 35 "wb_list_buffers" :app app)))
                               (rb-full (tool-payload (tool-call 36 "wb_read_buffer"
                                                                 :args (jobj "name" "sample.lisp") :app app)))
                               (rb-slice (tool-payload (tool-call 37 "wb_read_buffer"
                                                                  :args (jobj "name" "sample.lisp"
                                                                              "start_line" 2 "end_line" 3)
                                                                  :app app))))
                          (run-check "wb_open_file opens file at 1-based line and appears active in wb_list_buffers"
                            (and (eq (jget op "ok") t)
                                 (eql (jget op "line") 2)
                                 (eql (jget op "lines") 3)
                                 (some (lambda (b)
                                         (and (string= (or (jget b "name") "") "sample.lisp")
                                              (eq (jget b "active") t)
                                              (eql (jget b "cursor_line") 2)))
                                       (coerce (jget lb "buffers") 'list))))
                          (run-check "wb_read_buffer reads full text and 1-based line slices"
                            (and (string= (or (jget rb-full "text") "")
                                          (format nil "line-one~%line-two~%line-three"))
                                 (string= (or (jget rb-slice "text") "")
                                          (format nil "line-two~%line-three")))))

                        ;; Line-range edit + explicit wb_save_buffer
                        (let* ((ed1 (tool-payload (tool-call 38 "wb_edit_buffer"
                                                             :args (jobj "name" "sample.lisp"
                                                                         "start_line" 2
                                                                         "end_line" 2
                                                                         "replacement" "line-TWO-edited")
                                                             :app app)))
                               (sv1 (tool-payload (tool-call 39 "wb_save_buffer"
                                                             :args (jobj "name" "sample.lisp")
                                                             :app app)))
                               (disk1 (uiop:read-file-string sample-path :external-format :utf-8))
                               (ed2 (tool-payload (tool-call 40 "wb_edit_buffer"
                                                             :args (jobj "name" "sample.lisp"
                                                                         "text" "replaced-all"
                                                                         "save" t)
                                                             :app app)))
                               (disk2 (uiop:read-file-string sample-path :external-format :utf-8)))
                          (run-check "wb_edit_buffer range edit + wb_save_buffer persists exact lines"
                            (and (eq (jget ed1 "modified") t)
                                 (eq (jget sv1 "ok") t)
                                 (eq (jget sv1 "modified") :false)
                                 (string= disk1 (format nil "line-one~%line-TWO-edited~%line-three"))))
                          (run-check "wb_edit_buffer full replace with save=true writes to disk"
                            (and (eq (jget ed2 "saved") t)
                                 (eq (jget ed2 "modified") :false)
                                 (string= disk2 "replaced-all")))))

                      ;; wb_eval_lisp: sandbox ok, sandbox error + recovery, live ok + output, live error
                      (let* ((ev-sb-ok (tool-payload (tool-call 41 "wb_eval_lisp"
                                                                :args (jobj "code" "(+ 20 22)"
                                                                            "target" "sandbox"
                                                                            "timeout_ms" 10000)
                                                                :app app)))
                             (ev-sb-err (tool-payload (tool-call 42 "wb_eval_lisp"
                                                                 :args (jobj "code" "(error \"sandbox-boom\")"
                                                                             "target" "sandbox"
                                                                             "timeout_ms" 10000)
                                                                 :app app)))
                             (ev-sb-after (tool-payload (tool-call 43 "wb_eval_lisp"
                                                                   :args (jobj "code" "(* 6 7)"
                                                                               "target" "sandbox"
                                                                               "timeout_ms" 10000)
                                                                   :app app)))
                             (ev-live-ok (tool-payload (tool-call 44 "wb_eval_lisp"
                                                                  :args (jobj "code" "(progn (princ \"hello\") (values 7 9))"
                                                                              "target" "live")
                                                                  :app app)))
                             (ev-live-err (tool-payload (tool-call 45 "wb_eval_lisp"
                                                                   :args (jobj "code" "(error \"live-boom\")"
                                                                               "target" "live")
                                                                   :app app))))
                        (run-check "wb_eval_lisp sandbox evaluates forms, reports errors cleanly, and recovers"
                          (and (eq (jget ev-sb-ok "ok") t)
                               (string= (or (jget ev-sb-ok "value") "") "42")
                               (eq (jget ev-sb-err "ok") :false)
                               (search "sandbox-boom" (or (jget ev-sb-err "error") ""))
                               (eq (jget ev-sb-after "ok") t)
                               (string= (or (jget ev-sb-after "value") "") "42")))
                        (run-check "wb_eval_lisp live captures multiple values, stdout, and errors safely"
                          (and (eq (jget ev-live-ok "ok") t)
                               (string= (or (jget ev-live-ok "value") "") "7")
                               (string= (or (jget ev-live-ok "values" 1) "") "9")
                               (string= (or (jget ev-live-ok "output") "") "hello")
                               (eq (jget ev-live-err "ok") :false)
                               (search "live-boom" (or (jget ev-live-err "error") "")))))

                      ;; wb_set_fonts
                      (let* ((f1 (tool-payload (tool-call 46 "wb_set_fonts"
                                                          :args (jobj "scale_all" 16) :app app)))
                             (f2 (tool-payload (tool-call 47 "wb_set_fonts"
                                                          :args (jobj "ui" 14 "code" 18 "terminal" 12) :app app)))
                             (f3 (tool-payload (tool-call 48 "wb_set_fonts"
                                                          :args (jobj "scale_all" 13) :app app))))
                        (run-check "wb_set_fonts scales all fonts and applies per-element overrides"
                          (and (eql (jget f1 "fonts" "ui") 16)
                               (eql (jget f1 "fonts" "code") 16)
                               (eql (jget f1 "fonts" "lisp_shell") 16)
                               (eql (jget f2 "fonts" "ui") 14)
                               (eql (jget f2 "fonts" "code") 18)
                               (eql (jget f2 "fonts" "terminal") 12)
                               (eql (jget f3 "fonts" "ui") 13)
                               (eql (jget f3 "fonts" "code") 13))))

                      ;; wb_layout
                      (let* ((l1 (tool-payload (tool-call 49 "wb_layout"
                                                          :args (jobj "rail_mode" "slim"
                                                                      "drawer_open" :false
                                                                      "notes_sidebar_open" :false)
                                                          :app app)))
                             (l2 (tool-payload (tool-call 50 "wb_layout"
                                                          :args (jobj "zen_mode" t)
                                                          :app app)))
                             (l3 (tool-payload (tool-call 51 "wb_layout"
                                                          :args (jobj "zen_mode" :false
                                                                      "rail_mode" "full"
                                                                      "drawer_open" t
                                                                      "notes_sidebar_open" t)
                                                          :app app))))
                        (run-check "wb_layout reads and updates rail_mode, drawer_open, notes_sidebar_open, and zen_mode"
                          (and (string= (or (jget l1 "rail_mode") "") "slim")
                               (eq (jget l1 "drawer_open") :false)
                               (eq (jget l1 "notes_sidebar_open") :false)
                               (eq (jget l2 "zen_mode") t)
                               (string= (or (jget l2 "rail_mode") "") "hidden")
                               (eq (jget l3 "zen_mode") :false)
                               (string= (or (jget l3 "rail_mode") "") "full")
                               (eq (jget l3 "drawer_open") t))))

                      ;; wb_read_terminal (no active tab returns clean inactive metadata)
                      (let ((rt (tool-payload (tool-call 52 "wb_read_terminal"
                                                         :args (jobj "kind" "lisp-shell") :app app))))
                        (run-check "wb_read_terminal returns structured inactive metadata when no PTY tab is open"
                          (and (eq (jget rt "active") :false)
                               (string= (or (jget rt "kind") "") "lisp-shell")
                               (eql (jget rt "cols") 0)
                               (eql (jget rt "rows") 0)
                               (integerp (jget rt "font_size")))))

                      ;; Extension tool registration via register-workbench-mcp-tool
                      (wb:register-workbench-mcp-tool
                       "wb_test_echo"
                       "Test extension tool"
                       (wb::%wb-schema-obj (jobj "msg" (jobj "type" "string")))
                       (lambda (resolved-app args)
                         (jobj "echo" (gethash "msg" args)
                               "has_app" (wb::%wb-jbool resolved-app))))
                      (unwind-protect
                           (let* ((ext-resp (tool-payload (tool-call 53 "wb_test_echo"
                                                                     :args (jobj "msg" "ping-ext") :app app))))
                             (run-check "register-workbench-mcp-tool adds callable extension tool"
                               (and (string= (or (jget ext-resp "echo") "") "ping-ext")
                                    (eq (jget ext-resp "has_app") t))))
                        (setf wb::*%wb-extra-mcp-tools*
                              (remove "wb_test_echo" wb::*%wb-extra-mcp-tools* :key #'car :test #'string=)))

                      ;; ------------------------------------------------------
                      ;; 4. Real Unix Domain Socket Server Roundtrip
                      ;; ------------------------------------------------------
                      (let ((sock-path (namestring (merge-pathnames "wb-mcp.sock" home))))
                        (wb:start-workbench-mcp-server :socket-path sock-path :app app)
                        (unwind-protect
                             (progn
                               (run-check "start-workbench-mcp-server binds socket and reports running"
                                 (and (wb:workbench-mcp-running-p)
                                      (probe-file sock-path)))
                               (let ((client (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
                                 (unwind-protect
                                      (progn
                                        (sb-bsd-sockets:socket-connect client sock-path)
                                        (send-socket-line
                                         client
                                         (wb::%wb-json-encode
                                          (jobj "jsonrpc" "2.0" "id" 101 "method" "initialize"
                                                "params" (jobj "protocolVersion" "2025-06-18"))))
                                        (let ((init-resp (json:parse-json (recv-socket-line client))))
                                          (run-check "Unix socket roundtrip: initialize succeeds"
                                            (and (eql (jget init-resp "id") 101)
                                                 (string= (or (jget init-resp "result" "serverInfo" "name") "")
                                                          "generix-workbench"))))
                                        ;; Send notification (must not produce a response) then tools/call wb_status
                                        (send-socket-line
                                         client
                                         (wb::%wb-json-encode
                                          (jobj "jsonrpc" "2.0" "method" "notifications/initialized")))
                                        (send-socket-line
                                         client
                                         (wb::%wb-json-encode
                                          (jobj "jsonrpc" "2.0" "id" 102 "method" "tools/call"
                                                "params" (jobj "name" "wb_status" "arguments" (jobj)))))
                                        (let* ((st-resp (json:parse-json (recv-socket-line client)))
                                               (st-body (tool-payload st-resp)))
                                          (run-check "Unix socket roundtrip: notifications/initialized + wb_status"
                                            (and (eql (jget st-resp "id") 102)
                                                 (eq (jget st-resp "result" "isError") :false)
                                                 (string= (or (jget st-body "mode") "") "code")
                                                 (= (sb-posix:getpid) (jget st-body "server_pid"))
                                                 (string= (or (jget st-body "socket_path") "") sock-path)))))
                                   (ignore-errors (sb-bsd-sockets:socket-close client)))))
                          (wb:stop-workbench-mcp-server))
                        (run-check "stop-workbench-mcp-server stops cleanly and unlinks socket"
                          (and (not (wb:workbench-mcp-running-p))
                               (not (probe-file sock-path))))))
                 (ignore-errors (wb:workbench-reset-settings app))
                 (ignore-errors (generix.windows:app-window-closing app nil)))))
        ;; Restore global state cleanly.
        (ignore-errors (wb:stop-workbench-mcp-server))
        (ignore-errors (wb::%wb-close-sandbox-evaluator))
        (clrhash wb::*live-workbenches*)
        (maphash (lambda (k v) (setf (gethash k wb::*live-workbenches*) v)) saved-live)))))
