;;;; Standalone MicroBench MCP. Reuse lisp/json.lisp without loading the
;;;; desktop's lisp/package.lisp or any of generix/base.
(unless (find-package :generix.json)
  (defpackage #:generix.json
    (:use #:cl)
    (:export #:parse-json #:json-field #:json-records
             #:encode-json #:json-object #:json-array #:json-bool #:json-truthy-p)))

(in-package #:generix.microbench)

;;; JSON objects use the same conventions as GENERIX.JSON:PARSE-JSON.
(defun %jobj (&rest pairs)
  (let ((object (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr do (setf (gethash k object) v))
    object))

(defun %jbool (value) (if value t :false))

(defun %json-encode (value)
  (with-output-to-string (out)
    (labels ((emit (v)
               (etypecase v
                 (null (write-string "null" out))
                 ((eql t) (write-string "true" out))
                 ((eql :false) (write-string "false" out))
                 (integer (format out "~D" v))
                 (string
                  (write-char #\" out)
                  (loop for c across v do
                    (case c
                      (#\" (write-string "\\\"" out))
                      (#\\ (write-string "\\\\" out))
                      (#\Newline (write-string "\\n" out))
                      (#\Return (write-string "\\r" out))
                      (#\Tab (write-string "\\t" out))
                      (t (if (< (char-code c) 32)
                             (format out "\\u~4,'0X" (char-code c))
                             (write-char c out)))))
                  (write-char #\" out))
                 (hash-table
                  (write-char #\{ out)
                  (loop for k being the hash-keys of v using (hash-value x)
                        for i from 0 do
                          (unless (zerop i) (write-char #\, out))
                          (emit k) (write-char #\: out) (emit x))
                  (write-char #\} out))
                 (vector
                  (write-char #\[ out)
                  (loop for x across v for i from 0 do
                    (unless (zerop i) (write-char #\, out))
                    (emit x))
                  (write-char #\] out)))))
      (emit value))))

;;; The published schema also drives validation. No client string is interned.
(defparameter *mb-fields*
  (let ((nonempty (%jobj "type" "string" "minLength" 1))
        (text (%jobj "type" "string"))
        (bool (%jobj "type" "boolean")))
    (%jobj
     "board" (%jobj "type" "string" "minLength" 1
                    "description" "Stable board_id, by-id path, alias or device from mb_list_boards.")
     "lease_id" (%jobj "type" "string" "minLength" 1
                       "description" "Private lock token. Board calls default to this connection's lease.")
     "holder" nonempty "scope" text
     "ttl_seconds" (%jobj "type" "integer" "minimum" 5 "default" 300)
     "include_ignored" bool "alias" text "ignored" bool
     "baud" (%jobj "type" "integer" "enum" #(9600 19200 38400 57600 115200 230400 460800
                                             500000 576000 921600 1000000 1152000 1500000 2000000))
     "limit" (%jobj "type" "integer" "minimum" 1 "maximum" 4000 "default" 100)
     "filter" (%jobj "type" "string" "description" "Case-insensitive substring in the ANSI-stripped log.")
     "level" (%jobj "type" "string" "enum" #("all" "error" "warn" "info" "debug" "verbose" "raw"))
     "timeout_ms" (%jobj "type" "integer" "minimum" 0 "maximum" 60000)
     "text" text
     "line_ending" (%jobj "type" "string" "enum" #("none" "lf" "cr" "crlf") "default" "crlf")
     "backend" (%jobj "type" "string" "minLength" 1
                      "description" "Registered backend name. Omit to detect from project_dir.")
     "project_dir" nonempty "env" nonempty "partition" nonempty
     "path" (%jobj "type" "string" "minLength" 1 "description" "Path within the target filesystem.")
     "encoding" (%jobj "type" "string" "enum" #("utf-8" "hex") "default" "utf-8")
     "content" text "form" nonempty)))

(defun %mb-tool (name description required &rest optional)
  (let ((props (%jobj)))
    (dolist (field (append required optional))
      (setf (gethash field props) (or (gethash field *mb-fields*) (error "Unknown field ~A" field))))
    (%jobj "name" name "description" description
           "inputSchema" (%jobj "type" "object" "properties" props
                                "required" (coerce required 'vector) "additionalProperties" :false))))

(defparameter *mb-tools*
  (vector
   (%mb-tool "mb_list_boards" "Discover serial boards and lock holders without opening ports."
             nil "include_ignored")
   (%mb-tool "mb_alias_board" "Set a locked board's alias. An empty string clears it."
             '("board" "alias") "lease_id")
   (%mb-tool "mb_ignore_board" "Hide or unhide a locked board. Ignored boards refuse hardware access."
             '("board" "ignored") "lease_id")
   (%mb-tool "mb_lock_board" "Reserve a board on this host. Keep the returned lease_id private. Expires on TTL or disconnect."
             '("board" "holder") "scope" "ttl_seconds")
   (%mb-tool "mb_renew_lock" "Extend an active board lease from now." '("lease_id") "ttl_seconds")
   (%mb-tool "mb_unlock_board" "Release a board lease by its private ID." '("lease_id"))
   (%mb-tool "mb_list_locks" "List live board leases without revealing private IDs." nil)
   (%mb-tool "mb_serial_read" "Read recent matching lines. Wait up to timeout_ms for input. Takes a temporary lease if free. Lock first for ongoing capture."
             '("board") "lease_id" "baud" "limit" "filter" "level" "timeout_ms")
   (%mb-tool "mb_serial_write" "Send UTF-8 text to a locked board."
             '("board" "text") "lease_id" "baud" "line_ending")
   (%mb-tool "mb_reset_board" "Pulse the locked board's reset line." '("board") "lease_id")
   (%mb-tool "mb_enter_bootloader" "Pulse DTR/RTS on a locked board to enter the bootloader."
             '("board") "lease_id")
   (%mb-tool "mb_build" "Build a trusted local firmware project without opening a board."
             '("project_dir") "backend" "env")
   (%mb-tool "mb_flash" "Flash a trusted project to a locked board, yielding the serial monitor."
             '("board") "lease_id" "backend" "project_dir" "env")
   (%mb-tool "mb_erase" "Erase flash on a locked board." '("board") "lease_id" "backend" "project_dir")
   (%mb-tool "mb_partitions" "List partitions for a local project_dir or a locked board."
             nil "project_dir" "env" "backend" "board" "lease_id")
   (%mb-tool "mb_fs_list" "List files for a local project_dir or a locked board."
             nil "project_dir" "env" "backend" "board" "lease_id" "partition")
   (%mb-tool "mb_fs_read" "Read a file from a local project_dir or a locked board. Use hex for binary files."
             '("path") "project_dir" "env" "backend" "board" "lease_id" "partition" "encoding")
   (%mb-tool "mb_fs_write" "Write UTF-8 or hex content through the locked board's filesystem backend."
             '("board" "path" "content") "lease_id" "project_dir" "env" "backend" "partition" "encoding")
   (%mb-tool "mb_ulisp_eval" "Send an S-expression to uLisp on a locked board and wait for its prompt (default 3000 ms)."
             '("board" "form") "lease_id" "baud" "backend" "timeout_ms")))

(define-condition mb-invalid-params (simple-error) ())

(defun %invalid-params (message &rest args)
  (error 'mb-invalid-params :format-control message :format-arguments args))

(defun %validate-mb-call (name args)
  (unless (and (stringp name) (hash-table-p args))
    (%invalid-params "Expected tool name and arguments object"))
  (let* ((tool (find name *mb-tools* :key (lambda (v) (gethash "name" v)) :test #'equal))
         (schema (and tool (gethash "inputSchema" tool))))
    (unless schema (%invalid-params "Unknown tool ~A" name))
    (loop for key across (gethash "required" schema)
          unless (nth-value 1 (gethash key args)) do (%invalid-params "Missing ~A" key))
    (loop for key being the hash-keys of args using (hash-value value)
          for spec = (gethash key (gethash "properties" schema)) do
      (unless spec (%invalid-params "Unknown argument ~A" key))
      (let ((type (gethash "type" spec)) (choices (gethash "enum" spec)))
        (unless (and (cond ((equal type "string")
                            (and (stringp value) (>= (length value) (gethash "minLength" spec 0))
                                 (or (member key '("text" "content") :test #'equal)
                                     (not (find #\Nul value)))))
                           ((equal type "integer")
                            (and (integerp value)
                                 (<= (gethash "minimum" spec value) value (gethash "maximum" spec value))))
                           ((equal type "boolean") (member value '(t :false))))
                     (or (null choices) (find value choices :test #'equal)))
          (%invalid-params "Invalid ~A for ~A" type key))))
    (unless (or (gethash "board" args) (gethash "project_dir" args)
                (not (member name '("mb_partitions" "mb_fs_list" "mb_fs_read") :test #'equal)))
      (%invalid-params "Supply board or project_dir"))
    (when (and (gethash "lease_id" args) (not (gethash "board" args))
               (gethash "project_dir" args))
      (%invalid-params "lease_id requires board"))
    (when (member ".." (uiop:split-string (gethash "path" args "") :separator "/") :test #'equal)
      (%invalid-params "Path cannot contain .."))
    (when (and (gethash "content" args) (equal "hex" (gethash "encoding" args)))
      (let ((content (gethash "content" args)))
        (unless (and (evenp (length content)) (every #'%hex-char-p content))
          (%invalid-params "Expected pairs of hex digits"))))))

;;; Each stdio connection owns its own tokens. PID and holder are display
;;; information only. An explicit token always takes precedence, even if wrong.
(defstruct (microbench-mcp-server (:constructor %make-mcp-server))
  (owned (make-hash-table :test 'equal))
  (monitors (make-hash-table :test 'equal)))

(defun make-microbench-mcp-server ()
  "Create the lease and serial monitor state for one MicroBench MCP client."
  (%make-mcp-server))

(defun %lock-info (lease &optional private)
  (when lease
    (let ((info (%jobj "board_id" (lease-board-id lease) "holder" (lease-holder lease)
                       "scope" (lease-scope lease) "pid" (lease-pid lease)
                       "mode" (string-downcase (lease-mode lease))
                       ;; JSON timestamps are Unix seconds.
                       "acquired_at" (- (lease-acquired-at lease) 2208988800)
                       "expires_at" (- (lease-expires-at lease) 2208988800)
                       "remaining_seconds" (max 0 (- (lease-expires-at lease) (get-universal-time))))))
      (when private (setf (gethash "lease_id" info) (lease-id lease)))
      info)))

(defun %board-info (board)
  (let* ((id (board-id board))
         (lease (%active-lease (%lock-file-path id))))
    (%jobj "board_id" id "by_id" (board-by-id-path board) "device" (board-device-path board)
           "alias" (board-alias board) "family" (board-chip-family board)
           "vid" (board-vid board) "pid" (board-pid board)
           "online" (%jbool (board-online-p board)) "ignored" (%jbool (board-ignored-p board))
           "locked" (%jbool lease) "lock" (%lock-info lease))))

(defun %close-monitor (server id)
  (let* ((monitors (microbench-mcp-server-monitors server))
         (session (gethash id monitors)))
    (when session
      (session-disconnect session)
      (unregister-active-session session)
      (remhash id monitors))))

(defun %forget-lease (server id)
  (%close-monitor server id)
  (remhash id (microbench-mcp-server-owned server)))

(defun close-microbench-mcp-server (server)
  "Close only SERVER's own monitors and release its remaining leases."
  (maphash (lambda (id token)
             (%forget-lease server id)
             (ignore-errors (release-board-lock token)))
           (microbench-mcp-server-owned server)))

(defun %reserve-board (id holder scope ttl)
  (multiple-value-bind (lease busy)
      (acquire-board-lock id :holder holder :scope scope :ttl-seconds ttl)
    (cond ((null lease)
           (error "Board ~A is busy~@[ (locked by ~A)~]" id (and busy (lease-holder busy))))
          ((not (equal id (lease-board-id lease)))
           (release-board-lock (lease-id lease))
           (error "Ambiguous board ID ~A" id))
          (t lease))))

(defun %call-with-board-access (server board args read-only-p fn)
  ;; A free serial read gets a short, non-stealing lease. Every other board
  ;; operation requires an existing lease. Hold the core guard from the final
  ;; ownership check through port cleanup, even when a flash outlasts its TTL.
  (let* ((id (board-id board))
         (own (gethash id (microbench-mcp-server-owned server)))
         (requested (gethash "lease_id" args))
         (temporary (when (and read-only-p (not requested) (not own))
                      (%reserve-board id "generix-microbench" "serial read" 65)))
         (token (or requested own (and temporary (lease-id temporary))))
         (path (%lock-file-path id)))
    (unwind-protect
         (%call-with-live-lease
          id token
          (lambda ()
            (unwind-protect (funcall fn)
              ;; Borrowed tokens and operations that outlive their TTL
              ;; must leave no persistent monitor behind.
              (cond ((not (equal own token)) (%close-monitor server id))
                    ((not (%owns-board-p (%read-lease-file path) id token))
                     (%forget-lease server id))))))
      (when temporary (release-board-lock token)))))

(defun %set-alias (board alias)
  (let ((id (board-id board)))
    (cond ((zerop (length alias)) (remove-board-alias id) (setf alias nil))
          (t
           ;; SET-BOARD-ALIAS silently removes the same alias from other
           ;; boards. Do not allow an edit to mutate someone else's board.
           (when (or (some (lambda (entry)
                             (and (not (equal (car entry) id)) (string-equal alias (cdr entry))))
                           (getf (load-microbench-config) :aliases))
                     (find alias (discover-boards :include-ignored t) :key #'board-id :test #'string-equal)
                     (let ((other (find-board alias))) (and other (not (equal (board-id other) id)))))
             (error "Alias already in use: ~A" alias))
           (set-board-alias id alias)))
    (%jobj "board_id" id "alias" alias)))

(defun %monitor (server board baud)
  (let* ((id (board-id board))
         (monitors (microbench-mcp-server-monitors server))
         (session (or (find-active-session id)
                      (setf (gethash id monitors)
                            (make-serial-session id :device-path (board-by-id-path board)
                                                   :baud (or baud 115200) :auto-reconnect-p nil)))))
    (when (eq :yielded (session-state session))
      (error "Monitor for ~A is yielded" id))
    (unless (session-connect session) (error "Cannot open serial port for ~A" id))
    (when (and baud (/= baud (session-baud session)))
      (unless (session-set-baud session baud) (error "Cannot set baud rate on ~A" id)))
    session))

(defun %poll-monitors (server)
  ;; Called only on the dispatch thread. Never drain a port during another
  ;; operation, or after the lease was released, expired or replaced.
  (maphash
   (lambda (id token)
     (let ((path (%lock-file-path id)))
       (%with-lease-guard (path nil)
         (let ((session (gethash id (microbench-mcp-server-monitors server))))
           (cond ((not (%owns-board-p (%read-lease-file path) id token))
                  (%forget-lease server id))
                 (session (session-poll session)))))))
   (microbench-mcp-server-owned server)))

(defun %line-info (line)
  (%jobj "seq" (serial-line-seq line) "timestamp_ms" (serial-line-timestamp-ms line)
         "text" (serial-line-text line) "level" (string-downcase (serial-line-level line))
         "tag" (serial-line-tag line)))

(defun %serial-read (session args)
  (let ((wait (gethash "timeout_ms" args 100))
        (level (find (gethash "level" args "all") '(:all :error :warn :info :debug :verbose :raw)
                     :test #'string-equal)))
    (flet ((matching-lines ()
             (session-lines session :limit (gethash "limit" args 100)
                                    :level level :filter (gethash "filter" args))))
      (session-poll session)
      (let ((lines (matching-lines)))
        (when (and (null lines) (plusp wait) (>= (session-fd session) 0))
          (poll-fds (list (session-fd session)) wait)
          (session-poll session)
          (setf lines (matching-lines)))
        (%jobj "board_id" (session-board-id session) "lines" (map 'vector #'%line-info lines)
               "count" (length lines))))))

(defun %send-text (session text ending)
  (let* ((count (session-send-string session text :line-ending ending))
         (expected (+ (length (sb-ext:string-to-octets text :external-format :utf-8))
                      (ecase ending (:none 0) ((:cr :lf) 1) (:crlf 2)))))
    (unless (= count expected) (error "Serial write incomplete (~D of ~D bytes)" count expected))
    count))

(defun %ulisp-prompt-line-p (text)
  (let ((s (string-trim '(#\Space #\Return #\Tab) text)))
    (and (plusp (length s)) (char= #\> (char s (1- (length s))))
         (every #'digit-char-p (subseq s 0 (1- (length s)))))))

(defun %serial-ulisp-eval (session form timeout)
  ;; Core-only fallback. FORM stays text, never input to the host Lisp reader.
  (session-poll session)
  (when (%ulisp-prompt-line-p (%session-partial session))
    (setf (%session-partial session) ""))
  (%send-text session form :lf)
  (let ((deadline (+ (monotonic-ms) timeout))
        (out (make-string-output-stream)))
    (loop
      (let ((left (- deadline (monotonic-ms))))
        (when (minusp left) (error "Timed out waiting for uLisp prompt"))
        (poll-fds (list (session-fd session)) left))
      (dolist (line (session-poll session))
        (let ((text (serial-line-text line)))
          (when (%ulisp-prompt-line-p text)
            (return-from %serial-ulisp-eval
              (values (string-trim '(#\Space #\Tab #\Return #\Newline) (get-output-stream-string out)) t)))
          (write-line text out)))
      (when (%ulisp-prompt-line-p (%session-partial session))
        (return (values (string-trim '(#\Space #\Tab #\Return #\Newline) (get-output-stream-string out)) t)))
      (when (or (minusp (session-fd session)) (>= (monotonic-ms) deadline))
        (error "No uLisp prompt received")))))

;;; CLOS backends. Only a port resolved by discovery can reach a toolchain.
(defun %named-backend (name)
  (or (find name (list-backends) :key #'backend-name :test #'string-equal)
      (error "Unknown MicroBench backend ~A" name)))

(defun %serial-tool (server name board args)
  (let* ((id (board-id board))
         (backend (when (equal name "mb_ulisp_eval")
                    (if (gethash "backend" args)
                        (%named-backend (gethash "backend" args))
                        (find-if #'backend-ulisp-p (list-backends)))))
         (session (%monitor server board (gethash "baud" args))))
    (cond
      ((equal name "mb_serial_read") (%serial-read session args))
      ((equal name "mb_serial_write")
       (let ((ending (find (gethash "line_ending" args "crlf") '(:none :lf :cr :crlf)
                           :test #'string-equal)))
         (%jobj "board_id" id "bytes_written" (%send-text session (gethash "text" args) ending))))
      ((equal name "mb_ulisp_eval")
       (let ((form (gethash "form" args))
             (timeout (gethash "timeout_ms" args 3000)))
         (multiple-value-bind (output ok)
             (if backend
                 (backend-ulisp-eval backend session form :timeout-ms timeout)
                 (%serial-ulisp-eval session form timeout))
           (unless ok (error "uLisp evaluation failed: ~A" output))
           (%jobj "board_id" id "output" output))))
      (t
       (unless (cond ((equal name "mb_reset_board") (session-reset session))
                     ((equal name "mb_enter_bootloader") (session-enter-bootloader session)))
         (error "Modem control failed for ~A" id))
       (%jobj "board_id" id "ok" t)))))

(defun %job-info (job)
  (values (%jobj "job_id" (job-id job) "kind" (string-downcase (job-kind job))
                 "board_id" (job-board-id job) "project_dir" (job-project-dir job)
                 "status" (string-downcase (job-status job)) "exit_code" (job-exit-code job)
                 "summary" (job-summary job) "output_lines" (coerce (job-output-lines job) 'vector))
          (or (member (job-status job) '(:failed :error :cancelled))
              (and (job-exit-code job) (not (zerop (job-exit-code job)))))))

(defun %partition-info (entry)
  (%jobj "name" (partition-name entry) "type" (partition-type entry)
         "subtype" (partition-subtype entry) "offset" (partition-offset entry)
         "size" (partition-size entry) "flags" (partition-flags entry)))

(defun %fs-info (entry)
  (%jobj "path" (fs-entry-path entry) "size" (fs-entry-size entry)
         "kind" (string-downcase (fs-entry-kind entry)) "partition" (fs-entry-partition entry)
         "fs_type" (string-downcase (fs-entry-fs-type entry))))

(defun %file-octets (content encoding)
  (if (equal encoding "hex")
      (let ((bytes (make-array (/ (length content) 2) :element-type '(unsigned-byte 8))))
        (loop for i below (length bytes) for start from 0 by 2 do
          (setf (aref bytes i) (parse-integer content :start start :end (+ start 2) :radix 16)))
        bytes)
      (sb-ext:string-to-octets content :external-format :utf-8)))

(defun %invoke-backend (backend dir name board args)
  (let* ((env (gethash "env" args))
         (port (and board (board-by-id-path board)))
         (options (list :board board :port port :project-dir dir :env env))
         (fs-options (list* :partition (gethash "partition" args) options))
         (path (gethash "path" args))
         (encoding (gethash "encoding" args "utf-8")))
    (cond
      ((equal name "mb_build") (%job-info (backend-build backend dir :env env)))
      ((equal name "mb_flash")
       (%job-info (backend-flash backend dir :env env :board board :port port)))
      ((equal name "mb_erase") (%job-info (backend-erase backend :board board :port port)))
      ((equal name "mb_partitions")
       (%jobj "partitions" (map 'vector #'%partition-info (apply #'backend-partitions backend options))))
      ((equal name "mb_fs_list")
       (%jobj "entries" (map 'vector #'%fs-info (apply #'backend-fs-list backend fs-options))))
      ((equal name "mb_fs_read")
       (let ((bytes (apply #'backend-fs-read backend path fs-options)))
         (%jobj "path" path "size" (length bytes) "encoding" encoding
                "content" (if (equal encoding "hex")
                              (with-output-to-string (out)
                                (loop for byte across bytes do (format out "~2,'0X" byte)))
                              (sb-ext:octets-to-string bytes :external-format :utf-8)))))
      ((equal name "mb_fs_write")
       (let* ((bytes (%file-octets (gethash "content" args) encoding))
              (result (apply #'backend-fs-write backend path bytes fs-options)))
         (cond ((bench-job-p result) (%job-info result))
               ((null result) (error "Filesystem write failed"))
               (t (%jobj "path" path "bytes_written" (length bytes))))))
      (t (error "No backend handler for ~A" name)))))

(defun %backend-tool (name board args)
  ;; Resolve the toolchain before disturbing a live monitor. For project-only
  ;; calls no board, port or monitor is involved.
  (let* ((id (and board (board-id board)))
         (dir (or (gethash "project_dir" args) (and id (board-project-dir id))))
         (backend (or (and (gethash "backend" args) (%named-backend (gethash "backend" args)))
                      (detect-project-backend dir)
                      (error "No matching backend. Specify backend or install generix/microbench-backends.")))
         (yielded nil))
    (when (and (equal name "mb_flash") (not dir))
      (error "Supply project_dir or configure a project for this board"))
    ;; Do not acquire a second lease. Only reclaim sessions we yielded.
    (unwind-protect
         (progn
           (when id
             (dolist (session (list-active-sessions))
               (when (and (equal id (session-board-id session))
                          (eq :connected (session-state session)))
                 (session-yield session name)
                 (push session yielded))))
           (%invoke-backend backend dir name board args))
      (when (and yielded (not (%lease-stale-p (%read-lease-file (%lock-file-path id)))))
        (dolist (session yielded)
          (when (eq :yielded (session-state session))
            (ignore-errors (session-reclaim session))))))))

(defun %board-tool (server name board args)
  (let ((id (board-id board)))
    (cond
      ((member name '("mb_alias_board" "mb_ignore_board") :test #'equal)
       (%with-lease-guard ((microbench-config-path) (error "Board configuration busy"))
         (if (equal name "mb_alias_board")
             (%set-alias board (gethash "alias" args))
             (let ((ignore (eq t (gethash "ignored" args))))
               (when ignore (%close-monitor server id))
               (set-board-ignored id ignore)
               (%jobj "board_id" id "ignored" (%jbool ignore))))))
      ((board-ignored-p board) (error "Board ~A is ignored" id))
      ((not (board-online-p board)) (error "Board ~A is offline" id))
      ((member name '("mb_serial_read" "mb_serial_write" "mb_ulisp_eval"
                      "mb_reset_board" "mb_enter_bootloader") :test #'equal)
       (%serial-tool server name board args))
      (t (%backend-tool name board args)))))

(defun %run-mb-tool (server name args)
  (let ((token (gethash "lease_id" args))
        (ttl (gethash "ttl_seconds" args 300))
        (owned (microbench-mcp-server-owned server)))
    (cond
      ((equal name "mb_list_boards")
       (%jobj "boards" (map 'vector #'%board-info
                            (discover-boards :include-ignored (eq t (gethash "include_ignored" args))))))
      ((equal name "mb_list_locks") (%jobj "locks" (map 'vector #'%lock-info (list-board-locks))))
      ((equal name "mb_renew_lock")
       (%lock-info (or (renew-board-lock token :ttl-seconds ttl)
                       (error "No matching active lease or board busy")) t))
      ((equal name "mb_unlock_board")
       (let* ((lease (or (find token (list-board-locks) :key #'lease-id :test #'equal)
                         (error "No matching active lease")))
              (id (lease-board-id lease)))
         (when (equal token (gethash id owned)) (%close-monitor server id))
         (unless (release-board-lock token) (error "Lease no longer active or board busy"))
         (when (equal token (gethash id owned)) (remhash id owned))
         (%jobj "board_id" id "released" t)))
      ((gethash "board" args)
       (let* ((key (gethash "board" args))
              (board (or (find-board key) (error 'board-not-found-error :board-id key)))
              (id (board-id board)))
         (if (equal name "mb_lock_board")
             (let ((lease (%reserve-board id (gethash "holder" args) (gethash "scope" args "") ttl)))
               (setf (gethash id owned) (lease-id lease))
               (%lock-info lease t))
             (%call-with-board-access server board args (equal name "mb_serial_read")
                                      (lambda () (%board-tool server name board args))))))
      (t (%backend-tool name nil args)))))

;;; JSON-RPC 2.0 and MCP
(defun %rpc-error (id code message)
  (%jobj "jsonrpc" "2.0" "id" id "error" (%jobj "code" code "message" message)))

(defun %tool-result (payload &optional failed)
  (%jobj "content" (vector (%jobj "type" "text" "text" (%json-encode payload)))
         "structuredContent" payload "isError" (%jbool failed)))

(defun %call-mb-tool (server params)
  (let ((name (gethash "name" params))
        (args (gethash "arguments" params (%jobj))))
    (%validate-mb-call name args)
    (handler-case
        (progn
          (%poll-monitors server)
          (multiple-value-call #'%tool-result (%run-mb-tool server name args)))
      (mb-invalid-params (e) (error e))
      ;; The core condition's printed representation includes a private token.
      (board-locked-error (e)
        (%tool-result
         (%jobj "error" (format nil "Active lock required for ~A. Use mb_lock_board or supply its lease_id when idle."
                                (board-locked-error-board-id e))) t))
      (error (e) (%tool-result (%jobj "error" (princ-to-string e)) t)))))

(defun dispatch-mcp-request (server request)
  "Handle a parsed MicroBench JSON-RPC request. Notifications produce no response."
  (unless (hash-table-p request)
    (return-from dispatch-mcp-request (%rpc-error nil -32600 "Invalid request")))
  (multiple-value-bind (id has-id) (gethash "id" request)
    (let ((method (gethash "method" request))
          (params (gethash "params" request (%jobj))))
      (unless (and (equal "2.0" (gethash "jsonrpc" request)) (stringp method)
                   (or (null id) (integerp id) (stringp id)))
        (return-from dispatch-mcp-request (%rpc-error nil -32600 "Invalid request")))
      ;; In particular, never perform a destructive tools/call notification.
      (when has-id
        (handler-case
            (progn
              (unless (hash-table-p params) (%invalid-params "Expected params object"))
              (%jobj "jsonrpc" "2.0" "id" id "result"
                     (cond
                       ((equal method "initialize")
                        (%jobj "protocolVersion" "2025-06-18"
                               "serverInfo" (%jobj "name" "generix-microbench" "version" "0.1.0")
                               "capabilities" (%jobj "tools" (%jobj "listChanged" :false))))
                       ((equal method "ping") (%jobj))
                       ((equal method "tools/list") (%jobj "tools" *mb-tools*))
                       ((equal method "tools/call") (%call-mb-tool server params))
                       (t (return-from dispatch-mcp-request
                            (%rpc-error id -32601 "Method not found"))))))
          (mb-invalid-params (e) (%rpc-error id -32602 (princ-to-string e)))
          (error (e) (%rpc-error id -32603 (princ-to-string e))))))))
