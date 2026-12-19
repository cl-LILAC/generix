;;;; Real stdio clients, a private by-id tree backed by PTYs and in-process
;;;; recording backends. No USB enumeration, toolchain or desktop required.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/microbench-mcp")

(defpackage #:generix.microbench-mcp-tests
  (:use #:cl #:generix.microbench)
  (:import-from #:generix.json #:parse-json)
  (:import-from #:generix.microbench #:%jobj #:%json-encode))
(in-package #:generix.microbench-mcp-tests)

(defvar *checks* 0)
(defvar *root*)
(defvar *serial* 0)
(defparameter *board* "usb-Espressif_TEST:01-if00")
(defparameter *other* "usb-CP2102_TEST02-if00")
(defparameter *launcher* (namestring (truename "scripts/generix-microbench-mcp")))

(defun check (label value)
  (unless value (error "Failed: ~A" label))
  (incf *checks*)
  (format t "  [PASS] ~A~%" label))

(defun field (object &rest keys)
  (dolist (key keys object)
    (setf object (if (integerp key) (aref object key) (gethash key object)))))

(defun fake-board (id device vid pid)
  (let* ((link (merge-pathnames id *serial-by-id-dir*))
         (sys (merge-pathnames (format nil "~A/device/" (file-namestring device)) *sys-tty-dir*)))
    (ensure-directories-exist link)
    (sb-posix:symlink device link)
    (ensure-directories-exist sys)
    (dolist (item (list (cons "idVendor" vid) (cons "idProduct" pid)))
      (with-open-file (out (merge-pathnames (car item) sys) :direction :output)
        (write-line (cdr item) out)))))

(defun launch ()
  (sb-ext:run-program
   *launcher* nil :wait nil :input :stream :output :stream :error *error-output*
   :external-format :utf-8 :directory *root*
   :environment
   (list (format nil "PATH=~A" (uiop:getenv "PATH")) "LANG=C.UTF-8"
         (format nil "HOME=~A" *root*)
         (format nil "XDG_CACHE_HOME=~A" (or (uiop:getenvp "XDG_CACHE_HOME") *root*))
         (format nil "XDG_CONFIG_HOME=~Aconfig" *root*)
         (format nil "XDG_STATE_HOME=~Astate" *root*)
         (format nil "GENERIX_MICROBENCH_BY_ID_DIR=~A" *serial-by-id-dir*)
         (format nil "GENERIX_MICROBENCH_SYS_TTY_DIR=~A" *sys-tty-dir*))))

(defun shutdown (client)
  (unwind-protect
       (sb-ext:with-timeout 5
         (close (sb-ext:process-input client))
         (sb-ext:process-wait client)
         (check "EOF exits cleanly with no stray stdout"
                (and (eql 0 (sb-ext:process-exit-code client))
                     (null (read-line (sb-ext:process-output client) nil nil)))))
    (when (sb-ext:process-alive-p client) (sb-ext:process-kill client 9))
    (sb-ext:process-close client)))

(defun send-frame (client request)
  (let ((in (sb-ext:process-input client)))
    (write-line (if (stringp request) request (%json-encode request)) in)
    (finish-output in)))

(defun receive-frame (client)
  (sb-ext:with-timeout 10
    (parse-json (read-line (sb-ext:process-output client)))))

(defun request (client method &optional (params (%jobj)))
  (let* ((id (incf *serial*))
         (req (%jobj "jsonrpc" "2.0" "method" method "id" id "params" params))
         (reply (if (typep client 'mb::microbench-mcp-server)
                    (parse-json (handle-mcp-json-line client (%json-encode req)))
                    (progn (send-frame client req) (receive-frame client)))))
    (assert (and (equal (field reply "jsonrpc") "2.0") (eql id (field reply "id"))))
    reply))

(defun call-tool (client name &rest args)
  (request client "tools/call" (%jobj "name" name "arguments" (apply #'%jobj args))))

(defun payload (reply &optional (failed :false))
  (let ((result (field reply "result")))
    (unless (and result (eq (field result "isError") failed))
      (error "Unexpected result: ~A" (%json-encode reply)))
    (assert (equal (field result "content" 0 "type") "text"))
    (assert (equalp (parse-json (field result "content" 0 "text"))
                    (field result "structuredContent")))
    (field result "structuredContent")))

(defun success (client name &rest args) (payload (apply #'call-tool client name args)))
(defun failure (client name &rest args)
  (field (payload (apply #'call-tool client name args) t) "error"))

(defun write-pty (master text)
  (let ((buf (sb-ext:string-to-octets text :external-format :utf-8)))
    (sb-sys:with-pinned-objects (buf)
      (assert (= (length buf) (mb::%mb-serial-write master (sb-sys:vector-sap buf) (length buf)))))))

(defun read-pty (master)
  (assert (logtest +poll-in+ (aref (poll-fds (list master) 2000) 0)))
  (let* ((buf (make-array 1024 :element-type '(unsigned-byte 8)))
         (n (sb-sys:with-pinned-objects (buf)
              (mb::%mb-serial-read master (sb-sys:vector-sap buf) (length buf)))))
    (sb-ext:octets-to-string buf :end n :external-format :utf-8)))

(defun protocol-tests (client)
  (let ((init (field (request client "initialize") "result")))
    (check "initialize names the standalone server"
           (and (equal "generix-microbench" (field init "serverInfo" "name"))
                (equal "2025-06-18" (field init "protocolVersion"))
                (hash-table-p (field init "capabilities" "tools")))))
  (send-frame client (%jobj "jsonrpc" "2.0" "method" "notifications/initialized"))
  (send-frame client (%jobj "jsonrpc" "2.0" "method" "tools/call"
                            "params" (%jobj "name" "mb_lock_board"
                                            "arguments" (%jobj "board" *board* "holder" "silent"))))
  (send-frame client (%jobj "jsonrpc" "2.0" "method" "ping" "id" "quote\"λ"))
  (check "notifications stay silent and cannot mutate"
         (and (equal "quote\"λ" (field (receive-frame client) "id"))
              (not (list-board-locks))))
  (let* ((tools (field (request client "tools/list") "result" "tools"))
         (names (loop for tool across tools collect (field tool "name"))))
    (check "all 19 tools advertised with closed object schemas"
           (and (= 19 (length names))
                (subsetp '("mb_list_boards" "mb_alias_board" "mb_ignore_board"
                           "mb_lock_board" "mb_renew_lock" "mb_unlock_board" "mb_list_locks"
                           "mb_serial_read" "mb_serial_write" "mb_reset_board" "mb_enter_bootloader"
                           "mb_build" "mb_flash" "mb_erase" "mb_partitions" "mb_fs_list"
                           "mb_fs_read" "mb_fs_write" "mb_ulisp_eval") names :test #'equal)
                (loop for tool across tools for schema = (field tool "inputSchema")
                      always (and (plusp (length (field tool "description")))
                                  (equal "object" (field schema "type"))
                                  (eq :false (field schema "additionalProperties"))
                                  (every (lambda (k) (field schema "properties" k))
                                         (field schema "required")))))))
  (send-frame client "{")
  (check "invalid JSON" (eql -32700 (field (receive-frame client) "error" "code")))
  (send-frame client (%jobj "method" "ping" "id" 123))
  (check "invalid envelope" (eql -32600 (field (receive-frame client) "error" "code")))
  (check "unknown method" (eql -32601 (field (request client "nope") "error" "code")))
  (dolist (case (list '("unknown") '("mb_serial_write" "text" "bad")
                      '("mb_lock_board" "board" "x" "holder" "y" "ttl_seconds" 0)
                      '("mb_alias_board" "board" "x" "alias" nil)
                      '("mb_ignore_board" "board" "x" "ignored" "false")
                      '("mb_flash" "board" "x" "port" "/not/a/board")
                      '("mb_serial_read" "board" "x" "level" "oops")
                      '("mb_fs_read" "project_dir" "." "path" "../secret")
                      '("mb_fs_write" "board" "x" "path" "/abc" "encoding" "hex" "content" "0G")
                      '("mb_unlock_board" "lease_id" "x" "force" t)))
    (check (format nil "reject invalid ~A arguments" (car case))
           (eql -32602 (field (apply #'call-tool client case) "error" "code"))))
  (check "valid ping after errors" (hash-table-p (field (request client "ping") "result"))))

(defparameter *protected*
  '(("mb_alias_board" "alias" "stolen") ("mb_ignore_board" "ignored" t)
    ("mb_serial_write" "text" "unsafe") ("mb_reset_board") ("mb_enter_bootloader")
    ("mb_flash" "project_dir" "demo") ("mb_erase") ("mb_partitions") ("mb_fs_list")
    ("mb_fs_read" "path" "x") ("mb_fs_write" "path" "x" "content" "x")
    ("mb_ulisp_eval" "form" "(+ 2 3)")))

(defun denied-tests (client)
  (dolist (case *protected*)
    (check (format nil "ownership enforced before ~A" (car case))
           (search "lock required" (apply #'failure client (car case) "board" *board* (cdr case))))))

(defun serial-tests (owner other master path)
  (let* ((boards (field (success owner "mb_list_boards") "boards"))
         (board (find *board* boards :key (lambda (v) (field v "board_id")) :test #'equal)))
    (check "stable by-id, device, family, VID/PID, online and lock state"
           (and (= 2 (length boards)) (equal path (field board "device"))
                (equal (namestring (merge-pathnames *board* *serial-by-id-dir*)) (field board "by_id"))
                (equal "303a" (field board "vid")) (equal "1001" (field board "pid"))
                (equal "ESP32 USB-JTAG" (field board "family"))
                (eq t (field board "online")) (eq :false (field board "locked")))))
  (denied-tests other)
  (write-pty master (format nil "boot log~%"))
  (check "free serial read preserves queued input and releases its temporary lease"
         (and (equal "boot log" (field (success owner "mb_serial_read" "board" *board*) "lines" 0 "text"))
              (null (list-board-locks))))
  (let* ((lock (success owner "mb_lock_board" "board" path "holder" "agent" "scope" "tests" "ttl_seconds" 60))
         (token (field lock "lease_id"))
         (locks (success other "mb_list_locks")))
    (check "core and peer see live lease without leaking the token"
           (and (equal token (lease-id (board-lock-status *board*)))
                (equal (field locks "locks" 0 "scope") "tests")
                (equal (field locks "locks" 0 "holder") "agent")
                (not (search token (%json-encode locks)))
                (not (search token (%json-encode (success other "mb_list_boards"))))))
    (check "same holder cannot acquire or read and denial hides token"
           (and (not (search token (failure other "mb_lock_board" "board" *board* "holder" "agent")))
                (failure other "mb_serial_read" "board" path)))
    (denied-tests other)
    (check "wrong tokens cannot renew, unlock or override the implicit lease"
           (and (failure other "mb_renew_lock" "lease_id" "bad")
                (failure other "mb_unlock_board" "lease_id" "bad")
                (failure owner "mb_serial_write" "board" path "text" "bad" "lease_id" "bad")
                (failure other "mb_serial_write" "board" *other* "text" "bad" "lease_id" token)
                (zerop (aref (poll-fds (list master) 0) 0))))
    (check "renew extends expiry"
           (> (field (success owner "mb_renew_lock" "lease_id" token "ttl_seconds" 300) "expires_at")
              (field lock "expires_at")))
    (check "an alias cannot shadow another board's stable ID"
           (failure owner "mb_alias_board" "board" *board* "alias" *other*))
    (success owner "mb_alias_board" "board" *board* "alias" "lab")
    (check "persistent alias maps back to the same lock"
           (and (equal *board* (board-id (find-board "LAB")))
                (equal token (lease-id (board-lock-status "lab")))
                (failure other "mb_reset_board" "board" "lab")))
    (success owner "mb_ignore_board" "board" "lab" "ignored" t)
    (check "ignored boards hidden by default and protected even with lease"
           (and (= 1 (length (field (success other "mb_list_boards") "boards")))
                (= 2 (length (field (success other "mb_list_boards" "include_ignored" t) "boards")))
                (search "ignored" (failure owner "mb_serial_write" "board" "lab" "text" "bad"))))
    (success owner "mb_ignore_board" "board" *board* "ignored" :false)
    (check "explicit capability works on another connection"
           (and (= 3 (field (success other "mb_serial_write" "board" path "text" "OK"
                                     "lease_id" token "line_ending" "lf") "bytes_written"))
                (equal (format nil "OK~%") (read-pty master))))
    (success owner "mb_serial_write" "board" "lab" "text" "λ\"")
    (check "implicit lease sends exact UTF-8 with CRLF"
           (equal (format nil "λ\"~C~%" #\Return) (read-pty master)))
    (write-pty master (format nil "W (2) lab: old~%~C[31mW (3) lab: NEW~C[0m~%I (4) lab: idle~%"
                              #\Escape #\Escape))
    (let ((data (success owner "mb_serial_read" "board" path "level" "warn" "filter" "LAB" "limit" 1)))
      (check "filtered tail with stripped ANSI and parsed tags"
             (and (= 1 (field data "count")) (equal "lab" (field data "lines" 0 "tag"))
                  (equal "W (3) lab: NEW" (field data "lines" 0 "text")))))
    (check "history survives idle reads"
           (= 3 (field (success owner "mb_serial_read" "board" *board* "timeout_ms" 0) "count")))
    (dolist (tool '("mb_reset_board" "mb_enter_bootloader"))
      (check "unsupported PTY modem control is a tool failure"
             (search "Modem control" (failure owner tool "board" "lab"))))
    (send-frame owner (%jobj "jsonrpc" "2.0" "id" "eval" "method" "tools/call" "params"
                             (%jobj "name" "mb_ulisp_eval"
                                    "arguments" (%jobj "form" "(+ 2 3)" "board" "lab"))))
    (check "uLisp sends expression over PTY" (equal (format nil "(+ 2 3)~%") (read-pty master)))
    (write-pty master (format nil "5~C~%1234> " #\Return))
    (check "uLisp recognizes a prompt without newline"
           (equal (format nil "5~%") (field (payload (receive-frame owner)) "output")))
    (check "uLisp times out rather than treating an old prompt as a response"
           (and (failure owner "mb_ulisp_eval" "board" "lab" "form" "(test)" "timeout_ms" 10)
                (equal (read-pty master) (format nil "(test)~%"))))
    (check "unlock removes shared lock"
           (and (field (success owner "mb_unlock_board" "lease_id" token) "released")
                (null (board-lock-status *board*))))
    (check "old capability cannot write after release"
           (failure owner "mb_serial_write" "board" "lab" "lease_id" token "text" "bad"))))


(defun stdio-tests (master path)
  (let ((a (launch)) (b (launch)))
    (unwind-protect
         (progn
           (protocol-tests a)
           (serial-tests a b master path)
           (let ((race (%jobj "jsonrpc" "2.0" "method" "tools/call" "id" 1 "params"
                              (%jobj "name" "mb_lock_board"
                                     "arguments" (%jobj "board" *board* "holder" "same")))))
             (send-frame a race)
             (send-frame b race)
             (let ((first (receive-frame a)) (second (receive-frame b)))
               (check "competing processes get exactly one lease"
                      (and (not (eq (field first "result" "isError")
                                    (field second "result" "isError")))
                           (= 1 (length (list-board-locks))))))
             (let ((session (make-serial-session *board* :device-path path)))
               (unwind-protect
                    (check "GUI/TUI monitor sees external lease and yields"
                           (eq :yielded (session-check-external-lock session)))
                 (session-disconnect session))))
           (success b "mb_lock_board" "board" *other* "holder" "second"))
      (shutdown a)
      (shutdown b)))
  (check "disconnect removes both lease files without waiting for stale-PID reaping"
         (null (mb::%lease-files))))

;;; Exercise backend calls through the same JSON entrypoint, with no external tools.
(defclass test-backend (microbench-backend) ())
(defvar *stored* nil)
(defvar *flash-state* nil)
(defmethod backend-detect-p ((b test-backend) dir) (equal dir "project"))
(defmethod backend-available-p ((b test-backend)) t)
(defmethod backend-ulisp-p ((b test-backend)) t)
(defmethod backend-ulisp-eval ((b test-backend) session form &key timeout-ms)
  (assert (and (eq (session-state session) :connected) (= timeout-ms 128)))
  (values (format nil "received ~A" form) t))
(defmethod backend-build ((b test-backend) dir &key env board on-line)
  (declare (ignore on-line))
  (assert (null board))
  (format t "toolchain output~%")
  (format *trace-output* "trace output~%")
  (make-bench-job :id "1" :status :success :project-dir dir :exit-code 0
                  :output-lines (list env (format nil "second~%line"))))
(defmethod backend-flash ((b test-backend) dir &key env board port on-line)
  (declare (ignore dir on-line))
  (let* ((id (board-id board))
         (session (find-active-session id))
         (lease (board-lock-status id)))
    (setf *flash-state* (list (session-state session) (session-fd session) port (lease-id lease)))
    (when (equal env "fail") (error "injected failure"))
    (when (equal env "expire")
      ;; Force the TTL boundary during a flash. Other owners, even the
      ;; same process, may neither reap, steal nor unlock until completion.
      (setf (lease-expires-at lease) (1- (get-universal-time)))
      (mb::%write-lease-file-atomic (mb::%lock-file-path id) lease)
      (assert (and (board-lock-status id) (zerop (reap-stale-board-locks))
                   (not (acquire-board-lock id)) (not (release-board-lock (lease-id lease))))))
    (make-bench-job :kind :flash :board-id id :status :success :exit-code 0)))
(defmethod backend-erase ((b test-backend) &key board port on-line)
  (declare (ignore on-line))
  (assert (equal port (board-by-id-path board)))
  (make-bench-job :kind :erase :status :failed :exit-code 1 :summary "erase failed"))
(defmethod backend-partitions ((b test-backend) &key project-dir env board port)
  (declare (ignore project-dir env))
  (assert (equal port (board-by-id-path board)))
  (list (make-partition-entry :name "data" :offset 32768 :size 65536)))
(defmethod backend-fs-list ((b test-backend) &key project-dir env board port partition)
  (declare (ignore env))
  (assert (and (null board) (null port) (equal project-dir "project")))
  (list (make-fs-entry :path "/data.txt" :partition partition :size 5)))
(defmethod backend-fs-write ((b test-backend) path bytes &key project-dir env board port partition)
  (declare (ignore env project-dir partition))
  (assert (and (equal path "/data.txt") (equal port (board-by-id-path board))))
  (setf *stored* bytes))
(defmethod backend-fs-read ((b test-backend) path &key project-dir env board port partition)
  (declare (ignore env project-dir partition))
  (assert (and (equal path "/data.txt") (equal port (board-by-id-path board))))
  *stored*)

(defun backend-tests ()
  (let* ((*backends* (list (make-instance 'test-backend :name :fake)))
         (client (make-microbench-mcp-server))
         (peer (make-microbench-mcp-server))
         (stdout (make-string-output-stream))
         (*error-output* (make-string-output-stream))
         (build (%jobj "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                       "params" (%jobj "name" "mb_build" "arguments"
                                       (%jobj "project_dir" "project" "env" "debug")))))
    (unwind-protect
         (progn
           (run-microbench-mcp-stdio :in-stream (make-string-input-stream (%json-encode build))
                                     :out-stream stdout)
           (let ((err (get-output-stream-string *error-output*))
                 (out (get-output-stream-string stdout)))
             (check "build autodetection, trace and standard output isolated from RPC"
                    (and (search "trace output" err) (search "toolchain output" err)
                         (= 1 (count #\Newline out))
                         (equal "debug" (field (payload (parse-json out)) "output_lines" 0)))))
           (check "missing backend yields tool error" (failure client "mb_build" "project_dir" "none"))
           (check "project-only file listing forwards partition without a board"
                  (equal "data" (field (success client "mb_fs_list" "project_dir" "project"
                                                "partition" "data") "entries" 0 "partition")))
           (with-board-lock (*board* :holder "GUI" :scope "flash")
             (let ((id (lease-id (board-lock-status *board*))))
               (check "even an explicit token cannot interrupt a live GUI operation"
                      (and (failure client "mb_serial_write" "board" *board* "lease_id" id "text" "bad")
                           (failure client "mb_unlock_board" "lease_id" id)))))
           (let* ((token (field (success client "mb_lock_board" "board" *board* "holder" "one") "lease_id"))
                  (port (board-by-id-path (find-board *board*))))
             (check "same PID does not authorize second client"
                    (failure peer "mb_serial_write" "board" *board* "text" "bad"))
             (success client "mb_serial_read" "board" *board* "timeout_ms" 0)
             (let ((session (find-active-session *board*)))
               (check "registered uLisp backend receives live session, timeout and literal text"
                      (equal "received (+ 5 6)"
                             (field (success client "mb_ulisp_eval" "board" *board*
                                             "form" "(+ 5 6)" "timeout_ms" 128) "output")))
               (check "unavailable backend leaves monitor connected"
                      (and (failure client "mb_flash" "board" *board*
                                    "project_dir" "project" "backend" "none")
                           (eq :connected (session-state session))))
               (success client "mb_flash" "board" *board* "project_dir" "project")
               (check "flash yields monitor under the original lease and reclaims it"
                      (and (equal (list :yielded -1 port token) *flash-state*)
                           (eq :connected (session-state session))))
               (check "flash exception reclaims monitor without dropping lease"
                      (and (search "injected" (failure client "mb_flash" "board" *board*
                                                       "project_dir" "project" "env" "fail"))
                           (eq :connected (session-state session))
                           (equal token (lease-id (board-lock-status *board*)))))
               (check "failed erase propagates job status"
                      (eql 1 (field (payload (call-tool client "mb_erase" "board" *board*
                                                        "backend" "fake") t) "exit_code")))
               (check "partition metadata"
                      (eql 32768 (field (success client "mb_partitions" "backend" "fake"
                                                 "board" *board*) "partitions" 0 "offset")))
               (dolist (pair '(("utf-8" "ƛ") ("hex" "00FF41")))
                 (let ((args (list "board" *board* "path" "/data.txt" "encoding" (first pair)
                                   "backend" "fake")))
                   (apply #'success client "mb_fs_write" "content" (second pair) args)
                   (check "filesystem contents round-trip without loss"
                          (equal (second pair) (field (apply #'success client "mb_fs_read" args) "content")))))
               (success client "mb_flash" "board" *board* "project_dir" "project" "env" "expire")
               (check "monitor is closed immediately when the lease expires during flash"
                      (and (null (find-active-session *board*)) (= -1 (session-fd session))))
               (check "expired lease cannot authorize another operation or renewal"
                      (and (failure client "mb_serial_write" "board" *board* "text" "bad")
                           (failure client "mb_renew_lock" "lease_id" token)
                           (null (find-active-session *board*))))
               (let ((replacement (acquire-board-lock *board* :holder "new owner")))
                 (success client "mb_serial_write" "board" *board* "text" "borrow"
                          "lease_id" (lease-id replacement))
                 (check "borrowed token leaves no monitor or implicit authorization"
                        (and (null (find-active-session *board*))
                             (failure client "mb_serial_write" "board" *board* "text" "bad")))
                 (close-microbench-mcp-server client)
                 (check "closing server preserves replacement lease"
                        (equal (lease-id replacement) (lease-id (board-lock-status *board*))))
                 (release-board-lock (lease-id replacement))))))
      (close-microbench-mcp-server client)
      (close-microbench-mcp-server peer))))

(defun run-tests ()
  (check "no desktop or GUI dependency"
         (and (null (find-package :generix.ui)) (null (find-package :generix.hal))
              (not (asdf:component-loaded-p "generix/base"))))
  (let* ((*root* (uiop:ensure-directory-pathname
                  (sb-posix:mkdtemp (namestring (merge-pathnames "mb-mcp-XXXXXX"
                                                                  (uiop:temporary-directory))))))
         (*serial-by-id-dir* (merge-pathnames "by-id/" *root*))
         (*sys-tty-dir* (namestring (merge-pathnames "sys/" *root*)))
         (*state-dir-override* (merge-pathnames "state/generix/microbench/" *root*))
         (*config-path-override* (merge-pathnames "config/generix/microbench.lisp" *root*)))
    (unwind-protect
         (multiple-value-bind (a b path) (open-pty-pair)
           (unwind-protect
                (multiple-value-bind (c d second-path) (open-pty-pair)
                  (unwind-protect
                       (progn
                         (fake-board *board* path "303a" "1001")
                         (fake-board *other* second-path "10c4" "ea60")
                         (stdio-tests a path)
                         (backend-tests))
                    (sb-posix:close c) (sb-posix:close d)))
             (sb-posix:close a) (sb-posix:close b)))
      (uiop:delete-directory-tree *root* :validate t)))
  (format t "MicroBench MCP: ~D passed~%" *checks*))

(run-tests)
