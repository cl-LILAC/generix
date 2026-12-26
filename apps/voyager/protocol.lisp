;;;; Voyager VYGR v1 engine-agnostic control protocol client (AF_UNIX SOCK_STREAM),
;;;; on-demand voyager-wpe daemon supervisor, secure embedded-surface claimer,
;;;; and deterministic mock engine for headless tests.

(in-package #:generix.voyager)

(defclass web-engine ()
  ((sock-path      :initarg :sock-path      :initform nil      :accessor web-engine-sock-path)
   (socket         :initarg :socket         :initform nil      :accessor web-engine-socket)
   (fd             :initarg :fd             :initform -1       :accessor web-engine-fd)
   (process        :initarg :process        :initform nil      :accessor web-engine-process)
   (connected-p    :initarg :connected-p    :initform nil      :accessor web-engine-connected-p)
   (mode           :initarg :mode           :initform :headless :accessor web-engine-mode)
   (version        :initarg :version        :initform ""       :accessor web-engine-version)
   (surface-token  :initarg :surface-token  :initform ""       :accessor web-engine-surface-token)
   (mock-p         :initarg :mock-p         :initform nil      :accessor web-engine-mock-p)
   (mock-log       :initarg :mock-log       :initform nil      :accessor web-engine-mock-log)
   (rx-buf         :initform (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
                   :accessor web-engine-rx-buf)
   (rx-chunk       :initform (make-array 4096 :element-type '(unsigned-byte 8))
                   :accessor web-engine-rx-chunk)
   (eval-callbacks :initform (make-hash-table :test 'eql) :accessor web-engine-eval-callbacks)
   (next-req-id    :initform 1 :accessor web-engine-next-req-id)
   (event-handler  :initarg :event-handler  :initform nil      :accessor web-engine-event-handler))
  (:documentation "Handle to a Voyager web engine backend (voyager-wpe daemon or test mock)."))

(dolist (pair '((web-engine-connected-p   . "Return T when the Voyager engine backend is connected.")
                (web-engine-mode          . "Return the active surface transport mode (:GXBR, :WAYLAND, or :HEADLESS).")
                (web-engine-version       . "Return the connected engine version string (e.g. \"2.54.6\").")
                (web-engine-surface-token . "Return the session's random nonce claiming embedded Voyager surfaces.")
                (web-engine-mock-p        . "Return T when WEB-ENGINE is an in-memory test mock.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defvar *voyager-engine* nil
  "Active global WEB-ENGINE instance (NIL when Voyager has not been started).")

(defvar *voyager-last-engine-error* nil
  "Last human-readable diagnostic captured when starting or connecting to voyager-wpe, or NIL.")

(defvar *voyager-force-shm-p* :auto
  "Controls GXBR persistent memfd SHM fallback: :AUTO (enabled on etnaviv/ARM64/VOYAGER_GXBR_SHM), T, or NIL.")

(defvar *voyager-reform-fast-env* t
  "When T on Reform/ARM64, launches voyager-wpe with WEBKIT_DISABLE_DMABUF_RENDERER=1,
WEBKIT_DISABLE_COMPOSITING_MODE=1, WEBKIT_USE_SINGLE_WEB_PROCESS=1, and G_SLICE=always-malloc
to eliminate GPU->CPU tiled readback stalls and spare WebProcess RAM bloat.")

(defun voyager-prefer-shm-p ()
  "Return T when Voyager should launch voyager-wpe with --shm for GXBR frame presentation.
Defaults to T on etnaviv / ARM64 (e.g. MNT Reform 2 i.MX8MQ where Vivante tiled DMA-BUF
modifiers require pixel import) or when VOYAGER_GXBR_SHM is set; zero-copy DMA-BUF elsewhere."
  (case *voyager-force-shm-p*
    ((t) t)
    ((nil) nil)
    (otherwise
     (or (let ((env (uiop:getenvp "VOYAGER_GXBR_SHM")))
           (and env (plusp (length env)) (not (string= env "0"))))
         (not (null (probe-file "/sys/module/etnaviv")))
         (not (null (member :arm64 *features*)))))))

(defun %random-surface-token ()
  (let ((bytes (make-array 12 :element-type '(unsigned-byte 8))))
    (handler-case
        (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
          (read-sequence bytes in))
      (error ()
        (dotimes (i 12) (setf (aref bytes i) (random 256)))))
    (with-output-to-string (out)
      (loop for b across bytes do (format out "~2,'0x" b)))))

(defun %runtime-voyager-sock ()
  (let ((dir (format nil "~A/generix"
                     (or (uiop:getenvp "XDG_RUNTIME_DIR")
                         (format nil "/run/user/~D" (sb-posix:getuid))))))
    (ensure-directories-exist (format nil "~A/keep" dir))
    (format nil "~A/voyager-~D.sock" dir (sb-posix:getpid))))

(defun %find-in-path (name)
  (let ((path-env (uiop:getenvp "PATH")))
    (when (and (stringp path-env) (plusp (length path-env)))
      (loop with start = 0
            with len = (length path-env)
            while (<= start len)
            for sep = (position #\: path-env :start start)
            for dir = (subseq path-env start (or sep len))
            do (when (plusp (length dir))
                 (let ((cand (format nil "~A/~A" (string-right-trim "/" dir) name)))
                   (when (probe-file cand)
                     (return cand))))
               (if sep (setf start (1+ sep)) (return nil))))))

(defun %resolve-daemon-binary ()
  (let* ((here (or *load-truename* *compile-file-truename*))
         (dir (and here (make-pathname :name nil :type nil :defaults here)))
         (rt-dir (let ((rt (or sb-ext:*runtime-pathname*
                               (and (first sb-ext:*posix-argv*)
                                    (ignore-errors (pathname (first sb-ext:*posix-argv*)))))))
                   (and rt (make-pathname :name nil :type nil :defaults rt))))
         (base-dir (or (ignore-errors (asdf:system-source-directory "generix/base"))
                       (uiop:getcwd)))
         (cwd (uiop:getcwd))
         (candidates
           (remove nil
                   (list *voyager-daemon-binary*
                         (uiop:getenvp "VOYAGER_WPE_BIN")
                         (and rt-dir (namestring (merge-pathnames "bin/voyager-wpe" rt-dir)))
                         (and rt-dir (namestring (merge-pathnames "build/voyager-wpe" rt-dir)))
                         (and base-dir (namestring (merge-pathnames "bin/voyager-wpe" base-dir)))
                         (and base-dir (namestring (merge-pathnames "build/voyager-wpe" base-dir)))
                         (namestring (merge-pathnames "bin/voyager-wpe" cwd))
                         (namestring (merge-pathnames "build/voyager-wpe" cwd))
                         (and dir (namestring (merge-pathnames "c/voyager-wpe" dir)))
                         (namestring (merge-pathnames "apps/voyager/c/voyager-wpe" cwd))
                         (%find-in-path "voyager-wpe")
                         "/usr/local/bin/voyager-wpe"
                         "/usr/bin/voyager-wpe"))))
    (find-if (lambda (p) (and (stringp p) (probe-file p))) candidates)))

(defun %sexp-escape (s)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for ch across (or s "") do
      (case ch
        (#\\ (write-string "\\\\" out))
        (#\" (write-string "\\\"" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (#\Tab (write-string "\\t" out))
        (otherwise (write-char ch out))))
    (write-char #\" out)))

(defun %format-vygr-command (op plist)
  (with-output-to-string (out)
    (format out "(~S" op)
    (loop for (k v) on plist by #'cddr do
      (format out " ~S " k)
      (cond
        ((null v) (write-string "nil" out))
        ((eq v t) (write-string "t" out))
        ((keywordp v) (format out "~S" v))
        ((integerp v) (format out "~D" v))
        ((realp v) (format out "~,3F" (float v 1.0d0)))
        ((stringp v) (write-string (%sexp-escape v) out))
        ((listp v)
         (write-char #\( out)
         (loop for item in v for i from 0 do
           (when (> i 0) (write-char #\Space out))
           (write-string (%sexp-escape (princ-to-string item)) out))
         (write-char #\) out))
        (t (write-string (%sexp-escape (princ-to-string v)) out))))
    (write-char #\) out)))

(defun %fd-write-all (fd octets)
  (let ((len (length octets))
        (off 0))
    (sb-sys:with-pinned-objects (octets)
      (loop while (< off len) do
        (let ((n (sb-posix:write fd
                                 (sb-sys:sap+ (sb-sys:vector-sap octets) off)
                                 (- len off))))
          (when (<= n 0) (return-from %fd-write-all nil))
          (incf off n))))
    t))

(defun voyager-send-command (engine op &rest plist)
  "Send one VYGR v1 command (:OP :KEY VAL ...) to WEB-ENGINE."
  (when (null engine) (return-from voyager-send-command nil))
  (when (web-engine-mock-p engine)
    (push (cons op plist) (web-engine-mock-log engine))
    (return-from voyager-send-command t))
  (let ((fd (web-engine-fd engine)))
    (when (or (< fd 0) (not (web-engine-connected-p engine)))
      (return-from voyager-send-command nil))
    (let* ((payload-str (%format-vygr-command op plist))
           (payload (sb-ext:string-to-octets payload-str :external-format :utf-8))
           (plen (length payload))
           (frame (make-array (+ 4 plen) :element-type '(unsigned-byte 8))))
      (setf (aref frame 0) (ldb (byte 8 24) plen)
            (aref frame 1) (ldb (byte 8 16) plen)
            (aref frame 2) (ldb (byte 8 8) plen)
            (aref frame 3) (ldb (byte 8 0) plen))
      (replace frame payload :start1 4)
      (handler-case
          (%fd-write-all fd frame)
        (error ()
          (%handle-engine-disconnect engine)
          nil)))))

(defun %parse-vygr-event (octets start len)
  (let ((str (sb-ext:octets-to-string octets :external-format :utf-8
                                             :start start :end (+ start len))))
    (handler-case
        (let ((*read-eval* nil)
              (*package* (find-package :keyword)))
          (read-from-string str))
      (error () nil))))

(defun %fd-readable-p (fd)
  "Zero-allocation non-blocking readiness check on FD using sb-unix:unix-fast-select."
  (declare (type fixnum fd) (optimize (speed 3) (safety 0)))
  (when (< fd 0) (return-from %fd-readable-p nil))
  (sb-alien:with-alien ((rfds (sb-alien:struct sb-unix:fd-set)))
    (sb-unix:fd-zero rfds)
    (sb-unix:fd-set fd rfds)
    (multiple-value-bind (cnt err)
        (sb-unix:unix-fast-select (1+ fd) (sb-alien:addr rfds) nil nil 0 0)
      (declare (ignore err))
      (and cnt (> cnt 0)))))

(defun voyager-poll-engine (&optional (engine *voyager-engine*))
  "Drain any pending VYGR v1 events from WEB-ENGINE without blocking (0 B when idle).
Returns the number of events processed."
  (when (or (null engine) (web-engine-mock-p engine) (not (web-engine-connected-p engine)))
    (return-from voyager-poll-engine 0))
  (let ((fd (web-engine-fd engine)))
    (when (or (< fd 0) (not (%fd-readable-p fd)))
      (return-from voyager-poll-engine 0))
    (let ((chunk (web-engine-rx-chunk engine))
          (rx (web-engine-rx-buf engine))
          (count 0))
      (loop
        (let ((n (handler-case
                     (sb-sys:with-pinned-objects (chunk)
                       (sb-posix:read fd (sb-sys:vector-sap chunk) (length chunk)))
                   (sb-posix:syscall-error (e)
                     (let ((eno (sb-posix:syscall-errno e)))
                       (if (or (= eno sb-posix:eagain) (= eno sb-posix:ewouldblock))
                           -2
                           -1))))))
          (cond
            ((> n 0)
             (let ((old (length rx)))
               (adjust-array rx (+ old n) :fill-pointer (+ old n))
               (replace rx chunk :start1 old :end2 n)))
            ((= n -2) (return))
            (t
             ;; EOF or broken pipe: capture exit signal/log and notify Voyager windows
             (%handle-engine-disconnect engine)
             (return)))))
      ;; Decode complete length-prefixed frames
      (loop while (>= (length rx) 4) do
        (let ((flen (logior (ash (aref rx 0) 24)
                            (ash (aref rx 1) 16)
                            (ash (aref rx 2) 8)
                            (aref rx 3))))
          (when (< (- (length rx) 4) flen) (return))
          (let ((ev (%parse-vygr-event rx 4 flen)))
            (let ((rem (- (length rx) (+ 4 flen))))
              (when (> rem 0) (replace rx rx :start1 0 :start2 (+ 4 flen) :end2 (length rx)))
              (setf (fill-pointer rx) rem))
            (when (consp ev)
              (incf count)
              (%handle-engine-event engine ev)))))
      count)))

(defun %handle-engine-event (engine ev)
  (let ((op (first ev))
        (args (rest ev)))
    (case op
      (:ready
       (setf (web-engine-version engine) (or (getf args :version) "")
             (web-engine-mode engine) (or (getf args :surface-mode) :headless)))
      (:tab-eval-result
       (let* ((req (getf args :req))
              (cb (and req (gethash req (web-engine-eval-callbacks engine)))))
         (when cb
           (remhash req (web-engine-eval-callbacks engine))
           (ignore-errors (funcall cb (getf args :ok) (getf args :value) (getf args :error)))))))
    (let ((handler (web-engine-event-handler engine)))
      (when (functionp handler)
        (ignore-errors (funcall handler engine ev))))))

;;; ---------------------------------------------------------------------------
;;; Daemon Startup, Shutdown, Mock Engine & Secure Surface Claimer
;;; ---------------------------------------------------------------------------

(defun voyager-make-mock-engine (&key event-handler)
  "Create an in-memory mock WEB-ENGINE for deterministic headless testing."
  (let ((eng (make-instance 'web-engine
                            :connected-p t
                            :mock-p t
                            :mode :headless
                            :version "2.54.6-mock"
                            :surface-token (%random-surface-token)
                            :event-handler event-handler)))
    (setf *voyager-engine* eng)
    eng))

(defun %detect-gxbr-socket ()
  (let ((s session:*active-session*))
    (when (and s (fboundp 'generix.hal:backend-bridge-socket))
      (let* ((be (session:session-backend s))
             (sock (and be (ignore-errors (generix.hal:backend-bridge-socket be)))))
        (when (and (stringp sock) (plusp (length sock)) (probe-file sock))
          sock)))))

(defun %daemon-log-path ()
  (namestring (merge-pathnames "voyager-wpe.log" (voyager-state-dir))))

(defun %read-daemon-log-tail (&optional (max-bytes 1536))
  (let ((path (%daemon-log-path)))
    (when (probe-file path)
      (ignore-errors
        (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
          (let* ((len (file-length in))
                 (start (max 0 (- len max-bytes)))
                 (n (max 0 (- len start)))
                 (buf (make-array n :element-type '(unsigned-byte 8))))
            (when (> start 0) (file-position in start))
            (let ((got (read-sequence buf in)))
              (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (sb-ext:octets-to-string buf :external-format :utf-8
                                                    :start 0 :end got)))))))))

(defun %extract-log-summary-line (tail)
  (when (and (stringp tail) (plusp (length tail)))
    (let ((crash-pos (search "=== voyager-wpe CRASH" tail :from-end t)))
      (if crash-pos
          (let ((end (position #\Newline tail :start crash-pos)))
            (subseq tail crash-pos (or end (length tail))))
          (let ((nl (position #\Newline tail :from-end t)))
            (if nl (subseq tail (1+ nl)) tail))))))

(defun %handle-engine-disconnect (engine)
  "Clean up a disconnected WEB-ENGINE, capture exit signal + voyager-wpe.log tail,
and notify Voyager UI listeners via :ENGINE-DISCONNECTED so dead viewports repaint cleanly."
  (when (and engine (web-engine-connected-p engine))
    (setf (web-engine-connected-p engine) nil)
    (when (web-engine-socket engine)
      (ignore-errors (sock:socket-close (web-engine-socket engine)))
      (setf (web-engine-socket engine) nil
            (web-engine-fd engine) -1))
    (let ((proc (web-engine-process engine)))
      ;; Wait briefly for SIGCHLD/log flush if EOF raced process reaping
      (when (and proc (eq (ignore-errors (sb-ext:process-status proc)) :running))
        (loop repeat 20
              while (eq (ignore-errors (sb-ext:process-status proc)) :running)
              do (sleep 0.005)))
      (let* ((st (and proc (ignore-errors (sb-ext:process-status proc))))
             (code (and proc (member st '(:exited :signaled))
                        (ignore-errors (sb-ext:process-exit-code proc))))
             (tail (%read-daemon-log-tail 1024))
             (last-line (%extract-log-summary-line tail))
             (summary (cond
                        ((eq st :signaled)
                         (format nil "voyager-wpe crashed (signal ~D)~@[ — ~A~]" code last-line))
                        ((eq st :exited)
                         (format nil "voyager-wpe exited (code ~D)~@[ — ~A~]" code last-line))
                        (t
                         (format nil "voyager-wpe disconnected~@[ — ~A~]" last-line)))))
        (setf *voyager-last-engine-error* summary)
        (format *error-output* "~&[voyager] ~A (log: ~A)~%" summary (%daemon-log-path))
        (%handle-engine-event engine (list :engine-disconnected :error summary :status st :code code))))))

(defun %drain-proc-stderr (proc)
  (let ((st (and proc (ignore-errors (sb-ext:process-error proc)))))
    (when (and st (streamp st))
      (let ((out (with-output-to-string (s)
                   (loop repeat 4096
                         while (ignore-errors (listen st))
                         for ch = (ignore-errors (read-char-no-hang st nil nil))
                         while ch do (write-char ch s)))))
        (string-trim '(#\Space #\Tab #\Newline #\Return) out)))))

(defun %build-daemon-env (shm-p reform-p)
  "Build child environment list for voyager-wpe with Reform/SHM performance tuning."
  (let ((env (copy-list (sb-ext:posix-environ)))
        (overrides nil))
    (when shm-p
      ;; Skip GPU->CPU wpe_buffer_import_to_pixels readback: render directly to WPEBufferSHM.
      (push (cons "WEBKIT_DISABLE_DMABUF_RENDERER" "1") overrides))
    (when (and reform-p *voyager-reform-fast-env*)
      ;; Avoid GPU layer-tree compositing stalls & 3-4 spare/PSON WebProcess forks on 4 GB ARM64.
      (push (cons "WEBKIT_DISABLE_COMPOSITING_MODE" "1") overrides)
      (push (cons "WEBKIT_USE_SINGLE_WEB_PROCESS" "1") overrides)
      (push (cons "G_SLICE" "always-malloc") overrides))
    (dolist (pair overrides)
      (let* ((k (car pair))
             (prefix (concatenate 'string k "=")))
        (setf env (delete-if (lambda (s)
                               (and (>= (length s) (length prefix))
                                    (string= s prefix :end1 (length prefix))))
                             env))
        (push (concatenate 'string prefix (cdr pair)) env)))
    env))

(defun voyager-start-engine (&key (display-mode :auto) gxbr-sock (reform-p (voyager-reform-profile-p))
                                  (shm-p (voyager-prefer-shm-p)) event-handler (connect-timeout-ms 12000))
  "Launch (if needed) and connect to the standalone voyager-wpe companion daemon.
Returns the connected WEB-ENGINE, or NIL if the binary is unavailable or failed to connect."
  (when (and *voyager-engine* (web-engine-connected-p *voyager-engine*))
    (when event-handler (setf (web-engine-event-handler *voyager-engine*) event-handler))
    (return-from voyager-start-engine *voyager-engine*))
  (setf *voyager-last-engine-error* nil)
  (let ((bin (%resolve-daemon-binary)))
    (unless bin
      (setf *voyager-last-engine-error*
            "voyager-wpe binary not found (check <gen>/bin/voyager-wpe or PATH)")
      (format *error-output* "~&[voyager] ~A~%" *voyager-last-engine-error*)
      (return-from voyager-start-engine nil))
    (let* ((sock-path (%runtime-voyager-sock))
           (token (%random-surface-token))
           (detected-gxbr (or gxbr-sock (when (member display-mode '(:auto :gxbr)) (%detect-gxbr-socket))))
           (mode-arg (ecase display-mode
                       (:auto (if detected-gxbr "gxbr" "auto"))
                       (:gxbr "gxbr")
                       (:wayland "wayland")
                       (:headless "headless")))
           (args (append (list "--control-sock" sock-path
                               "--display-mode" mode-arg
                               "--data-dir" (namestring (voyager-state-dir))
                               "--token" token
                               "--mem-limit-mb" (format nil "~D" (voyager-memory-limit-mb)))
                         (when detected-gxbr (list "--gxbr-sock" detected-gxbr))
                         (when shm-p (list "--shm"))
                         (when reform-p (list "--reform"))))
           (child-env (%build-daemon-env shm-p reform-p))
           (log-path (%daemon-log-path))
           (proc (handler-case
                     (sb-ext:run-program bin args :wait nil :output nil
                                         :error log-path :if-error-exists :supersede
                                         :environment child-env)
                   (error (e)
                     (setf *voyager-last-engine-error*
                           (format nil "failed to exec ~A: ~A" bin e))
                     (format *error-output* "~&[voyager] ~A~%" *voyager-last-engine-error*)
                     nil))))
      (unless proc
        (return-from voyager-start-engine nil))
      (let ((eng (make-instance 'web-engine
                                :sock-path sock-path
                                :process proc
                                :surface-token token
                                :event-handler event-handler)))
        ;; Wait for daemon socket to appear and connect (fail fast if daemon exits early)
        (let ((deadline (+ (%monotonic-ms) connect-timeout-ms))
              (sock nil))
          (loop while (< (%monotonic-ms) deadline) do
            (when (probe-file sock-path)
              (handler-case
                  (let ((s (make-instance 'sock:local-socket :type :stream)))
                    (sock:socket-connect s sock-path)
                    (setf (sock:non-blocking-mode s) t
                          sock s)
                    (return))
                (error () nil)))
            (unless (sb-ext:process-alive-p proc)
              (return))
            (sleep 0.02))
          (unless sock
            (let* ((alive-p (sb-ext:process-alive-p proc))
                   (code (unless alive-p (ignore-errors (sb-ext:process-exit-code proc))))
                   (stderr nil))
              (when alive-p
                (ignore-errors (sb-ext:process-kill proc 15))
                (ignore-errors (sb-ext:process-wait proc)))
              (setf stderr (or (%read-daemon-log-tail 1024) (%drain-proc-stderr proc)))
              (setf *voyager-last-engine-error*
                    (cond
                      ((and stderr (plusp (length stderr)))
                       (format nil "voyager-wpe (~A): ~A" (or code "timeout") stderr))
                      (alive-p
                       (format nil "voyager-wpe timed out after ~Dms (mode=~A)" connect-timeout-ms mode-arg))
                      (t
                       (format nil "voyager-wpe exited with code ~S (mode=~A)" code mode-arg))))
              (format *error-output* "~&[voyager] ~A~%" *voyager-last-engine-error*))
            (return-from voyager-start-engine nil))
          (setf (web-engine-socket eng) sock
                (web-engine-fd eng) (sock:socket-file-descriptor sock)
                (web-engine-connected-p eng) t
                *voyager-last-engine-error* nil
                *voyager-engine* eng)
          ;; Handshake + install default profile + native DFA content filter
          (voyager-send-command eng :hello :version 1 :surface-token token)
          (voyager-send-command eng :profile-open :id "default" :ephemeral nil)
          (voyager-send-command eng :profile-set-filters
                                :profile "default"
                                :filter-id "voyager-default"
                                :rules-json (voyager-default-content-filter-json :reform-p reform-p))
          ;; Push persisted host+cert SHA-256 TLS pins so internal LAN services load across reboots
          (dolist (pin *voyager-tls-pins*)
            (when (and (consp pin) (stringp (car pin)) (stringp (cdr pin)))
              (voyager-send-command eng :tls-pin-add :host (car pin) :fingerprint (cdr pin))))
          ;; Pump brief initial ready reply
          (let ((rdead (+ (%monotonic-ms) 1500)))
            (loop while (and (< (%monotonic-ms) rdead)
                             (zerop (length (web-engine-version eng))))
                  do (voyager-poll-engine eng)
                     (sleep 0.01)))
          eng)))))

(defun voyager-stop-engine (&optional (engine *voyager-engine*))
  "Cleanly shut down WEB-ENGINE and its out-of-process voyager-wpe companion daemon."
  (when engine
    (when (and (web-engine-connected-p engine) (not (web-engine-mock-p engine)))
      (ignore-errors (voyager-send-command engine :shutdown)))
    (setf (web-engine-connected-p engine) nil)
    (when (web-engine-socket engine)
      (ignore-errors (sock:socket-close (web-engine-socket engine)))
      (setf (web-engine-socket engine) nil
            (web-engine-fd engine) -1))
    (when (web-engine-process engine)
      (ignore-errors (sb-ext:process-kill (web-engine-process engine) 15))
      (ignore-errors (sb-ext:process-wait (web-engine-process engine)))
      (setf (web-engine-process engine) nil))
    (when (and (web-engine-sock-path engine) (probe-file (web-engine-sock-path engine)))
      (ignore-errors (delete-file (web-engine-sock-path engine))))
    (when (eq engine *voyager-engine*)
      (setf *voyager-engine* nil)))
  (values))

;;; ---------------------------------------------------------------------------
;;; Nonce-Authenticated Embedded Surface Claimer (Tier 1 Generic Hook)
;;; ---------------------------------------------------------------------------

(defun %parse-voyager-surface-tag (tag expected-token)
  "If TAG matches \"voyager:<expected-token>:<tab-id>\", return integer TAB-ID, else NIL."
  (when (and (stringp tag) (stringp expected-token) (plusp (length expected-token)))
    (let ((prefix (format nil "voyager:~A:" expected-token)))
      (when (and (> (length tag) (length prefix))
                 (string= tag prefix :end1 (length prefix)))
        (parse-integer tag :start (length prefix) :junk-allowed nil)))))

(defun %voyager-claim-embedded-surface (engine entry)
  "Tier 1 claimer predicate: claims foreign surfaces tagged with Voyager's session nonce."
  (declare (ignore engine))
  (let ((veng *voyager-engine*))
    (when (and veng (web-engine-connected-p veng))
      (let* ((tok (web-engine-surface-token veng))
             (tab-id (or (%parse-voyager-surface-tag (wm:surface-entry-app-id entry) tok)
                         (%parse-voyager-surface-tag (wm:surface-entry-title entry) tok))))
        (when tab-id
          (let ((tab (voyager-find-tab tab-id)))
            (when tab
              (setf (web-tab-surface-id tab) (wm:surface-entry-id entry))
              (when (boundp '*voyager-windows*)
                (dolist (w (symbol-value '*voyager-windows*))
                  (when (fboundp '%voyager-sync-embedded-surface)
                    (ignore-errors (funcall '%voyager-sync-embedded-surface w)))
                  (when (fboundp '%voyager-mark-dirty)
                    (ignore-errors (funcall '%voyager-mark-dirty w)))))))
          t)))))
