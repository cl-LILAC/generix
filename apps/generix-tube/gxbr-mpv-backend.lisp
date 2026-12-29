;;;; Out-of-process libmpv -> GXBR v2 video player backend (Option 1).
;;;;
;;;; Talks to build/generix-mpv (or <gen>/bin/generix-mpv) over an AF_UNIX
;;;; SOCK_STREAM control socket using 4-byte big-endian length-prefixed flat
;;;; S-expression plists, while generix-mpv streams decoded frames directly into
;;;; Tier 0 KMS over AF_UNIX SOCK_SEQPACKET GXBR v2 (zero-copy DMA-BUF on GPU
;;;; or persistent memfd SHM fallback).
;;;;
;;;; Works in Pure KMS (zero-Wayland) and :kms-bridge sessions alike, keeps one
;;;; persistent daemon alive across video switches (gapless reload, zero window
;;;; flicker), and allocates 0 bytes on idle player-poll-state calls.

(in-package #:generix.tube)

(defvar *gxbr-mpv-seq* 0)

(defvar *gxbr-mpv-last-error* nil
  "Last diagnostic captured when launching or communicating with generix-mpv, or NIL.")

(defun %gxbr-mpv-find-in-path (name)
  (let ((path (uiop:getenvp "PATH")))
    (when (and path (plusp (length path)))
      (loop for start = 0 then (1+ pos)
            for pos = (position #\: path :start start)
            for dir = (subseq path start pos)
            for cand = (and (plusp (length dir))
                            (concatenate 'string (string-right-trim "/" dir) "/" name))
            when (and cand (probe-file cand))
              return (namestring (truename cand))
            while pos))))

(defun find-generix-mpv-binary ()
  "Locate the standalone generix-mpv daemon binary, or return NIL if unavailable."
  (let* ((override (setting-value :generix-tube-gxbr-mpv-binary))
         (env-bin (uiop:getenvp "GENERIX_MPV_BIN"))
         (rt-env (uiop:getenvp "GENERIX_RUNTIME_DIR"))
         (rt-dir (and rt-env (plusp (length rt-env))
                      (uiop:ensure-directory-pathname rt-env)))
         (base-dir (ignore-errors (asdf:system-source-directory "generix")))
         (cwd (uiop:getcwd))
         (cands (remove-if-not
                 (lambda (p) (and (stringp p) (plusp (length p))))
                 (list override
                       env-bin
                       (and rt-dir (namestring (merge-pathnames "bin/generix-mpv" rt-dir)))
                       (and rt-dir (namestring (merge-pathnames "build/generix-mpv" rt-dir)))
                       (and base-dir (namestring (merge-pathnames "bin/generix-mpv" base-dir)))
                       (and base-dir (namestring (merge-pathnames "build/generix-mpv" base-dir)))
                       (namestring (merge-pathnames "bin/generix-mpv" cwd))
                       (namestring (merge-pathnames "build/generix-mpv" cwd))
                       (%gxbr-mpv-find-in-path "generix-mpv")
                       "/usr/local/bin/generix-mpv"
                       "/usr/bin/generix-mpv"))))
    (dolist (p cands nil)
      (let ((tru (ignore-errors (probe-file p))))
        (when tru
          (return (namestring tru)))))))

(defun %detect-tube-gxbr-socket ()
  (let ((s (and (boundp 'session:*active-session*) session:*active-session*)))
    (when (and s (fboundp 'hal:backend-bridge-socket))
      (let* ((be (session:session-backend s))
             (sock (and be (ignore-errors (hal:backend-bridge-socket be)))))
        (when (and (stringp sock) (plusp (length sock)) (probe-file sock))
          sock)))))

(defun %gxbr-mpv-monotonic-ms ()
  (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun %gxbr-mpv-random-token ()
  (let ((pid (sb-posix:getpid))
        (seq (incf *gxbr-mpv-seq*))
        (rt (get-internal-real-time)))
    (format nil "~(~8,'0X~4,'0X~4,'0X~)"
            (logand rt #xFFFFFFFF)
            (logand pid #xFFFF)
            (logand seq #xFFFF))))

(defun %gxbr-mpv-log-path ()
  (namestring (merge-pathnames "generix-mpv.log" (%tube-runtime-dir))))

(defun %gxbr-mpv-read-log-tail (&optional (max-bytes 1024))
  (let ((path (%gxbr-mpv-log-path)))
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

(defun %gxbr-mpv-escape-string (s)
  (with-output-to-string (out)
    (write-char #\" out)
    (when (stringp s)
      (loop for ch across s do
        (case ch
          (#\\ (write-string "\\\\" out))
          (#\" (write-string "\\\"" out))
          (#\Newline (write-string "\\n" out))
          (#\Return (write-string "\\r" out))
          (#\Tab (write-string "\\t" out))
          (otherwise (write-char ch out)))))
    (write-char #\" out)))

(defun %gxbr-mpv-format-sexp (op &rest kv)
  (with-output-to-string (out)
    (write-char #\( out)
    (format out ":~(~A~)" op)
    (loop for (k v) on kv by #'cddr do
      (format out " :~(~A~) " k)
      (cond
        ((null v) (write-string "nil" out))
        ((eq v t) (write-string "t" out))
        ((stringp v) (write-string (%gxbr-mpv-escape-string v) out))
        ((integerp v) (format out "~D" v))
        ((floatp v) (format out "~,3F" v))
        ((keywordp v) (format out ":~(~A~)" v))
        ((listp v)
         (write-char #\( out)
         (loop for item in v
               for first = t then nil do
                 (unless first (write-char #\Space out))
                 (if (stringp item)
                     (write-string (%gxbr-mpv-escape-string item) out)
                     (format out "~S" item)))
         (write-char #\) out))
        (t (write-string (%gxbr-mpv-escape-string (princ-to-string v)) out))))
    (write-char #\) out)))

(defclass gxbr-mpv-backend (video-player-backend)
  ((binary-path :initarg :binary-path :initform nil :accessor gxbr-mpv-binary-path)
   (gxbr-sock-path :initarg :gxbr-sock-path :initform nil :accessor gxbr-mpv-gxbr-sock-path)
   (headless-p :initarg :headless-p :initform nil :accessor gxbr-mpv-headless-p)
   (no-audio-p :initarg :no-audio-p :initform nil :accessor gxbr-mpv-no-audio-p)
   (force-shm-p :initarg :force-shm-p :initform nil :accessor gxbr-mpv-force-shm-p)
   (process :initform nil :accessor gxbr-mpv-process)
   (ctrl-sock-path :initform nil :accessor gxbr-mpv-ctrl-sock-path)
   (socket :initform nil :accessor gxbr-mpv-socket)
   (fd :initform -1 :accessor gxbr-mpv-fd)
   (connected-p :initform nil :accessor gxbr-mpv-connected-p)
   (surface-token :initform "" :accessor gxbr-mpv-surface-token)
   (surface-tag :initform "" :accessor gxbr-mpv-surface-tag)
   (surface-id :initform 0 :accessor gxbr-mpv-surface-id)
   (embedded-p :initform t :accessor gxbr-mpv-embedded-p)
   (fullscreen-p :initform nil :accessor gxbr-mpv-fullscreen-p)
   (render-mode :initform :none :accessor gxbr-mpv-render-mode)
   (version :initform "" :accessor gxbr-mpv-version)
   (width :initarg :width :initform 854 :accessor gxbr-mpv-width)
   (height :initarg :height :initform 480 :accessor gxbr-mpv-height)
   (chapters-file :initform nil :accessor gxbr-mpv-chapters-file)
   (frames-rendered :initform 0 :accessor gxbr-mpv-frames-rendered)
   (last-top-rgb :initform 0 :accessor gxbr-mpv-last-top-rgb)
   (last-bot-rgb :initform 0 :accessor gxbr-mpv-last-bot-rgb)
   (sub-vis-p :initform nil :accessor gxbr-mpv-sub-vis-p)
   (has-sub-p :initform nil :accessor gxbr-mpv-has-sub-p)
   ;; Pre-allocated buffers for strict 0 B idle polling
   (rx-scratch :initform (make-array 4096 :element-type '(unsigned-byte 8))
               :reader gxbr-mpv-rx-scratch)
   (rx-buf :initform (make-array 8192 :element-type '(unsigned-byte 8)
                                 :fill-pointer 0 :adjustable t)
           :reader gxbr-mpv-rx-buf))
  (:default-initargs :name "generix-mpv (GXBR v2)")
  (:documentation "Out-of-process libmpv video backend streaming zero-copy DMA-BUF or memfd SHM over GXBR v2."))

(dolist (entry
         '((gxbr-mpv-version . "Return the libmpv version string reported by generix-mpv.")
           (gxbr-mpv-frames-rendered . "Return the total video frames rendered by generix-mpv.")
           (gxbr-mpv-last-top-rgb . "Return the sampled upper-half 24-bit RGB pixel in SHM/headless mode.")
           (gxbr-mpv-last-bot-rgb . "Return the sampled lower-half 24-bit RGB pixel in SHM/headless mode.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

(defmethod player-surface-tag ((b gxbr-mpv-backend))
  (let ((tag (gxbr-mpv-surface-tag b)))
    (and (stringp tag) (plusp (length tag)) tag)))

(defmethod player-surface-id ((b gxbr-mpv-backend))
  (or (gxbr-mpv-surface-id b) 0))

(defmethod (setf player-surface-id) (sid (b gxbr-mpv-backend))
  (setf (gxbr-mpv-surface-id b) (if (integerp sid) sid 0)))

(defmethod player-embedded-p ((b gxbr-mpv-backend))
  (not (null (gxbr-mpv-embedded-p b))))

(defmethod (setf player-embedded-p) (flag (b gxbr-mpv-backend))
  (setf (gxbr-mpv-embedded-p b) (not (null flag))))

(defmethod player-fullscreen-p ((b gxbr-mpv-backend))
  (not (null (gxbr-mpv-fullscreen-p b))))

(defmethod (setf player-fullscreen-p) (flag (b gxbr-mpv-backend))
  (setf (gxbr-mpv-fullscreen-p b) (not (null flag))))

(defmethod player-render-mode ((b gxbr-mpv-backend))
  (gxbr-mpv-render-mode b))

(defun %gxbr-mpv-send-raw (b sexp)
  (when (and (gxbr-mpv-connected-p b) (>= (gxbr-mpv-fd b) 0))
    (let* ((payload (sb-ext:string-to-octets sexp :external-format :utf-8))
           (len (length payload))
           (frame (make-array (+ 4 len) :element-type '(unsigned-byte 8))))
      (setf (aref frame 0) (ldb (byte 8 24) len)
            (aref frame 1) (ldb (byte 8 16) len)
            (aref frame 2) (ldb (byte 8 8) len)
            (aref frame 3) (ldb (byte 8 0) len))
      (replace frame payload :start1 4)
      (handler-case
          (let ((fd (gxbr-mpv-fd b))
                (off 0)
                (total (length frame)))
            (sb-sys:with-pinned-objects (frame)
              (let ((base (sb-sys:vector-sap frame)))
                (loop while (< off total) do
                  (let ((n (sb-posix:write fd (sb-sys:sap+ base off) (- total off))))
                    (when (<= n 0) (return-from %gxbr-mpv-send-raw nil))
                    (incf off n)))))
            t)
        (error ()
          (%gxbr-mpv-handle-disconnect b)
          nil)))))

(defun %gxbr-mpv-send (b op &rest kv)
  (%gxbr-mpv-send-raw b (apply #'%gxbr-mpv-format-sexp op kv)))

(defun %gxbr-mpv-handle-disconnect (b)
  (when (gxbr-mpv-connected-p b)
    (setf (gxbr-mpv-connected-p b) nil)
    (when (gxbr-mpv-socket b)
      (ignore-errors (sb-bsd-sockets:socket-close (gxbr-mpv-socket b)))
      (setf (gxbr-mpv-socket b) nil
            (gxbr-mpv-fd b) -1))
    (setf (player-alive-p b) nil
          (player-playing-p b) nil
          (gxbr-mpv-surface-id b) 0)
    (let ((tail (%gxbr-mpv-read-log-tail 240)))
      (setf *gxbr-mpv-last-error* (or tail "generix-mpv disconnected")
            (player-status-text b) "generix-mpv disconnected"))))

(defun %gxbr-mpv-ensure-daemon (b)
  (when (and (gxbr-mpv-connected-p b)
             (%process-alive-p (gxbr-mpv-process b)))
    (return-from %gxbr-mpv-ensure-daemon (values t nil)))
  ;; Tear down any stale connection first
  (player-shutdown b)
  (let* ((bin (or (gxbr-mpv-binary-path b) (find-generix-mpv-binary)))
         (gxbr (unless (gxbr-mpv-headless-p b)
                 (or (gxbr-mpv-gxbr-sock-path b) (%detect-tube-gxbr-socket))))
         (tok (%gxbr-mpv-random-token))
         (ctrl-sock (namestring
                     (merge-pathnames (format nil "generix-mpv-~D-~D.sock"
                                              (sb-posix:getpid) (incf *gxbr-mpv-seq*))
                                      (%tube-runtime-dir))))
         (log-path (%gxbr-mpv-log-path))
         (use-shm (or (gxbr-mpv-force-shm-p b) (setting-value :generix-tube-gxbr-shm-p))))
    (unless (and bin (probe-file bin))
      (setf *gxbr-mpv-last-error* "generix-mpv binary not found")
      (return-from %gxbr-mpv-ensure-daemon (values nil *gxbr-mpv-last-error*)))
    (when (probe-file ctrl-sock)
      (ignore-errors (delete-file ctrl-sock)))
    (let ((args (append
                 (list "--control-sock" ctrl-sock
                       "--token" tok
                       "--width" (format nil "~D" (max 32 (gxbr-mpv-width b)))
                       "--height" (format nil "~D" (max 32 (gxbr-mpv-height b))))
                 (cond
                   ((gxbr-mpv-headless-p b) (list "--headless"))
                   ((and (stringp gxbr) (plusp (length gxbr))) (list "--gxbr-sock" gxbr))
                   (t (list "--headless")))
                 (when use-shm (list "--shm"))
                 (when (gxbr-mpv-no-audio-p b) (list "--no-audio")))))
      (handler-case
          (let ((proc (sb-ext:run-program bin args :search nil :wait nil
                                          :input nil
                                          :output log-path :if-output-exists :append
                                          :error log-path :if-error-exists :append)))
            (setf (gxbr-mpv-process b) proc
                  (gxbr-mpv-ctrl-sock-path b) ctrl-sock
                  (gxbr-mpv-surface-token b) tok
                  (gxbr-mpv-surface-tag b) (format nil "generix-mpv:~A:1" tok))
            ;; Wait boundedly (up to 3s) for control socket to accept connections
            (let ((deadline (+ (%gxbr-mpv-monotonic-ms) 3000))
                  (sock nil))
              (loop while (< (%gxbr-mpv-monotonic-ms) deadline) do
                (unless (%process-alive-p proc)
                  (return))
                (when (probe-file ctrl-sock)
                  (handler-case
                      (let ((s (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
                        (sb-bsd-sockets:socket-connect s ctrl-sock)
                        (setf (sb-bsd-sockets:non-blocking-mode s) t
                              sock s)
                        (return))
                    (error () nil)))
                (sleep 0.015))
              (unless sock
                (let ((tail (%gxbr-mpv-read-log-tail 300)))
                  (player-shutdown b)
                  (setf *gxbr-mpv-last-error*
                        (format nil "generix-mpv failed to start~@[: ~A~]"
                                (and (plusp (length tail)) tail)))
                  (return-from %gxbr-mpv-ensure-daemon (values nil *gxbr-mpv-last-error*))))
              (setf (gxbr-mpv-socket b) sock
                    (gxbr-mpv-fd b) (sb-bsd-sockets:socket-file-descriptor sock)
                    (gxbr-mpv-connected-p b) t
                    (fill-pointer (gxbr-mpv-rx-buf b)) 0
                    *gxbr-mpv-last-error* nil)
              (%gxbr-mpv-send b :hello :version 1 :surface-token tok)
              ;; Drain initial :ready handshake
              (let ((rdead (+ (%gxbr-mpv-monotonic-ms) 1500)))
                (loop while (and (< (%gxbr-mpv-monotonic-ms) rdead)
                                 (zerop (length (gxbr-mpv-version b))))
                      do (player-poll-state b)
                         (sleep 0.01)))
              (values t nil)))
        (error (e)
          (setf *gxbr-mpv-last-error* (format nil "Failed to launch ~A: ~A" bin e))
          (values nil *gxbr-mpv-last-error*))))))

(defun %gxbr-mpv-handle-event (b ev)
  (when (consp ev)
    (let ((op (first ev))
          (args (rest ev)))
      (case op
        (:ready
         (let ((ver (getf args :version))
               (rm (getf args :render-mode))
               (tag (getf args :surface-tag)))
           (when (stringp ver) (setf (gxbr-mpv-version b) ver))
           (when (keywordp rm) (setf (gxbr-mpv-render-mode b) rm))
           (when (and (stringp tag) (plusp (length tag)))
             (setf (gxbr-mpv-surface-tag b) tag))))
        (:state
         (let ((playing (getf args :playing))
               (idle (getf args :idle))
               (pos (getf args :pos))
               (dur (getf args :dur))
               (vol (getf args :vol))
               (muted (getf args :muted))
               (speed (getf args :speed))
               (loop-p (getf args :loop))
               (sub-vis (getf args :sub-vis))
               (has-sub (getf args :has-sub))
               (frames (getf args :frames))
               (top-rgb (getf args :top-rgb))
               (bot-rgb (getf args :bot-rgb))
               (rm (getf args :render-mode)))
           (setf (player-playing-p b) (not (null playing))
                 (player-alive-p b) (and (gxbr-mpv-connected-p b) (not idle)))
           (when (numberp pos) (setf (player-position-sec b) (float pos 1.0f0)))
           (when (and (numberp dur) (> dur 0.0)) (setf (player-duration-sec b) (float dur 1.0f0)))
           (when (numberp vol) (setf (player-volume b) (float vol 1.0f0)))
           (setf (player-muted-p b) (not (null muted)))
           (when (and (numberp speed) (> speed 0.0)) (setf (player-speed b) (float speed 1.0f0)))
           (setf (player-repeat-p b) (not (null loop-p))
                 (gxbr-mpv-sub-vis-p b) (not (null sub-vis))
                 (gxbr-mpv-has-sub-p b) (not (null has-sub)))
           (when (integerp frames) (setf (gxbr-mpv-frames-rendered b) frames))
           (when (integerp top-rgb) (setf (gxbr-mpv-last-top-rgb b) top-rgb))
           (when (integerp bot-rgb) (setf (gxbr-mpv-last-bot-rgb b) bot-rgb))
           (when (keywordp rm) (setf (gxbr-mpv-render-mode b) rm))
           (setf (player-status-text b)
                 (cond
                   (idle "Idle")
                   (playing (format nil "Playing (~A)" (string-upcase (symbol-name (gxbr-mpv-render-mode b)))))
                   (t (format nil "Paused (~A)" (string-upcase (symbol-name (gxbr-mpv-render-mode b)))))))))
        (:eof
         (let ((reason (getf args :reason)))
           (when (equal reason "eof")
             (setf (player-playing-p b) nil
                   (player-alive-p b) nil
                   (player-status-text b) "Finished"))))
        (:error
         (let ((msg (getf args :message)))
           (when (stringp msg)
             (setf *gxbr-mpv-last-error* msg
                   (player-status-text b) msg))))))))

(defun %gxbr-mpv-read-nonblocking (fd scratch)
  "Zero-allocation non-blocking read from FD into SCRATCH.
Returns: bytes read (>0), :eagain (0 bytes available), :eof (0), or :error."
  (declare (type fixnum fd)
           (type (simple-array (unsigned-byte 8) (*)) scratch))
  (sb-sys:with-pinned-objects (scratch)
    (let ((rc (sb-alien:alien-funcall
               (sb-alien:extern-alien "read"
                                      (sb-alien:function sb-alien:long
                                                         sb-alien:int
                                                         sb-alien:system-area-pointer
                                                         sb-alien:unsigned-long))
               fd (sb-sys:vector-sap scratch) (length scratch))))
      (cond
        ((> rc 0) rc)
        ((= rc 0) :eof)
        (t
         (let ((err (sb-alien:get-errno)))
           (if (or (= err sb-posix:eagain) (= err sb-posix:ewouldblock) (= err sb-posix:eintr))
               :eagain
               :error)))))))

(defmethod player-poll-state ((b gxbr-mpv-backend))
  (unless (and (gxbr-mpv-connected-p b) (>= (gxbr-mpv-fd b) 0))
    (return-from player-poll-state nil))
  (let ((fd (gxbr-mpv-fd b))
        (scratch (gxbr-mpv-rx-scratch b))
        (rx (gxbr-mpv-rx-buf b)))
    (loop
      (let ((n (%gxbr-mpv-read-nonblocking fd scratch)))
        (cond
          ((eq n :eagain) (return))
          ((or (eq n :eof) (eq n :error))
           (%gxbr-mpv-handle-disconnect b)
           (return-from player-poll-state nil))
          ((and (integerp n) (> n 0))
           (let ((old (fill-pointer rx)))
             (when (> (+ old n) (array-total-size rx))
               (adjust-array rx (max (* 2 (array-total-size rx)) (+ old n))))
             (setf (fill-pointer rx) (+ old n))
             (replace rx scratch :start1 old :end2 n))
           ;; Process all complete 4-byte length-prefixed S-expr frames
           (loop while (>= (fill-pointer rx) 4) do
             (let ((flen (+ (ash (aref rx 0) 24)
                            (ash (aref rx 1) 16)
                            (ash (aref rx 2) 8)
                            (aref rx 3))))
               (when (> (+ 4 flen) (fill-pointer rx))
                 (return))
               (let* ((str (ignore-errors
                             (sb-ext:octets-to-string rx :external-format :utf-8
                                                      :start 4 :end (+ 4 flen))))
                      (ev (and str
                               (let ((*read-eval* nil)
                                     (*package* (find-package :cl)))
                                 (ignore-errors (read-from-string str))))))
                 (let ((rem (- (fill-pointer rx) (+ 4 flen))))
                   (when (> rem 0)
                     (replace rx rx :start1 0 :start2 (+ 4 flen) :end2 (fill-pointer rx)))
                   (setf (fill-pointer rx) rem))
                 (when ev (%gxbr-mpv-handle-event b ev))))))))))
  (player-alive-p b))

(defun %gxbr-mpv-header-list (headers)
  (let ((out nil))
    (dolist (pair headers (nreverse out))
      (when (and (consp pair) (stringp (car pair)) (stringp (cdr pair))
                 (not (string-equal (car pair) "User-Agent")))
        (push (format nil "~A: ~A" (car pair) (cdr pair)) out)))))

(defmethod player-start-video ((b gxbr-mpv-backend) stream &key (preset :1080p) (start-sec 0.0) title)
  (let* ((entry (tube-stream-preset stream preset))
         (vurl (and entry (or (getf entry :video-url) (getf entry :url))))
         (aurl (and entry (getf entry :audio-url)))
         (hdrs (and entry (getf entry :http-headers))))
    (unless (and (stringp vurl) (plusp (length vurl)))
      (setf (player-status-text b) "No playable stream URL in preset")
      (return-from player-start-video nil))
    (multiple-value-bind (ok err) (%gxbr-mpv-ensure-daemon b)
      (unless ok
        (setf (player-status-text b) (or err "generix-mpv unavailable"))
        (return-from player-start-video nil)))
    ;; Clean up previous temporary chapters file
    (when (and (gxbr-mpv-chapters-file b) (probe-file (gxbr-mpv-chapters-file b)))
      (ignore-errors (delete-file (gxbr-mpv-chapters-file b)))
      (setf (gxbr-mpv-chapters-file b) nil))
    (let* ((chap-file (%write-ffmetadata-chapters (tube-stream-chapters stream)))
           (display-title (or title (tube-stream-title stream) (tube-stream-video-id stream) "Generix Tube"))
           (ua (%mpv-user-agent hdrs))
           (hlist (%gxbr-mpv-header-list hdrs)))
      (setf (gxbr-mpv-chapters-file b) chap-file
            (gxbr-mpv-has-sub-p b) nil
            (gxbr-mpv-sub-vis-p b) nil
            (player-current-video-id b) (tube-stream-video-id stream)
            (player-current-title b) display-title
            (player-duration-sec b) (float (or (tube-stream-duration-sec stream) 0.0) 1.0f0)
            (player-position-sec b) (float (max 0.0 (or start-sec 0.0)) 1.0f0)
            (player-alive-p b) t
            (player-playing-p b) t
            (player-status-text b)
            (format nil "Playing (~A)" (string-upcase (symbol-name (gxbr-mpv-render-mode b)))))
      (player-set-subtitle-style b
                                 :size (setting-value :generix-tube-sub-size)
                                 :color (setting-value :generix-tube-sub-color)
                                 :bg-color (setting-value :generix-tube-sub-bg-color)
                                 :border-color (setting-value :generix-tube-sub-border-color)
                                 :border-size (setting-value :generix-tube-sub-border-size)
                                 :pos (setting-value :generix-tube-sub-pos)
                                 :font (setting-value :generix-tube-sub-font))
      (%gxbr-mpv-send b :load
                      :url vurl
                      :audio-url aurl
                      :title display-title
                      :start (float (max 0.0 (or start-sec 0.0)) 1.0d0)
                      :volume (float (player-volume b) 1.0d0)
                      :muted (player-muted-p b)
                      :speed (float (player-speed b) 1.0d0)
                      :loop (player-repeat-p b)
                      :chapters-file chap-file
                      :user-agent ua
                      :headers hlist)
      t)))

(defmethod player-play-pause ((b gxbr-mpv-backend))
  (when (gxbr-mpv-connected-p b)
    (%gxbr-mpv-send b :toggle-pause)
    (setf (player-playing-p b) (not (player-playing-p b))))
  (player-playing-p b))

(defmethod player-seek ((b gxbr-mpv-backend) seconds &key relative-p)
  (when (gxbr-mpv-connected-p b)
    (%gxbr-mpv-send b :seek :seconds (float seconds 1.0d0) :relative (not (null relative-p)))
    (setf (player-position-sec b)
          (max 0.0f0 (if relative-p
                         (+ (player-position-sec b) (float seconds 1.0f0))
                         (float seconds 1.0f0)))))
  (player-position-sec b))

(defmethod player-set-speed ((b gxbr-mpv-backend) speed)
  (let ((sp (max 0.25f0 (min 4.0f0 (float speed 1.0f0)))))
    (setf (player-speed b) sp)
    (when (gxbr-mpv-connected-p b)
      (%gxbr-mpv-send b :set-speed :value (float sp 1.0d0)))
    sp))

(defmethod player-set-volume ((b gxbr-mpv-backend) percent)
  (let ((v (max 0.0f0 (min 130.0f0 (float percent 1.0f0)))))
    (setf (player-volume b) v)
    (when (gxbr-mpv-connected-p b)
      (%gxbr-mpv-send b :set-volume :value (float v 1.0d0)))
    v))

(defmethod player-toggle-mute ((b gxbr-mpv-backend))
  (let ((next (not (player-muted-p b))))
    (setf (player-muted-p b) next)
    (when (gxbr-mpv-connected-p b)
      (%gxbr-mpv-send b :set-mute :value next))
    next))

(defmethod player-toggle-repeat ((b gxbr-mpv-backend))
  (let ((next (not (player-repeat-p b))))
    (setf (player-repeat-p b) next)
    (when (gxbr-mpv-connected-p b)
      (%gxbr-mpv-send b :set-loop :value next))
    next))

(defmethod player-toggle-captions ((b gxbr-mpv-backend))
  (let ((next (not (gxbr-mpv-sub-vis-p b))))
    (setf (gxbr-mpv-sub-vis-p b) next)
    (when (gxbr-mpv-connected-p b)
      (%gxbr-mpv-send b :set-sub-vis :value next))
    next))

(defmethod player-has-subtitle-p ((b gxbr-mpv-backend))
  (not (null (gxbr-mpv-has-sub-p b))))

(defmethod player-captions-visible-p ((b gxbr-mpv-backend))
  (and (gxbr-mpv-has-sub-p b) (not (null (gxbr-mpv-sub-vis-p b)))))

(defmethod player-load-subtitle ((b gxbr-mpv-backend) path &key (show-p t))
  (when (and (gxbr-mpv-connected-p b) (stringp path) (plusp (length path)))
    (setf (gxbr-mpv-has-sub-p b) t
          (gxbr-mpv-sub-vis-p b) (not (null show-p)))
    (%gxbr-mpv-send b :load-sub :path path :show (not (null show-p)))
    t))

(defmethod player-set-subtitle-style ((b gxbr-mpv-backend)
                                      &key size color bg-color border-color border-size pos font)
  (when (gxbr-mpv-connected-p b)
    (%gxbr-mpv-send b :set-sub-style
                    :size (when (numberp size) (float size 1.0d0))
                    :color (when (stringp color) color)
                    :bg-color (when (stringp bg-color) bg-color)
                    :border-color (when (stringp border-color) border-color)
                    :border-size (when (numberp border-size) (float border-size 1.0d0))
                    :pos (when (integerp pos) pos)
                    :font (when (stringp font) font)))
  (values))

(defmethod player-resize ((b gxbr-mpv-backend) width height)
  (let ((w (max 32 (truncate width)))
        (h (max 32 (truncate height))))
    (when (or (/= w (gxbr-mpv-width b)) (/= h (gxbr-mpv-height b)))
      (setf (gxbr-mpv-width b) w
            (gxbr-mpv-height b) h)
      (when (gxbr-mpv-connected-p b)
        (%gxbr-mpv-send b :resize :width w :height h))))
  (values))

(defmethod player-set-visible ((b gxbr-mpv-backend) visible-p)
  (when (gxbr-mpv-connected-p b)
    (%gxbr-mpv-send b :set-visible :visible (not (null visible-p))))
  (values))

(defmethod player-stop ((b gxbr-mpv-backend))
  ;; Keep the persistent generix-mpv daemon warm for instant next-video playback;
  ;; only stop the active stream! (Full teardown happens in player-shutdown on window close.)
  (when (gxbr-mpv-connected-p b)
    (%gxbr-mpv-send b :stop))
  (when (and (gxbr-mpv-chapters-file b) (probe-file (gxbr-mpv-chapters-file b)))
    (ignore-errors (delete-file (gxbr-mpv-chapters-file b)))
    (setf (gxbr-mpv-chapters-file b) nil))
  (setf (player-alive-p b) nil
        (player-playing-p b) nil
        (player-position-sec b) 0.0f0
        (player-status-text b) "Idle")
  t)

(defmethod player-shutdown ((b gxbr-mpv-backend))
  (when (gxbr-mpv-connected-p b)
    (ignore-errors (%gxbr-mpv-send b :shutdown)))
  (setf (gxbr-mpv-connected-p b) nil)
  (when (gxbr-mpv-socket b)
    (ignore-errors (sb-bsd-sockets:socket-close (gxbr-mpv-socket b)))
    (setf (gxbr-mpv-socket b) nil
          (gxbr-mpv-fd b) -1))
  (when (gxbr-mpv-process b)
    (ignore-errors (sb-ext:process-kill (gxbr-mpv-process b) 15))
    (ignore-errors (sb-ext:process-wait (gxbr-mpv-process b)))
    (setf (gxbr-mpv-process b) nil))
  (when (and (gxbr-mpv-ctrl-sock-path b) (probe-file (gxbr-mpv-ctrl-sock-path b)))
    (ignore-errors (delete-file (gxbr-mpv-ctrl-sock-path b)))
    (setf (gxbr-mpv-ctrl-sock-path b) nil))
  (when (and (gxbr-mpv-chapters-file b) (probe-file (gxbr-mpv-chapters-file b)))
    (ignore-errors (delete-file (gxbr-mpv-chapters-file b)))
    (setf (gxbr-mpv-chapters-file b) nil))
  (setf (player-alive-p b) nil
        (player-playing-p b) nil
        (gxbr-mpv-surface-id b) 0
        (gxbr-mpv-surface-tag b) ""
        (gxbr-mpv-version b) ""
        (player-status-text b) "Idle")
  t)

(defun make-default-tube-player ()
  "Select the best available Generix Tube playback backend.
Prefers GXBR-MPV-BACKEND (Option 1: zero-Wayland libmpv over GXBR v2) when the
generix-mpv daemon and a KMS GXBR bridge socket are available; otherwise falls
back seamlessly to MPV-IPC-BACKEND (Option 2: external mpv over JSON IPC)."
  (let ((pref (or (setting-value :generix-tube-player-backend) :auto)))
    (cond
      ((eq pref :mpv-ipc)
       (make-instance 'mpv-ipc-backend))
      ((eq pref :gxbr-mpv)
       (make-instance 'gxbr-mpv-backend))
      (t
       (let ((bin (find-generix-mpv-binary))
             (gxbr (%detect-tube-gxbr-socket)))
         (if (and bin gxbr)
             (make-instance 'gxbr-mpv-backend :binary-path bin :gxbr-sock-path gxbr)
             (make-instance 'mpv-ipc-backend)))))))
