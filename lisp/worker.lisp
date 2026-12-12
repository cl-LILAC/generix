(in-package #:generix.worker)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defvar *workers* nil
  "Active list of Layer 2 out-of-core SBCL-WORKER instances.")

(defvar *next-worker-id* 0)
(defvar *next-job-id* 0)

(defclass worker-eval-result ()
  ((job-id      :initarg :job-id      :initform 0  :accessor worker-eval-result-job-id)
   (worker-name :initarg :worker-name :initform "" :accessor worker-eval-result-worker-name)
   (expr        :initarg :expr        :initform "" :accessor worker-eval-result-expr)
   (ok-p        :initarg :ok-p        :initform nil :accessor worker-eval-result-ok-p)
   (value-str   :initarg :value-str   :initform "" :accessor worker-eval-result-value-str)
   (elapsed-ms  :initarg :elapsed-ms  :initform 0  :accessor worker-eval-result-elapsed-ms))
  (:documentation "Proxy presentation returned from an out-of-core Layer 2 SBCL worker."))

(defun make-worker-eval-result (&key (job-id 0) (worker-name "") (expr "")
                                     (ok-p nil) (value-str "") (elapsed-ms 0))
  (make-instance 'worker-eval-result
                 :job-id job-id
                 :worker-name worker-name
                 :expr expr
                 :ok-p ok-p
                 :value-str value-str
                 :elapsed-ms elapsed-ms))

(defclass sbcl-worker ()
  ((id              :initarg :id          :initform 0 :accessor worker-id)
   (name            :initarg :name        :initform "" :accessor worker-name)
   (pid             :initarg :pid         :initform 0 :accessor worker-pid)
   (status          :initarg :status      :initform :starting :accessor worker-status)
   (mode            :initarg :mode        :initform :bare :accessor worker-mode)
   (memory-mb       :initarg :memory-mb   :initform 128 :accessor worker-memory-mb)
   (socket-path     :initarg :socket-path :initform "" :accessor worker-socket-path)
   (process         :initarg :process     :initform nil :accessor worker-process)
   (server-sock     :initarg :server-sock :initform nil :accessor worker-server-sock)
   (client-sock     :initarg :client-sock :initform nil :accessor worker-client-sock)
   (stream          :initarg :stream      :initform nil :accessor worker-stream)
   (job-count       :initarg :job-count   :initform 0 :accessor worker-job-count)
   (pending-job-id  :initarg :pending-job-id :initform 0 :accessor worker-pending-job-id)
   (pending-expr    :initarg :pending-expr   :initform "" :accessor worker-pending-expr)
   (last-result     :initarg :last-result    :initform nil :accessor worker-last-result))
  (:documentation "Live Layer 2 isolated SBCL worker image (CLOS class for live slot evolution)."))

(defun %make-sbcl-worker (&rest initargs)
  (apply #'make-instance 'sbcl-worker initargs))

(defmethod present-object ((obj sbcl-worker))
  (values 'worker-handle
          (format nil "#<WORKER ~S pid=~D ~A>" (worker-name obj) (worker-pid obj) (worker-status obj))))

(defmethod present-object ((obj worker-eval-result))
  (values 'worker-result
          (format nil "#<WORKER-RESULT ~A => ~A (~Dms)>"
                  (worker-eval-result-worker-name obj)
                  (worker-eval-result-value-str obj)
                  (worker-eval-result-elapsed-ms obj))))

(defparameter *worker-bootstrap-code*
  "(let* ((args (member \"--worker-args\" sb-ext:*posix-argv* :test #'string=))
          (path (second args))
          (asd-path (third args))
          (sys-name (fourth args))
          (sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
     (when (and asd-path (> (length asd-path) 0) sys-name (> (length sys-name) 0))
       (ignore-errors
         (require :asdf)
         (let ((*standard-output* (make-broadcast-stream))
               (*error-output* (make-broadcast-stream)))
           (asdf:load-asd asd-path)
           (asdf:load-system sys-name))))
     (sb-bsd-sockets:socket-connect sock path)
     (let ((s (sb-bsd-sockets:socket-make-stream sock :input t :output t :buffering :line)))
       (write-line \"(:READY)\" s)
       (finish-output s)
       (loop for req = (read s nil :eof)
             until (eq req :eof)
             do (when (and (consp req) (eq (first req) :eval))
                  (let* ((jid (second req))
                         (expr-str (third req))
                         (pkg-name (fourth req))
                         (t0 (get-internal-real-time)))
                    (handler-case
                        (let* ((*package* (or (and pkg-name (find-package pkg-name))
                                              (find-package :cl-user)))
                               (pos 0)
                               (len (length expr-str))
                               (last-val nil))
                          (loop
                            (multiple-value-bind (form next-pos)
                                (read-from-string expr-str nil :%eof% :start pos)
                              (when (eq form :%eof%) (return))
                              (setf last-val (eval form)
                                    pos next-pos)
                              (when (>= pos len) (return))))
                          (let ((ms (truncate (* 1000 (- (get-internal-real-time) t0))
                                              internal-time-units-per-second)))
                            (prin1 (list :ok jid (prin1-to-string last-val) ms) s)
                            (terpri s)
                            (finish-output s)))
                      (error (c)
                        (let ((ms (truncate (* 1000 (- (get-internal-real-time) t0))
                                            internal-time-units-per-second)))
                          (prin1 (list :err jid (princ-to-string c) ms) s)
                          (terpri s)
                          (finish-output s)))))))))")

(defun list-workers ()
  (copy-list *workers*))

(defun spawn-worker (name &key (memory-mb 128) (mode :bare) asd-path preload-system)
  "Spawn an isolated sibling SBCL worker image sharing read-only core pages
with a bounded --dynamic-space-size MEMORY-MB over a Unix domain socket.
When MODE is :GENERIX (or PRELOAD-SYSTEM is given), preloads the ASDF system
inside the worker so package-aware sandbox compilation validates against real symbols."
  (let* ((id (incf *next-worker-id*))
         (resolved-asd (or asd-path
                           (when (or (eq mode :generix) preload-system)
                             (let ((p (ignore-errors (asdf:system-source-file :generix))))
                               (when p (namestring p))))))
         (resolved-sys (cond (preload-system (string-downcase (princ-to-string preload-system)))
                             ((eq mode :generix) "generix")
                             (t "")))
         (resolved-mem (if (and (eq mode :generix) (< memory-mb 256)) 256 memory-mb))
         (timeout-sec (if (> (length resolved-sys) 0) 15 5))
         (sock-path (format nil "/tmp/generix-worker-~D-~D-~D.sock"
                            (sb-posix:getpid) id (get-universal-time)))
         (srv (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (ignore-errors (delete-file sock-path))
    (sb-bsd-sockets:socket-bind srv sock-path)
    (sb-bsd-sockets:socket-listen srv 1)
    (setf (sb-bsd-sockets:non-blocking-mode srv) t)
    (let* ((sbcl-bin (or (and (boundp 'sb-ext:*runtime-pathname*)
                              sb-ext:*runtime-pathname*
                              (namestring sb-ext:*runtime-pathname*))
                         "sbcl"))
           (proc (sb-ext:run-program
                  sbcl-bin
                  (list "--dynamic-space-size" (princ-to-string resolved-mem)
                        "--noinform" "--non-interactive"
                        "--eval" "(require :sb-bsd-sockets)"
                        "--eval" "(require :asdf)"
                        "--eval" *worker-bootstrap-code*
                        "--end-toplevel-options"
                        "--worker-args" sock-path (or resolved-asd "") resolved-sys)
                  :search t :wait nil :output nil :error nil))
           (client (let ((deadline (+ (get-internal-real-time)
                                      (* timeout-sec internal-time-units-per-second))))
                     (loop while (< (get-internal-real-time) deadline) do
                       (let ((c (ignore-errors (sb-bsd-sockets:socket-accept srv))))
                         (when c (return c)))
                       (sleep 0.01)))))
      (unless client
        (ignore-errors (sb-ext:process-kill proc 9))
        (ignore-errors (sb-bsd-sockets:socket-close srv))
        (ignore-errors (delete-file sock-path))
        (error "Timed out waiting for SBCL worker ~A to connect on ~A" name sock-path))
      (let* ((stream (sb-bsd-sockets:socket-make-stream
                      client :input t :output t :buffering :line))
             (w (%make-sbcl-worker :id id
                                   :name name
                                   :pid (sb-ext:process-pid proc)
                                   :status :starting
                                   :mode (if (> (length resolved-sys) 0) :generix mode)
                                   :memory-mb resolved-mem
                                   :socket-path sock-path
                                   :process proc
                                   :server-sock srv
                                   :client-sock client
                                   :stream stream)))
        (let ((hello (read stream nil :eof)))
          (if (and (consp hello) (eq (first hello) :ready))
              (setf (worker-status w) :ready)
              (setf (worker-status w) :dead)))
        (push w *workers*)
        w))))

(defun worker-eval-in-package-async (worker expr-string &optional package-name)
  "Send EXPR-STRING to WORKER in PACKAGE-NAME without blocking the core desktop loop."
  (unless (eq (worker-status worker) :ready)
    (error "Worker ~A is not ready (status: ~S)" (worker-name worker) (worker-status worker)))
  (let ((jid (incf *next-job-id*))
        (s (worker-stream worker))
        (pkg (when package-name (string-upcase (princ-to-string package-name)))))
    (setf (worker-status worker) :busy
          (worker-pending-job-id worker) jid
          (worker-pending-expr worker) expr-string)
    (prin1 (list :eval jid expr-string pkg) s)
    (terpri s)
    (finish-output s)
    jid))

(defun worker-eval-async (worker expr-string)
  "Send EXPR-STRING to WORKER without blocking the core desktop loop."
  (worker-eval-in-package-async worker expr-string nil))

(defun worker-poll-result (worker)
  "Non-blocking poll for a completed worker result. Returns WORKER-EVAL-RESULT or NIL."
  (when (and (eq (worker-status worker) :busy) (worker-stream worker))
    (handler-case
        (when (listen (worker-stream worker))
          (let ((reply (read (worker-stream worker) nil :eof)))
            (cond
              ((eq reply :eof)
               (setf (worker-status worker) :dead)
               nil)
              ((and (consp reply) (member (first reply) '(:ok :err)))
               (let ((res (make-worker-eval-result
                           :job-id (second reply)
                           :worker-name (worker-name worker)
                           :expr (worker-pending-expr worker)
                           :ok-p (eq (first reply) :ok)
                           :value-str (third reply)
                           :elapsed-ms (fourth reply))))
                 (incf (worker-job-count worker))
                 (setf (worker-status worker) :ready
                       (worker-last-result worker) res)
                 res))
              (t nil))))
      (error ()
        (setf (worker-status worker) :dead)
        nil))))

(defun worker-eval-in-package-sync (worker expr-string package-name &key (timeout-sec 5.0))
  "Submit EXPR-STRING in PACKAGE-NAME to WORKER and wait up to TIMEOUT-SEC for its proxy result."
  (worker-eval-in-package-async worker expr-string package-name)
  (let ((deadline (+ (get-internal-real-time)
                     (truncate (* timeout-sec internal-time-units-per-second)))))
    (loop while (< (get-internal-real-time) deadline) do
      (let ((res (worker-poll-result worker)))
        (when res (return-from worker-eval-in-package-sync res)))
      (sleep 0.01))
    nil))

(defun worker-eval-sync (worker expr-string &key (timeout-sec 3.0))
  "Submit EXPR-STRING to WORKER and wait up to TIMEOUT-SEC for its proxy result."
  (worker-eval-in-package-sync worker expr-string nil :timeout-sec timeout-sec))

(defun kill-worker (worker)
  "Immediately SIGKILL a hung/misbehaving worker image with zero core desktop impact."
  (when (and worker (worker-process worker))
    (ignore-errors (sb-ext:process-kill (worker-process worker) 9))
    (ignore-errors (sb-ext:process-wait (worker-process worker)))
    (ignore-errors (sb-ext:process-close (worker-process worker)))
    (setf (worker-process worker) nil))
  (when (worker-stream worker)
    (ignore-errors (close (worker-stream worker)))
    (setf (worker-stream worker) nil))
  (when (worker-client-sock worker)
    (ignore-errors (sb-bsd-sockets:socket-close (worker-client-sock worker)))
    (setf (worker-client-sock worker) nil))
  (when (worker-server-sock worker)
    (ignore-errors (sb-bsd-sockets:socket-close (worker-server-sock worker)))
    (setf (worker-server-sock worker) nil))
  (when (and (worker-socket-path worker) (> (length (worker-socket-path worker)) 0))
    (ignore-errors (delete-file (worker-socket-path worker))))
  (setf (worker-status worker) :killed)
  worker)

(defun destroy-worker (worker)
  (kill-worker worker)
  (setf *workers* (delete worker *workers*))
  t)
