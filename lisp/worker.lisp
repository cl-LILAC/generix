(in-package #:lisp-de.worker)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defvar *workers* nil
  "Active list of Layer 2 out-of-core SBCL-WORKER instances.")

(defvar *next-worker-id* 0)
(defvar *next-job-id* 0)

(defstruct worker-eval-result
  (job-id 0 :type fixnum)
  (worker-name "" :type simple-string)
  (expr "" :type simple-string)
  (ok-p nil :type boolean)
  (value-str "" :type simple-string)
  (elapsed-ms 0 :type fixnum))

(defstruct (sbcl-worker (:constructor %make-sbcl-worker)
                        (:conc-name worker-))
  (id 0 :type fixnum)
  (name "" :type simple-string)
  (pid 0 :type fixnum)
  (status :starting :type symbol) ;; :ready :busy :killed :dead
  (memory-mb 128 :type fixnum)
  (socket-path "" :type simple-string)
  (process nil)
  (server-sock nil)
  (client-sock nil)
  (stream nil)
  (job-count 0 :type fixnum)
  (pending-job-id 0 :type fixnum)
  (pending-expr "" :type simple-string)
  (last-result nil))

(defparameter *worker-bootstrap-code*
  "(let* ((path (car (last sb-ext:*posix-argv*)))
          (sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
     (sb-bsd-sockets:socket-connect sock path)
     (let ((s (sb-bsd-sockets:socket-make-stream sock :input t :output t :buffering :line)))
       (write-line \"(:READY)\" s)
       (finish-output s)
       (loop for req = (read s nil :eof)
             until (eq req :eof)
             do (when (and (consp req) (eq (first req) :eval))
                  (let* ((jid (second req))
                         (expr-str (third req))
                         (t0 (get-internal-real-time)))
                    (handler-case
                        (let* ((form (read-from-string expr-str))
                               (val (eval form))
                               (ms (truncate (* 1000 (- (get-internal-real-time) t0))
                                             internal-time-units-per-second)))
                          (prin1 (list :ok jid (prin1-to-string val) ms) s)
                          (terpri s)
                          (finish-output s))
                      (error (c)
                        (let ((ms (truncate (* 1000 (- (get-internal-real-time) t0))
                                            internal-time-units-per-second)))
                          (prin1 (list :err jid (princ-to-string c) ms) s)
                          (terpri s)
                          (finish-output s)))))))))")

(defun list-workers ()
  (copy-list *workers*))

(defun spawn-worker (name &key (memory-mb 128))
  "Spawn an isolated sibling SBCL worker image sharing read-only core pages
with a bounded --dynamic-space-size MEMORY-MB over a Unix domain socket."
  (let* ((id (incf *next-worker-id*))
         (sock-path (format nil "/tmp/lisp-de-worker-~D-~D-~D.sock"
                            (sb-posix:getpid) id (get-universal-time)))
         (srv (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (ignore-errors (delete-file sock-path))
    (sb-bsd-sockets:socket-bind srv sock-path)
    (sb-bsd-sockets:socket-listen srv 1)
    (setf (sb-bsd-sockets:non-blocking-mode srv) t)
    (let* ((proc (sb-ext:run-program
                  "/usr/bin/sbcl"
                  (list "--dynamic-space-size" (princ-to-string memory-mb)
                        "--noinform" "--non-interactive"
                        "--eval" "(require :sb-bsd-sockets)"
                        "--eval" *worker-bootstrap-code*
                        "--end-toplevel-options" sock-path)
                  :wait nil :output nil :error nil))
           (client (let ((deadline (+ (get-internal-real-time)
                                      (* 5 internal-time-units-per-second))))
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
                                   :memory-mb memory-mb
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

(defun worker-eval-async (worker expr-string)
  "Send EXPR-STRING to WORKER without blocking the core desktop loop."
  (unless (eq (worker-status worker) :ready)
    (error "Worker ~A is not ready (status: ~S)" (worker-name worker) (worker-status worker)))
  (let ((jid (incf *next-job-id*))
        (s (worker-stream worker)))
    (setf (worker-status worker) :busy
          (worker-pending-job-id worker) jid
          (worker-pending-expr worker) expr-string)
    (prin1 (list :eval jid expr-string) s)
    (terpri s)
    (finish-output s)
    jid))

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

(defun worker-eval-sync (worker expr-string &key (timeout-sec 3.0))
  "Submit EXPR-STRING to WORKER and wait up to TIMEOUT-SEC for its proxy result."
  (worker-eval-async worker expr-string)
  (let ((deadline (+ (get-internal-real-time)
                     (truncate (* timeout-sec internal-time-units-per-second)))))
    (loop while (< (get-internal-real-time) deadline) do
      (let ((res (worker-poll-result worker)))
        (when res (return-from worker-eval-sync res)))
      (sleep 0.01))
    nil))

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
