(in-package #:generix.async)

(defun make-async-channel ()
  "Return a fresh mailbox. A channel is a symbol whose global value is its pending list."
  (let ((channel (make-symbol "ASYNC-CHANNEL")))
    (setf (symbol-value channel) nil)
    channel))

(defun channel-post (channel value)
  "Publish VALUE to CHANNEL. Values, including NIL, arrive in FIFO order."
  (sb-vm:without-arena
    (sb-ext:atomic-push value (symbol-value channel)))
  value)

(defun channel-drain (channel)
  "Detach pending messages in FIFO order. An empty drain allocates nothing."
  (loop for head = (symbol-value channel)
        while head
        when (eq head (sb-ext:compare-and-swap (symbol-value channel) head nil))
          return (nreverse head)))

(defun submit-async-job (function &key (name "Generix async job") channel timeout)
  "Start FUNCTION on a worker and return its thread. An optional CHANNEL receives
(:OK . multiple-values) or (:ERROR condition). TIMEOUT is in seconds."
  (sb-thread:make-thread
   (lambda ()
     (let ((reply (handler-case
                      (cons :ok (multiple-value-list
                                 (if timeout (sb-ext:with-timeout timeout (funcall function))
                                     (funcall function))))
                    (serious-condition (condition) (list :error condition)))))
       (when channel (channel-post channel reply))
       reply))
   :name name))

(defstruct (capture (:constructor make-capture (stream limit)))
  stream limit
  (bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  eof truncated)

(defun read-command-pipe (capture scratch)
  "Drain one ready chunk, discarding excess bytes while the child is writing."
  (unless (capture-eof capture)
    (let ((fd (sb-sys:fd-stream-fd (capture-stream capture))))
      (when (sb-unix:unix-simple-poll fd :input 0)
        (multiple-value-bind (count errno)
            (sb-sys:with-pinned-objects (scratch)
              (sb-unix:unix-read fd (sb-sys:vector-sap scratch) (length scratch)))
          (cond ((null count)
                 (unless (= errno sb-unix:eintr) (error "Cannot read subprocess pipe (errno ~D)" errno)))
                ((zerop count) (setf (capture-eof capture) t) nil)
                (t
                 (let* ((bytes (capture-bytes capture)) (start (length bytes))
                        (limit (capture-limit capture)) (end (min limit (+ start count))))
                   (when (> (+ start count) limit) (setf (capture-truncated capture) t))
                   (when (> end (array-total-size bytes))
                     (adjust-array bytes (min limit (max end (* 2 (array-total-size bytes))))))
                   (setf (fill-pointer bytes) end)
                   (replace bytes scratch :start1 start :end1 end)
                   t))))))))

(defun captured-text (capture)
  (sb-ext:octets-to-string (capture-bytes capture)
                           :external-format '(:utf-8 :replacement #\Replacement_Character)))

;;; An installed desktop is started with settings meant for itself: its own SBCL
;;; core, source copies, libraries and display backend. A program the user starts
;;; from it must not inherit them. With them a plain `sbcl` dies on a core built for
;;; another runtime, builds read the desktop's sources in place of the checkout
;;; beside them, and a nested Generix asks for the real display.

(defparameter *desktop-mode-settings*
  '("GENERIX_HAL_BACKEND" "GENERIX_WL_BRIDGE" "LILAC_WORLD_TRIAL")
  "Environment settings that choose how this desktop itself runs.")

(defparameter *desktop-path-settings*
  '("SBCL_HOME" "LD_LIBRARY_PATH" "GENERIX_DIR" "GENERIX_ROOT" "CL_SIDE2_DIR" "GLISP_DIR"
    "LILAC_OS_DIR")
  "Environment settings that are the desktop's own while they point into its generation.")

(defun desktop-only-settings (&key (environment (sb-ext:posix-environ)) keep)
  "Return the names in ENVIRONMENT, a list of NAME=value strings, that a program the user
starts must not inherit from the desktop. A path is the desktop's own only when it points into
LILAC_GENERATION_DIR, so one the user set stays. KEEP lists NAME=value strings the caller sets
for the program itself, and those names are left out."
  (labels ((value (name strings)
             (dolist (entry strings)
               (let ((end (length name)))
                 (when (and (> (length entry) end) (char= #\= (char entry end))
                            (string= name entry :end2 end))
                   (return (subseq entry (1+ end)))))))
           (ours-p (name generation)
             (let ((text (value name environment)))
               (and text (search generation text)))))
    (let ((generation (string-right-trim "/" (or (value "LILAC_GENERATION_DIR" environment) ""))))
      (remove-if (lambda (name) (value name keep))
                 (append (remove-if-not (lambda (name) (value name environment))
                                        *desktop-mode-settings*)
                         (when (plusp (length generation))
                           (remove-if-not (lambda (name)
                                            (ours-p name (concatenate 'string generation "/")))
                                          *desktop-path-settings*)))))))

(defun %build-child-environment (extra-env)
  "Return (VALUES ENV-LIST EPHEMERAL-STRINGS) merging EXTRA-ENV alist onto POSIX-ENVIRON.
Each entry is (KEY . VALUE) where VALUE is a string to set or NIL to unset KEY."
  (let ((keys (mapcar #'car extra-env))
        (ephemeral '())
        (result '()))
    (dolist (entry (sb-ext:posix-environ))
      (let* ((eq-pos (position #\= entry))
             (key (if eq-pos (subseq entry 0 eq-pos) entry)))
        (unless (member key keys :test #'string=)
          (push entry result))))
    (dolist (pair extra-env)
      (destructuring-bind (key . val) pair
        (check-type key string)
        (when val
          (check-type val string)
          (let ((line (concatenate 'string key "=" val)))
            (push line ephemeral)
            (push line result)))))
    (values (nreverse result) ephemeral)))

(defun run-bounded-command (argv &key (timeout 30) (kill-after 1) input directory binary-output
                                      (output-limit (* 32 1024 1024)) (error-limit 65536)
                                      (ignore-error-status t) extra-env)
  "Run literal ARGV with optional UTF-8 stdin text and optional child-only EXTRA-ENV
alist ((KEY . VALUE-OR-NIL) ...). Return stdout, stderr, exit code and two
truncation flags. BINARY-OUTPUT returns stdout as octets, leaving stderr as
text. Limits count bytes per pipe. GNU timeout sends TERM after TIMEOUT seconds
and KILL after KILL-AFTER more seconds."
  (check-type argv (cons string))
  (check-type timeout (integer 1))
  (check-type kill-after (integer 1))
  (check-type output-limit (integer 0))
  (check-type error-limit (integer 0))
  (let ((command (list* "timeout" "-k" (format nil "~D" kill-after) (format nil "~D" timeout) argv)))
    (multiple-value-bind (child-env ephemeral-env)
        (when extra-env (%build-child-environment extra-env))
      (unwind-protect
           (with-input-from-string (stdin (or input ""))
             (let ((process (if extra-env
                                (sb-ext:run-program (car command) (cdr command) :search t :wait nil
                                                    :directory directory :environment child-env
                                                    :input stdin :output :stream
                                                    :error :stream :external-format :utf-8)
                                (sb-ext:run-program (car command) (cdr command) :search t :wait nil
                                                    :directory directory :input stdin :output :stream
                                                    :error :stream :external-format :utf-8))))
               (unwind-protect
                    (let ((out (make-capture (sb-ext:process-output process) output-limit))
                          (err (make-capture (sb-ext:process-error process) error-limit))
                          (scratch (make-array 16384 :element-type '(unsigned-byte 8)))
                          (deadline (+ (get-internal-real-time)
                                       (* (+ timeout kill-after 1) internal-time-units-per-second))))
                      (unwind-protect
                           (progn
                             ;; Alternate pipes even when a child continuously fills one of them.
                             (loop for alive = (sb-ext:process-alive-p process)
                                   for stdout = (read-command-pipe out scratch)
                                   for stderr = (read-command-pipe err scratch)
                                   until (not (or alive stdout stderr))
                                   when (>= (get-internal-real-time) deadline) do (return)
                                   unless (or stdout stderr) do (sleep 0.005))
                             (let ((code (case (sb-ext:process-status process)
                                           (:exited (sb-ext:process-exit-code process))
                                           (:signaled (+ 128 (sb-ext:process-exit-code process)))
                                           (t 124))))
                               (unless (or (zerop code) ignore-error-status)
                                 (error 'uiop:subprocess-error :command command :code code :process process))
                               (values (if binary-output (capture-bytes out) (captured-text out)) (captured-text err) code
                                       (capture-truncated out) (capture-truncated err))))
                        (fill scratch 0)))
                 (when (sb-ext:process-alive-p process)
                   (sb-ext:process-kill process 9 :process-group)
                   (sb-ext:process-kill process 9)
                   (sb-ext:process-wait process))
                 (sb-ext:process-close process))))
        (dolist (line ephemeral-env)
          (fill line #\Nul))))))
