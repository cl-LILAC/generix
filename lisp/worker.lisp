(in-package #:generix.worker)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defvar *workers* nil
  "Active list of Layer 2 out-of-core SBCL-WORKER instances.")

(defvar *next-worker-id* 0)
(defvar *next-job-id* 0)
(defvar *generation-executable* nil
  "The installed image sets this to its own absolute pathname at startup.
Leave NIL for source-based sessions. Never infer the executable from an
environment variable inherited by an unrelated Lisp process.")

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
   (process :initform nil :accessor worker-process)
   (lock :initform (sb-thread:make-mutex) :reader worker-lock)
   (wake :initform (sb-thread:make-semaphore) :reader worker-wake)
   (parked-generation :initform nil :accessor worker-parked-generation)
   (outgoing :initform nil :accessor worker-outgoing)
   (receiver :initform nil :accessor worker-receiver)
   (completion :initform nil :accessor worker-completion)
   (transport :initform nil :accessor worker-transport)
   (failure-reason :initform nil :accessor worker-failure-reason)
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

;;; The pipe carries length-prefixed character frames. User input/output streams
;;; are rebound in the evaluator. Only the transport touches the parent's pipes.
(defconstant +frame-limit+ 1048576)
(defconstant +source-limit+ 262144)
(defvar *workers-lock* (sb-thread:make-mutex))

(defun next-job-id ()
  (sb-thread:with-mutex (*workers-lock*) (incf *next-job-id*)))

(defun %write-frame (message stream)
  (let ((body (with-standard-io-syntax
                (let ((*print-readably* nil) (*print-pretty* nil))
                  (write-to-string message)))))
    (when (> (length body) +frame-limit+) (error "Worker frame too large"))
    (format stream "~6,'0X" (length body))
    (write-string body stream)
    (finish-output stream)))

(defparameter *wire-atoms*
  '(:eval :ready :ok :err :aborted :stop :resume :cancel :index :name :description
    :input :none :value :unsupported :message :time :owner :phase :condition :frames :source :evaluator))

(defun %decode-frame (body)
  ;; A child controls its output. Read only the protocol's tiny data grammar.
  ;; In particular, do not intern incoming tokens or dispatch Lisp reader macros.
  (with-standard-io-syntax
    (let ((*read-eval* nil) (pos 0) (size (length body)) (nodes 0))
      (labels ((peek () (and (< pos size) (char body pos)))
               (space () (loop while (eql (peek) #\Space) do (incf pos)))
               (token ()
                 (let* ((start pos)
                        (end (or (position-if (lambda (c) (member c '(#\Space #\)))) body :start pos)
                                 size)))
                   (unless (< start end (+ start 32)) (error "Invalid worker token"))
                   (setf pos end)
                   (let ((word (subseq body start end)))
                     (cond ((equal word "NIL") nil)
                           ((equal word "T") t)
                           ((every #'digit-char-p word) (parse-integer word))
                           ((char= (char word 0) #\:)
                            (or (find (subseq word 1) *wire-atoms* :test #'string= :key #'symbol-name)
                                (error "Unknown worker tag")))
                           (t (error "Invalid worker token"))))))
               (item (depth)
                 (when (or (> depth 8) (> (incf nodes) 4096)) (error "Worker frame too complex"))
                 (space)
                 (case (peek)
                   (#\(
                    (incf pos)
                    (loop do (space)
                          until (eql (peek) #\))
                          collect (item (1+ depth))
                          finally (incf pos)))
                   (#\"
                    (multiple-value-bind (text end) (read-from-string body t nil :start pos)
                      (setf pos end)
                      text))
                   (otherwise (token)))))
        (let ((message (item 0)))
          (unless (= pos size) (error "Trailing worker frame data"))
          message)))))

(defun %read-frame (stream)
  (flet ((take (size)
           (let ((text (make-string size)))
             (unless (= size (read-sequence text stream)) (error 'end-of-file :stream stream))
             text)))
    (let* ((header (take 6))
           (size (and (every (lambda (c) (digit-char-p c 16)) header)
                      (parse-integer header :radix 16))))
      (unless (and size (<= 1 size +frame-limit+)) (error "Invalid worker frame length"))
      (%decode-frame (take size)))))

;;; Bound output before allocating the entire printed representation. The owner
;;; can safely discard a custom printer's output or its error at this boundary.
(defclass preview-stream (sb-gray:fundamental-character-output-stream)
  ((buffer :initarg :buffer :reader preview-buffer)
   (limit :initarg :limit :reader preview-limit)
   (tag :initarg :tag :reader preview-tag)))

(defmethod sb-gray:stream-write-char ((s preview-stream) char)
  (when (= (length (preview-buffer s)) (preview-limit s))
    (throw (preview-tag s) nil))
  (vector-push-extend char (preview-buffer s))
  char)

(defun bounded-print (object &key (limit 256) (escape t))
  (let* ((text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
         (tag (gensym)) (stream (make-instance 'preview-stream :buffer text :limit limit :tag tag))
         (*print-readably* nil) (*print-level* 4) (*print-length* 12)
         (*print-pretty* nil) (*print-circle* nil))
    (handler-case
        (catch tag (write object :stream stream :escape escape))
      (error () (return-from bounded-print "<unprintable>")))
    (coerce text 'simple-string)))

(defun short-name (name)
  ;; Never call a user printer on the compositor's fault path.
  (if (symbolp name)
      (let ((s (symbol-name name))) (subseq s 0 (min 120 (length s))))
      "<anonymous>"))

(defun incident-label (value)
  (typecase value
    (keyword value)
    (string (subseq value 0 (min 120 (length value))))
    (symbol (short-name value))
    (otherwise (short-name (type-of value)))))

(defun capture-incident (condition owner phase)
  "Copy a diagnostic while the stack is live. Contains no restart or frame objects."
  (sb-vm:without-arena
    (list :time (get-universal-time) :owner (incident-label owner) :phase (incident-label phase)
        :condition (short-name (type-of condition))
        :message (let ((control (and (typep condition 'simple-condition)
                                     (simple-condition-format-control condition))))
                   (if (stringp control) (subseq control 0 (min 256 (length control)))
                       (short-name (type-of condition))))
        :frames (let ((frames nil))
                  (ignore-errors
                    (sb-debug:map-backtrace
                     (lambda (frame)
                       (let* ((fun (sb-di:frame-debug-fun frame))
                              (name (sb-di:debug-fun-name fun))
                              (path (ignore-errors
                                      (sb-di:debug-source-namestring
                                       (sb-di:code-location-debug-source
                                        (sb-di:frame-code-location frame))))))
                         (push (list :name (short-name name)
                                     :source (and (stringp path)
                                                  (subseq path 0 (min 256 (length path)))))
                               frames)))
                     :from :current-frame :count 24))
                  (nreverse frames)))))

(defun %restart-input (restart)
  (handler-case
      (let ((args (sb-introspect:function-lambda-list (sb-kernel::restart-function restart))))
        (cond ((and (eq (restart-name restart) 'use-value) (= 1 (length args))) :value)
              ((and (null args) (null (sb-kernel::restart-interactive-function restart))) :none)
              (t :unsupported)))
    (error () :unsupported)))

(defun %literal (source)
  (let ((*read-eval* nil) (*readtable* (copy-readtable nil)) (end (gensym)))
    (with-input-from-string (stream source)
      (let ((value (read stream t)))
        (unless (eq (read stream nil end) end) (error "Enter one Lisp value"))
        value))))

(defun %take-decision (decision id generation restarts rows abort)
  ;; Return a prompt if input needs correction. A successful transfer
  ;; invokes the exact restart object on this dynamic stack.
  (when (or (null decision) (equal decision (list :cancel id generation)))
    (invoke-restart abort))
  (destructuring-bind (op job gen index input) decision
    (unless (and (eq op :resume) (eql job id) (eql gen generation)
                 (typep index '(integer 0)) (< index (length rows)))
      (return-from %take-decision "Expired restart decision."))
    (let ((restart (nth index restarts)))
      (case (getf (nth index rows) :input)
        (:none (unless input (invoke-restart restart) (return-from %take-decision nil)))
        (:value
         (multiple-value-bind (value valid)
             (handler-case (values (%literal input) t) (error () (values nil nil)))
           (when valid (invoke-restart restart value) (return-from %take-decision nil)))))))
  "Enter the requested restart argument.")

(defun call-evaluation (id source package stop-fn result-fn)
  "Run on the owner thread. STOP-FN publishes one snapshot and waits for a
decision frame. RESULT-FN receives status and the actual primary value."
  (let* ((*package* (or (and package (find-package package)) (find-package :cl-user)))
         (*read-eval* nil) (*readtable* (copy-readtable nil))
         (*standard-input* (make-string-input-stream ""))
         (*standard-output* (make-broadcast-stream))
         (*error-output* *standard-output*) (*trace-output* *standard-output*)
         (*query-io* (make-two-way-stream *standard-input* *standard-output*))
         (*debug-io* *query-io*) (*terminal-io* *query-io*)
         (generation 0) (boundary nil))
    (labels ((stop (condition)
               (let* ((available (compute-restarts condition))
                      ;; Exclude enclosing thread/process restarts. Always reserve
                      ;; a row for the job-local abort even with many inner restarts.
                      (restarts (append (subseq available 0 (min 31 (position boundary available)))
                                        (list boundary)))
                      (rows (loop for r in restarts for index from 0
                                  collect (list :index index :name (short-name (restart-name r))
                                                :description (bounded-print r :escape nil)
                                                :input (%restart-input r))))
                      (incident (capture-incident condition :evaluator :eval))
                      (message (bounded-print condition :escape nil)))
                 (loop for ticket = (incf generation)
                       for decision = (funcall stop-fn (list :stop id ticket message incident rows))
                       do (setf message (%take-decision decision id ticket restarts rows boundary))
                       while message))))
      (handler-case
          (restart-case
              (progn
                (setf boundary (find-restart 'abort))
                (handler-bind ((error (lambda (c) (when stop-fn (stop c)))))
                  (with-input-from-string (s source)
                    (let ((end (gensym)) (value nil))
                      (loop for form = (read s nil end) until (eq form end)
                            do (setf value (eval form)))
                      (funcall result-fn :ok value)))))
            (abort () :report "Abort this evaluation" (funcall result-fn :aborted nil)))
        (error (c) (funcall result-fn :err (bounded-print c :escape nil)))))))

(defun child-main ()
  (let ((in *standard-input*) (out *standard-output*))
    (%write-frame '(:ready) out)
    (loop
      (unless (peek-char nil in nil nil) (return))
      (destructuring-bind (op id source package debug) (%read-frame in)
        (unless (eq op :eval) (error "Expected evaluation"))
        (let ((start (get-internal-real-time)))
          (call-evaluation
           id source package
           (when debug (lambda (msg) (%write-frame msg out) (%read-frame in)))
           (lambda (status value)
             (%write-frame
              (list status id (if (eq status :ok) (bounded-print value :limit 8192) value)
                    (round (* 1000 (- (get-internal-real-time) start))
                           internal-time-units-per-second))
              out))))))))

(defun list-workers ()
  (sb-thread:with-mutex (*workers-lock*) (copy-list *workers*)))

(defun %sbcl-arguments (worker root asd-path preload-system)
  (let* ((init (append
                (when preload-system
                  (list (list 'asdf:load-asd
                              (namestring (or asd-path (merge-pathnames "generix.asd" root))))
                        (list 'asdf:load-system (string-downcase (string preload-system)))))
                ;; The bare child needs the transport runtime alone. A preloaded
                ;; Generix image already has it through ASDF.
                (list '(unless (find-package "GENERIX.WORKER")
                         (make-package "GENERIX.WORKER" :use '("COMMON-LISP")))
                      (list 'unless '(fboundp (intern "CHILD-MAIN" "GENERIX.WORKER"))
                            (list 'load (namestring (merge-pathnames "lisp/worker.lisp" root)))))))
         (*package* (find-package :cl-user))
         (*print-pretty* nil))
    (list "--dynamic-space-size" (princ-to-string (worker-memory-mb worker))
          "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
          "--eval" "(require :asdf)"
          "--eval" (write-to-string (list* 'let '((*standard-output* (make-broadcast-stream))) init))
          "--eval" "(generix.worker::child-main)")))

(defun %start-process (worker asd-path preload-system)
  ;; SAVE-RUNTIME-OPTIONS executables parse application arguments. Passing
  ;; SBCL flags to one re-enters the compositor's CLI before the handshake.
  (let* ((root (asdf:system-source-directory :generix))
         (image-p (and *generation-executable* (null asd-path)
                       preload-system (string-equal preload-system "generix")))
         (program (cond (image-p *generation-executable*)
                        (*generation-executable*
                         (or (probe-file (merge-pathnames "toolchain/bin/sbcl" root))
                             "/usr/bin/sbcl"))
                        (t sb-ext:*runtime-pathname*))))
    (sb-ext:run-program
     program (if image-p '("--worker")
                 (%sbcl-arguments worker root asd-path preload-system))
     :wait nil :input :stream :output :stream :error :stream :external-format :utf-8)))

(defun %collect-stderr (stream)
  ;; Drain continuously, including during startup. A full stderr pipe must
  ;; neither deadlock the greeting nor grow an unbounded desktop-side buffer.
  (let ((text (make-string 2048)) (n 0))
    (ignore-errors
      (loop for c = (read-char stream nil nil) while c
            when (< n (length text)) do (setf (char text n) c) (incf n)))
    (string-trim '(#\Newline #\Return #\Space) (subseq text 0 n))))

(defun %finish-process (proc diagnostics reason)
  (unwind-protect
       (progn
         (ignore-errors (close (sb-ext:process-input proc) :abort t))
         ;; An EOF can race waitpid. Let an exiting child supply its real
         ;; status, but don't let a malformed reply leave a worker behind.
         (handler-case (sb-ext:with-timeout 0.2 (sb-ext:process-wait proc))
           (sb-ext:timeout ()
             (ignore-errors (sb-ext:process-kill proc 9))
             (sb-ext:process-wait proc)))
         (let ((stderr (and diagnostics
                            (sb-thread:join-thread diagnostics :timeout 0.5 :default nil))))
           (format nil "~A (worker ~A ~A)~@[: ~A~]" reason
                   (if (eq (sb-ext:process-status proc) :signaled) "signal" "exit")
                   (sb-ext:process-exit-code proc)
                   (when (and stderr (plusp (length stderr))) stderr))))
    (ignore-errors (sb-ext:process-close proc))))

(defun %receive (worker msg)
  (let ((receiver nil))
    (sb-thread:with-mutex ((worker-lock worker))
      (when (and (eq (worker-status worker) :busy)
                 (eql (second msg) (worker-pending-job-id worker)))
        (setf receiver (worker-receiver worker)
              (worker-parked-generation worker) (and (eq (first msg) :stop) (third msg)))
        (unless (eq (first msg) :stop)
          (let ((result (make-worker-eval-result
                         :job-id (second msg) :worker-name (worker-name worker)
                         :expr (worker-pending-expr worker) :ok-p (eq :ok (first msg))
                         :value-str (or (third msg) "Aborted") :elapsed-ms (fourth msg))))
            (incf (worker-job-count worker))
            (setf (worker-last-result worker) result (worker-receiver worker) nil)
            (if receiver (setf (worker-status worker) :ready)
                (setf (worker-completion worker) result))))))
    (when receiver (funcall receiver msg))))

(defun %serve-worker (worker in out alive-p)
  (loop
    ;; While parked/idle also detect an unsolicited child exit.
    (sb-thread:wait-on-semaphore (worker-wake worker) :timeout 0.5)
    (let ((request
            (sb-thread:with-mutex ((worker-lock worker))
              (when (eq (worker-status worker) :killed) (return))
              (shiftf (worker-outgoing worker) nil))))
      (unless (funcall alive-p) (return))
      (when request
        (%write-frame request out)
        ;; Give a stopped child a bounded opportunity to run
        ;; UNWIND-PROTECT cleanup before the transport reaps it.
        (when (eq (first request) :cancel)
          (ignore-errors (sb-ext:with-timeout 0.5 (%read-frame in)))
          (return))
        (let ((msg (%read-frame in)))
          (unless (and (member (first msg) '(:ok :err :aborted :stop))
                       (eql (second msg) (second request))
                       (if (eq (first msg) :stop)
                           (and (= (length msg) 6) (typep (third msg) '(integer 1))
                                (stringp (fourth msg)) (listp (sixth msg))
                                (<= (length (sixth msg)) 32))
                           (and (= (length msg) 4)
                                (typep (third msg) '(or null string))
                                (typep (fourth msg) '(integer 0)))))
            (error "Invalid worker response"))
          (%receive worker msg))))))

(defun %transport (worker asd-path preload-system)
  (let ((proc nil) (diagnostics nil) (reason "Worker disconnected"))
    (unwind-protect
         (handler-case
             (progn
               (setf proc (%start-process worker asd-path preload-system))
               (setf diagnostics
                     (sb-thread:make-thread
                      (lambda () (%collect-stderr (sb-ext:process-error proc)))
                      :name (format nil "~A stderr" (worker-name worker))))
               (sb-thread:with-mutex ((worker-lock worker))
                 (when (eq (worker-status worker) :killed) (return-from %transport))
                 (setf (worker-process worker) proc (worker-pid worker) (sb-ext:process-pid proc)))
               (let ((in (sb-ext:process-output proc)) (out (sb-ext:process-input proc)))
                 (unless (equal (sb-ext:with-timeout 20 (%read-frame in)) '(:ready))
                   (error "Invalid worker greeting"))
                 (sb-thread:with-mutex ((worker-lock worker))
                   (when (eq (worker-status worker) :starting) (setf (worker-status worker) :ready)))
                 (%serve-worker worker in out (lambda () (sb-ext:process-alive-p proc)))))
           (sb-ext:timeout () (setf reason "Worker startup timed out"))
           (error (c) (setf reason (bounded-print c :escape nil))))
      (let ((receiver nil) (id nil))
        (when proc
          (setf reason (or (ignore-errors (%finish-process proc diagnostics reason)) reason)))
        (sb-thread:with-mutex ((worker-lock worker))
          (setf receiver (shiftf (worker-receiver worker) nil) id (worker-pending-job-id worker)
                (worker-process worker) nil (worker-outgoing worker) nil)
          (unless (eq (worker-status worker) :killed)
            (setf (worker-failure-reason worker) reason)
            (when (and (eq (worker-status worker) :busy) (null receiver)
                       (null (worker-completion worker)))
              (setf (worker-completion worker)
                    (make-worker-eval-result :job-id id :worker-name (worker-name worker)
                                             :expr (worker-pending-expr worker) :value-str reason)))
            (setf (worker-status worker) :dead)))
        (when receiver (funcall receiver (list :disconnected id reason 0)))))))

(defun spawn-worker (name &key (memory-mb 128) (mode :bare) asd-path preload-system (wait-p t))
  "Start a single-reader transport. WAIT-P preserves the synchronous legacy
constructor. Views use NIL and may submit their first job immediately."
  (let* ((system (or preload-system (and (eq mode :generix) "generix")))
         (worker (%make-sbcl-worker :name name :mode (if system :generix mode)
                                    :memory-mb (if system (max memory-mb 256) memory-mb))))
    (sb-thread:with-mutex (*workers-lock*)
      (setf (worker-id worker) (incf *next-worker-id*))
      (push worker *workers*))
    (setf (worker-transport worker)
          (sb-thread:make-thread (lambda () (%transport worker asd-path system))
                                 :name (format nil "~A transport" name)))
    (when wait-p
      (loop while (eq (worker-status worker) :starting) do (sleep 0.005))
      (unless (eq (worker-status worker) :ready)
        (destroy-worker worker)
        (error "Failed to start worker ~A~@[: ~A~]" name (worker-failure-reason worker))))
    worker))

(defun submit-worker-job (worker id source package receiver &key (debug (not (null receiver))))
  "Submit job ID to WORKER. When RECEIVER is non-NIL, replies are delivered to RECEIVER
instead of the legacy WORKER-COMPLETION slot. DEBUG controls interactive :STOP frames."
  (when (> (length source) +source-limit+) (error "Worker source too large"))
  (sb-thread:with-mutex ((worker-lock worker))
    (unless (member (worker-status worker) '(:starting :ready))
      (error "Worker ~A is ~S~@[: ~A~]" (worker-name worker) (worker-status worker)
             (worker-failure-reason worker)))
    (setf (worker-status worker) :busy (worker-pending-job-id worker) id
          (worker-pending-expr worker) source (worker-receiver worker) receiver
          (worker-outgoing worker) (list :eval id source package (not (null debug)))))
  (sb-thread:signal-semaphore (worker-wake worker))
  id)

(defun send-worker-decision (worker decision)
  (sb-thread:with-mutex ((worker-lock worker))
    (unless (and (eq (worker-status worker) :busy)
                 (eql (worker-pending-job-id worker) (second decision))
                 (null (worker-outgoing worker))) (return-from send-worker-decision nil))
    (setf (worker-outgoing worker) decision (worker-parked-generation worker) nil))
  (sb-thread:signal-semaphore (worker-wake worker))
  t)

(defun worker-eval-in-package-async (worker expr-string &optional package-name)
  (submit-worker-job worker (next-job-id) expr-string
                     (and package-name (string-upcase (string package-name))) nil))

(defun worker-eval-async (worker expr-string)
  (worker-eval-in-package-async worker expr-string nil))

(defun worker-poll-result (worker)
  "Consume a legacy completion. Owned Workbench messages bypass this mailbox."
  (when (worker-completion worker)
    (sb-thread:with-mutex ((worker-lock worker))
      (when (worker-completion worker)
        (when (eq (worker-status worker) :busy) (setf (worker-status worker) :ready))
        (shiftf (worker-completion worker) nil)))))

(defun worker-eval-in-package-sync (worker expr-string package-name &key (timeout-sec 5.0))
  "Evaluate EXPR-STRING synchronously on WORKER in PACKAGE-NAME with private completion delivery.
Bypasses WORKER-COMPLETION so the compositor's %POLL-WORKERS loop can never steal the reply."
  (let* ((sem (sb-thread:make-semaphore :name "worker-sync"))
         (reply nil)
         (id (next-job-id)))
    (submit-worker-job
     worker id expr-string
     (and package-name (string-upcase (string package-name)))
     (lambda (msg)
       (unless (eq (first msg) :stop)
         (setf reply msg)
         (sb-thread:signal-semaphore sem)))
     :debug nil)
    (if (sb-thread:wait-on-semaphore sem :timeout timeout-sec)
        (or (let ((last (worker-last-result worker)))
              (when (and last (eql (worker-eval-result-job-id last) id))
                last))
            (make-worker-eval-result
             :job-id id :worker-name (worker-name worker) :expr expr-string
             :ok-p (eq :ok (first reply))
             :value-str (or (third reply) "Aborted")
             :elapsed-ms (or (fourth reply) 0)))
        (progn
          (kill-worker worker)
          nil))))

(defun worker-eval-sync (worker expr-string &key (timeout-sec 3.0))
  "Evaluate EXPR-STRING synchronously on WORKER and return a WORKER-EVAL-RESULT or NIL on timeout."
  (worker-eval-in-package-sync worker expr-string nil :timeout-sec timeout-sec))

(defun kill-worker (worker)
  "Invalidate immediately. The transport owns stream close and process reaping."
  (let ((receiver nil) (job nil))
    (sb-thread:with-mutex ((worker-lock worker))
      (setf (worker-status worker) :killed (worker-completion worker) nil
            (worker-outgoing worker) nil receiver (shiftf (worker-receiver worker) nil)
            job (worker-pending-job-id worker))
      (when (worker-process worker) (ignore-errors (sb-ext:process-kill (worker-process worker) 9))))
    (sb-thread:signal-semaphore (worker-wake worker))
    (when receiver (funcall receiver (list :disconnected job "Worker closed" 0))))
  worker)

(defun destroy-worker (worker)
  (kill-worker worker)
  (sb-thread:with-mutex (*workers-lock*) (setf *workers* (remove worker *workers*)))
  t)

(defun retire-worker (worker)
  "Close a view-owned worker. A parked evaluator gets its job-local abort;
a running or unresponsive process can be killed independently of the UI."
  (let ((parked
          (sb-thread:with-mutex ((worker-lock worker))
            (when (and (eq (worker-status worker) :busy) (worker-parked-generation worker))
              (setf (worker-outgoing worker)
                    (list :cancel (worker-pending-job-id worker) (worker-parked-generation worker))
                    (worker-parked-generation worker) nil (worker-receiver worker) nil
                    (worker-status worker) :closing)))))
    (if parked
        (progn
          (sb-thread:signal-semaphore (worker-wake worker))
          (sb-thread:with-mutex (*workers-lock*) (setf *workers* (remove worker *workers*))))
        (destroy-worker worker))))
