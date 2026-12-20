;;;; Shared JSON-RPC 2.0 / MCP protocol helpers, strict argument validation,
;;;; compositor main-loop marshalling, and bounded Unix domain socket listener.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defpackage #:generix.mcp-core
  (:use #:cl #:generix.json)
  (:local-nicknames (#:net #:sb-bsd-sockets))
  (:export
   #:*mcp-protocol-version*
   #:*mcp-in-worker-thread-p*
   #:mcp-invalid-params
   #:mcp-invalid-params-message
   #:signal-mcp-invalid-params
   #:mcp-rpc-result
   #:mcp-rpc-error
   #:mcp-tool-result
   #:mcp-tool-error
   #:mcp-schema-obj
   #:mcp-validate-args
   #:mcp-base64-encode
   #:mcp-call-on-desktop
   #:mcp-socket-server
   #:mcp-socket-server-path
   #:mcp-socket-server-running-p
   #:mcp-socket-server-client-count
   #:start-mcp-socket-server
   #:stop-mcp-socket-server))

(in-package #:generix.mcp-core)

(defparameter *mcp-protocol-version* "2025-06-18"
  "Model Context Protocol specification version spoken by Generix MCP servers.")

(defvar *mcp-in-worker-thread-p* nil
  "Dynamically bound to T while handling a request on a background MCP socket worker thread.")

(define-condition mcp-invalid-params (error)
  ((message :initarg :message :reader mcp-invalid-params-message))
  (:documentation "Condition signalled when an MCP request fails JSON-RPC parameter validation.")
  (:report (lambda (c s) (write-string (mcp-invalid-params-message c) s))))

(setf (documentation 'mcp-invalid-params-message 'function)
      "Return the human-readable validation error message from an MCP-INVALID-PARAMS condition.")

(defun signal-mcp-invalid-params (fmt &rest args)
  "Signal MCP-INVALID-PARAMS formatted with FMT and ARGS."
  (error 'mcp-invalid-params :message (apply #'format nil fmt args)))

(defun mcp-rpc-result (id result)
  "Build a JSON-RPC 2.0 success response object for ID with RESULT."
  (json-object "jsonrpc" "2.0" "id" id "result" result))

(defun mcp-rpc-error (id code message &optional data)
  "Build a JSON-RPC 2.0 error response object for ID, integer CODE, and MESSAGE."
  (let ((err (json-object "code" code "message" message)))
    (when data (setf (gethash "data" err) data))
    (json-object "jsonrpc" "2.0" "id" id "error" err)))

(defun mcp-tool-result (payload &key extra-content)
  "Build a successful MCP tools/call result carrying JSON text, structuredContent, and optional EXTRA-CONTENT."
  (let* ((data (if (hash-table-p payload) payload (json-object "value" payload)))
         (text (if (stringp payload) payload (encode-json data)))
         (blocks (cons (json-object "type" "text" "text" text) extra-content)))
    (json-object "content" (coerce blocks 'vector)
                 "structuredContent" data
                 "isError" :false)))

(defun mcp-tool-error (message &optional code)
  "Build a failed MCP tools/call result with isError=true, MESSAGE, and optional error CODE."
  (let ((payload (json-object "ok" :false "error" message)))
    (when code (setf (gethash "code" payload) code))
    (json-object "content" (json-array (json-object "type" "text" "text" (encode-json payload)))
                 "structuredContent" payload
                 "isError" t)))

(defun mcp-schema-obj (properties &key required (additional-properties nil))
  "Construct an MCP JSON Schema object with PROPERTIES, REQUIRED keys, and ADDITIONAL-PROPERTIES flag."
  (let ((ht (json-object "type" "object"
                         "properties" (or properties (json-object))
                         "additionalProperties" (json-bool additional-properties))))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %decimal-string-p (s)
  (and (stringp s) (plusp (length s)) (every #'digit-char-p s)))

(defun mcp-validate-args (args schema &key allow-decimal-string-keys)
  "Validate JSON object ARGS against JSON Schema SCHEMA, signalling MCP-INVALID-PARAMS on violation."
  (unless (hash-table-p args)
    (signal-mcp-invalid-params "Arguments must be a JSON object"))
  (when (hash-table-p schema)
    (let ((req (gethash "required" schema)))
      (when (vectorp req)
        (loop for key across req
              unless (nth-value 1 (gethash key args))
                do (signal-mcp-invalid-params "Missing required argument '~A'" key))))
    (let ((props (gethash "properties" schema))
          (allow-extra (not (eq :false (gethash "additionalProperties" schema)))))
      (when (hash-table-p props)
        (maphash
         (lambda (key value)
           (let ((spec (gethash key props)))
             (unless spec
               (unless allow-extra
                 (signal-mcp-invalid-params "Unknown argument '~A'" key)))
             (when (and spec (not (null value)))
               (let ((type (gethash "type" spec))
                     (enum (gethash "enum" spec))
                     (min-v (gethash "minimum" spec))
                     (max-v (gethash "maximum" spec))
                     (min-len (gethash "minLength" spec)))
                 (when type
                   (unless (cond
                             ((equal type "string")
                              (and (stringp value)
                                   (not (find (code-char 0) value))
                                   (or (null min-len) (>= (length value) min-len))))
                             ((equal type "integer")
                              (or (and (integerp value)
                                       (or (null min-v) (>= value min-v))
                                       (or (null max-v) (<= value max-v)))
                                  (and (member key allow-decimal-string-keys :test #'equal)
                                       (%decimal-string-p value))))
                             ((equal type "number")
                              (and (realp value)
                                   (or (null min-v) (>= value min-v))
                                   (or (null max-v) (<= value max-v))))
                             ((equal type "boolean")
                              (member value '(t :false)))
                             ((equal type "object")
                              (hash-table-p value))
                             ((equal type "array")
                              (vectorp value))
                             (t t))
                     (signal-mcp-invalid-params "Invalid ~A for argument '~A'" type key)))
                 (when (and (vectorp enum) (not (find value enum :test #'equal)))
                   (signal-mcp-invalid-params "Invalid value for '~A' (expected one of ~{~A~^, ~})"
                                              key (coerce enum 'list)))))))
         args))))
  t)

(defparameter *%base64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  "RFC 4648 base64 encoding alphabet.")

(defun mcp-base64-encode (octets)
  "Encode an (unsigned-byte 8) vector OCTETS to a standard RFC 4648 base64 string."
  (let* ((len (length octets))
         (out-len (* 4 (ceiling len 3)))
         (out (make-string out-len))
         (alpha *%base64-alphabet*)
         (oi 0))
    (loop for i from 0 below len by 3
          for b0 = (aref octets i)
          for has1 = (< (1+ i) len)
          for has2 = (< (+ i 2) len)
          for b1 = (if has1 (aref octets (1+ i)) 0)
          for b2 = (if has2 (aref octets (+ i 2)) 0)
          for triple = (logior (ash b0 16) (ash b1 8) b2)
          do (setf (char out oi)       (char alpha (ldb (byte 6 18) triple))
                   (char out (+ oi 1)) (char alpha (ldb (byte 6 12) triple))
                   (char out (+ oi 2)) (if has1 (char alpha (ldb (byte 6 6) triple)) #\=)
                   (char out (+ oi 3)) (if has2 (char alpha (ldb (byte 6 0) triple)) #\=))
             (incf oi 4))
    out))

(defun mcp-call-on-desktop (thunk)
  "Run THUNK on the active Generix desktop main loop when called from a worker thread,
or directly when already on the desktop thread or headless."
  (let* ((pkg (find-package :generix.session))
         (active-sym (and pkg (find-symbol "*ACTIVE-SESSION*" pkg)))
         (running-fn (and pkg (find-symbol "SESSION-RUNNING-P" pkg)))
         (enqueue-fn (and pkg (find-symbol "%SESSION-ENQUEUE-EVAL" pkg)))
         (sess (and active-sym (boundp active-sym) (symbol-value active-sym))))
    (cond
      ((not (and *mcp-in-worker-thread-p* sess enqueue-fn (fboundp enqueue-fn)))
       (funcall thunk))
      ((and running-fn (fboundp running-fn) (not (funcall running-fn sess)))
       (error "Desktop session is closing"))
      (t
       (multiple-value-bind (results problem)
           (funcall enqueue-fn sess (list 'funcall (list 'quote thunk)))
         (when problem (error "~A" problem))
         (first results))))))

;;; ---------------------------------------------------------------------------
;;; Bounded Unix Domain Socket NDJSON Listener
;;; ---------------------------------------------------------------------------

(defstruct (mcp-socket-server (:constructor %make-mcp-socket-server))
  "A bounded Unix domain socket listener serving newline-delimited JSON-RPC 2.0 lines."
  path
  socket
  inode
  thread
  handler
  context-bindings
  (running t)
  (max-clients 32)
  (max-line-bytes (* 4 1024 1024))
  (line-timeout 10.0d0)
  (write-timeout 5.0d0)
  (name "Generix MCP")
  clients
  (lock (sb-thread:make-mutex :name "Generix MCP socket clients")))

(setf (documentation 'mcp-socket-server-path 'function)
      "Return the Unix domain socket path bound by an MCP-SOCKET-SERVER.")

(defun mcp-socket-server-running-p (server)
  "Return T when SERVER is running and its listener thread is alive."
  (and server
       (mcp-socket-server-running server)
       (let ((th (mcp-socket-server-thread server)))
         (and th (sb-thread:thread-alive-p th)))))

(defun mcp-socket-server-client-count (server)
  "Return the number of currently connected client sockets on SERVER."
  (if server
      (sb-thread:with-mutex ((mcp-socket-server-lock server))
        (length (mcp-socket-server-clients server)))
      0))

(defun %monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

(defun %send-frame (client text timeout-sec)
  (let* ((data (sb-ext:string-to-octets (concatenate 'string text (string #\Newline))
                                        :external-format :utf-8))
         (size (length data))
         (start 0)
         (fd (net:socket-file-descriptor client))
         (deadline (+ (%monotonic-seconds) timeout-sec)))
    (loop while (< start size) do
      (let ((rem (- deadline (%monotonic-seconds))))
        (when (<= rem 0.0d0) (error "Timed out writing MCP response"))
        (sb-sys:wait-until-fd-usable fd :output (min 0.25d0 rem)))
      (let* ((slice (if (zerop start) data (subseq data start)))
             (n (handler-case (net:socket-send client slice (length slice) :nosignal t)
                  (net:interrupted-error () nil)
                  (net:try-again-error () nil))))
        (cond ((null n))
              ((> n 0) (incf start n))
              (t (error "Socket closed")))))))

(defun %serve-client (server client)
  (let* ((fd (net:socket-file-descriptor client))
         (chunk (make-array 8192 :element-type '(unsigned-byte 8)))
         (line (make-array 512 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (max-bytes (mcp-socket-server-max-line-bytes server))
         (line-timeout (mcp-socket-server-line-timeout server))
         (write-timeout (mcp-socket-server-write-timeout server))
         (handler (mcp-socket-server-handler server))
         (deadline nil)
         (*mcp-in-worker-thread-p* t))
    (setf (net:non-blocking-mode client) t)
    (loop while (mcp-socket-server-running server) do
      (when (and deadline (>= (%monotonic-seconds) deadline))
        (return))
      (when (sb-sys:wait-until-fd-usable fd :input 0.1)
        (multiple-value-bind (_buf count)
            (handler-case (net:socket-receive client chunk (length chunk))
              (net:interrupted-error () (values nil :retry))
              (net:try-again-error () (values nil :retry))
              (net:socket-error () (values nil 0)))
          (declare (ignore _buf))
          (cond
            ((or (null count) (eq count :retry)))
            ((zerop count) (return))
            (t
             (dotimes (i count)
               (let ((byte (aref chunk i)))
                 (cond
                   ((= byte 10)
                    (unless (mcp-socket-server-running server)
                      (return-from %serve-client))
                    (let ((reply
                            (handler-case
                                (funcall handler
                                         (sb-ext:octets-to-string line :external-format :utf-8))
                              (error ()
                                (encode-json (mcp-rpc-error nil -32700 "Invalid UTF-8"))))))
                      (when reply
                        (%send-frame client reply write-timeout)))
                    (setf (fill-pointer line) 0
                          deadline nil))
                   ((>= (fill-pointer line) max-bytes)
                    (%send-frame client
                                 (encode-json (mcp-rpc-error nil -32600 "Request exceeds maximum frame size"))
                                 write-timeout)
                    (return-from %serve-client))
                   (t
                    (unless deadline
                      (setf deadline (+ (%monotonic-seconds) line-timeout)))
                    (vector-push-extend byte line))))))))))))

(defun %start-client-thread (server client)
  (sb-thread:with-mutex ((mcp-socket-server-lock server))
    (if (>= (length (mcp-socket-server-clients server))
            (mcp-socket-server-max-clients server))
        (ignore-errors (net:socket-close client))
        (let ((bindings (mcp-socket-server-context-bindings server)))
          (push (sb-thread:make-thread
                 (lambda ()
                   (unwind-protect
                        (handler-case
                            (if bindings
                                (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
                                  (%serve-client server client))
                                (%serve-client server client))
                          (sb-ext:timeout () nil)
                          (error () nil))
                     (ignore-errors (net:socket-close client))
                     (sb-thread:with-mutex ((mcp-socket-server-lock server))
                       (setf (mcp-socket-server-clients server)
                             (delete sb-thread:*current-thread*
                                     (mcp-socket-server-clients server))))))
                 :name (format nil "~A client" (mcp-socket-server-name server)))
                (mcp-socket-server-clients server))))))

(defun %accept-loop (server)
  (let* ((sock (mcp-socket-server-socket server))
         (fd (net:socket-file-descriptor sock)))
    (loop while (mcp-socket-server-running server) do
      (handler-case
          (when (and (sb-sys:wait-until-fd-usable fd :input 0.1)
                     (mcp-socket-server-running server))
            (let ((client (handler-case (net:socket-accept sock)
                            (net:interrupted-error () nil)
                            (net:socket-error () nil))))
              (when client
                (handler-case (%start-client-thread server client)
                  (error () (ignore-errors (net:socket-close client)))))))
        (net:socket-error () (sleep 0.02))
        (error () (unless (mcp-socket-server-running server) (return)) (sleep 0.02))))))

(defun start-mcp-socket-server (path handler &key (name "Generix MCP")
                                                  (backlog 16)
                                                  (max-clients 32)
                                                  (max-line-bytes (* 4 1024 1024))
                                                  (line-timeout 10.0d0)
                                                  (write-timeout 5.0d0)
                                                  context-bindings)
  "Start a bounded Unix domain socket NDJSON server at PATH calling HANDLER per line."
  (let* ((norm-path (namestring path))
         (sock (make-instance 'net:local-socket :type :stream))
         (server (%make-mcp-socket-server :path norm-path
                                          :socket sock
                                          :handler handler
                                          :context-bindings context-bindings
                                          :max-clients max-clients
                                          :max-line-bytes max-line-bytes
                                          :line-timeout (float line-timeout 1.0d0)
                                          :write-timeout (float write-timeout 1.0d0)
                                          :name name))
         (started nil))
    (unwind-protect
         (progn
           (setf (mcp-socket-server-inode server)
                 (generix.local-listener:bind-listener sock norm-path backlog))
           (setf (net:non-blocking-mode sock) t
                 (mcp-socket-server-thread server)
                 (sb-thread:make-thread (lambda () (%accept-loop server))
                                        :name (format nil "~A listener" name))
                 started t)
           server)
      (unless started
        (setf (mcp-socket-server-running server) nil)
        (generix.local-listener:close-listener sock norm-path (mcp-socket-server-inode server))))))

(defun stop-mcp-socket-server (server)
  "Stop SERVER cleanly, join listener and client threads, and unlink its owned socket."
  (when server
    (setf (mcp-socket-server-running server) nil)
    (let ((th (mcp-socket-server-thread server)))
      (when (and th (sb-thread:thread-alive-p th)
                 (not (eq th sb-thread:*current-thread*)))
        (ignore-errors (sb-thread:join-thread th :timeout 1.0))))
    (generix.local-listener:close-listener
     (mcp-socket-server-socket server)
     (mcp-socket-server-path server)
     (mcp-socket-server-inode server))
    (setf (mcp-socket-server-inode server) nil)
    (let ((clients (sb-thread:with-mutex ((mcp-socket-server-lock server))
                     (copy-list (mcp-socket-server-clients server)))))
      (dolist (ct clients)
        (when (and ct (sb-thread:thread-alive-p ct)
                   (not (eq ct sb-thread:*current-thread*)))
          (ignore-errors (sb-thread:join-thread ct :timeout 0.5)))))
    t))
