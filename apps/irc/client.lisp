;;;; Each connection has its own queues. A reconnect always gets fresh ones,
;;;; so late lines from a closing socket cannot enter the new session.
(in-package #:generix.irc)

(defclass tcp-backend (irc-backend)
  ((outbox :initform (async:make-async-channel) :reader outbox)
   (worker :initform nil :accessor worker)
   (closing :initform nil :accessor closing-p))
  (:documentation "Nonblocking TCP with optional verified OpenSSL via cl-side2, owned by one worker."))

(defmethod backend-send ((backend tcp-backend) line)
  (unless (closing-p backend) (async:channel-post (outbox backend) line)))

(defmethod backend-close ((backend tcp-backend))
  (setf (closing-p backend) t)
  (async:channel-post (outbox backend) :stop))

(defun connect-socket (backend socket profile)
  (let ((address (net:host-ent-address (net:get-host-by-name (profile-host profile))))
        (fd (net:socket-file-descriptor socket)))
    (setf (net:non-blocking-mode socket) t)
    (handler-case (net:socket-connect socket address (profile-port profile))
      (net:operation-in-progress ()
        (loop repeat 150
              when (closing-p backend) return nil
              when (sb-unix:unix-simple-poll fd :output 100)
                return (and (zerop (net:sockopt-error socket)) (net:socket-peername socket)))))))

(defun plain-io (socket)
  (values
   (lambda (buf)
     (multiple-value-bind (data n) (net:socket-receive socket buf (length buf))
       (cond ((not data) (values 0 :again)) ((zerop n) (values 0 :eof)) (t (values n :ok)))))
   (lambda (buf start end)
     (or (net:socket-send socket (if (zerop start) buf (subseq buf start)) (- end start)
                          :nosignal t)
         :again))
   nil (constantly nil)))

(defun wire-write (fd writer interest line &key sensitive)
  ;; cl-side2 drives TLS authentication on first write, before releasing
  ;; any bytes. Keep the same buffer/offset across WANT_READ and WANT_WRITE.
  (let* ((frame (concatenate 'string line (string #\Return) (string #\Newline)))
         (bytes (sb-ext:string-to-octets frame :external-format :utf-8))
         (deadline (+ (get-internal-real-time) (* 15 internal-time-units-per-second))))
    (unwind-protect
         (loop with start = 0 while (< start (length bytes))
               for count = (funcall writer bytes start (length bytes))
               do (cond ((eq count :again)
                         (when (> (get-internal-real-time) deadline) (error "IRC write timeout."))
                         (sb-unix:unix-simple-poll fd (if (eq :read (funcall interest)) :input :output) 100))
                        ((plusp count) (incf start count))
                        (t (error "IRC write failed."))))
      (when sensitive (fill frame #\Nul) (fill bytes 0) (fill line #\Nul)))))

(defun plain-response (username password send)
  ;; Empty authzid, username, password. IRCv3 uses 400-character chunks
  ;; and requires a final '+' for an exact multiple of 400.
  (let* ((nul (string #\Nul))
         (text (concatenate 'string nul username nul password))
         (bytes (sb-ext:string-to-octets text :external-format :utf-8))
         (encoded (cl-side2:base64-encode bytes)))
    (unwind-protect
         (progn
           (loop for start from 0 below (length encoded) by 400
                 do (funcall send (format nil "AUTHENTICATE ~A"
                                          (subseq encoded start (min (length encoded) (+ start 400))))))
           (when (zerop (mod (length encoded) 400)) (funcall send (copy-seq "AUTHENTICATE +"))))
      (fill text #\Nul)
      (fill bytes 0)
      (fill encoded #\Nul))))

(defun sasl-step (phase msg username password send)
  "Advance the worker's SASL exchange. Never silently fall back to NickServ."
  (let ((cmd (message-command msg)) (args (message-params msg)))
    (cond
      ((and (eq phase :request) (equal cmd "CAP") (equal "ACK" (second args))
            (equal "sasl" (or (message-trailing msg) (third args))))
       (funcall send (copy-seq "AUTHENTICATE PLAIN"))
       :challenge)
      ((and (eq phase :challenge) (equal cmd "AUTHENTICATE") (equal "+" (first args)))
       (plain-response username password send)
       (fill password #\Nul)
       :result)
      ((and (eq phase :result) (equal cmd "903"))
       (funcall send (copy-seq "CAP END"))
       nil)
      ((or (and (equal cmd "CAP") (equal "NAK" (second args)))
           (member cmd '("001" "421" "AUTHENTICATE" "902" "904" "905" "906" "907" "908") :test #'equal))
       :failed)
      (t phase))))

(defun run-wire (backend profile password fd reader writer interest)
  (let ((posted 0)
        (phase (when (profile-sasl-p profile) :request))
        (registration-limit (+ (get-internal-real-time) (* 60 internal-time-units-per-second)))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
        (line (make-array 8704 :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (labels ((send (s) (wire-write fd writer interest s))
             (send-private (s) (wire-write fd writer interest s :sensitive t))
             (flush-commands ()
               (dolist (item (async:channel-drain (outbox backend)))
                 (if (eq item :stop) (return-from run-wire "Disconnected.") (send item))))
             (receive-line ()
               (let* ((s (sb-ext:octets-to-string line :external-format '(:utf-8 :replacement #\Replacement_Character)))
                      (msg (parse-irc-line s)))
                 (setf (fill-pointer line) 0)
                 (when msg
                   ;; No secret enters a desktop mailbox, log or history.
                   (when phase
                     (setf phase (sasl-step phase msg (profile-username profile) password #'send-private))
                     (when (eq phase :failed)
                       (return-from run-wire "SASL authentication failed or is unavailable."))
                     (unless phase (setf password nil)))
                   (when (equal "001" (message-command msg))
                     (setf registration-limit nil)
                     (when password
                       (send-private (concatenate 'string "PRIVMSG NickServ :IDENTIFY " password))
                       (fill password #\Nul)
                       (setf password nil)))
                   (backend-post backend msg)
                   ;; Apply backpressure on this worker, never the compositor.
                   ;; Even a continuous flood leaves time to flush user input.
                   (when (= 128 (incf posted))
                     (setf posted 0)
                     (loop while (symbol-value (inbox backend)) do
                       (flush-commands)
                       (sleep 0.01))))))
             (receive-chunk ()
               (multiple-value-bind (n status) (funcall reader chunk)
                 (case status
                   (:eof (return-from run-wire "Server closed the connection."))
                   (:again nil)
                   (:ok
                    (dotimes (i n)
                      (let ((byte (aref chunk i)))
                        (cond ((= byte 10) (receive-line))
                              ((not (vector-push byte line)) (error "Overlong IRC line.")))))
                    t)))))
      (when phase (send "CAP REQ :sasl"))
      (send (format-irc-line "NICK" :params (list (profile-nick profile))))
      (send (format-irc-line "USER" :params (list (profile-username profile) "0" "*")
                                    :trailing (profile-nick profile)))
      (loop
        (flush-commands)
        (when (and registration-limit (> (get-internal-real-time) registration-limit))
          (return-from run-wire "Registration timed out."))
        (when (sb-unix:unix-simple-poll fd (if (eq :write (funcall interest)) :output :input) 75)
          ;; Drain decrypted records even if the kernel receive buffer is empty.
          (loop while (receive-chunk) do (flush-commands)))))))

(defun run-client (backend profile password)
  (let ((socket nil) (release nil) (reason "Could not resolve or connect to server."))
    (unwind-protect
         (handler-case
             (progn
               (setf socket (make-instance 'net:inet-socket :type :stream :protocol :tcp))
               (when (and (connect-socket backend socket profile) (not (closing-p backend)))
                 (let ((fd (net:socket-file-descriptor socket)))
                   (setf reason (if (profile-tls-p profile)
                                    "TLS connection failed. Check server certificate and TLS 1.3 support."
                                    "TCP connection lost."))
                   (multiple-value-bind (reader writer cleanup interest)
                       (if (profile-tls-p profile)
                           (cl-side2:open-verified-tls-io fd (profile-host profile))
                           (plain-io socket))
                     (setf release cleanup
                           reason (run-wire backend profile password fd reader writer interest))))))
           ;; Conditions may include wire data. Publish only the stage of failure.
           (error () nil))
      (when password (fill password #\Nul))
      (when release (ignore-errors (funcall release)))
      (when socket (ignore-errors (net:socket-close socket)))
      (backend-post backend (list :closed reason)))))

(defmethod backend-open ((backend tcp-backend) profile password)
  (when (and (profile-sasl-p profile) (zerop (length password)))
    (error "SASL requires a password."))
  (when (and password (or (not (profile-tls-p profile)) (not (clean-line-p password))
                          (and (not (profile-sasl-p profile))
                               (> (length (sb-ext:string-to-octets password :external-format :utf-8)) 483))))
    (fill password #\Nul)
    (error "Use TLS and a valid single-line password."))
  (handler-case
      (setf (worker backend)
            (async:submit-async-job (lambda () (run-client backend profile password))
                                    :name "Generix IRC"))
    (error ()
      (when password (fill password #\Nul))
      (error "Could not start the IRC worker."))))

;;; Demo runs the same parser and state machine as TCP. Replies only advance
;;; in response to commands, so there is no idle timer or background traffic.
(defclass mock-backend (irc-backend)
  ((nick :accessor mock-nick)
   (sent :initform nil :accessor mock-sent))
  (:documentation "Deterministic offline IRC network. Use BACKEND-POST to inject more traffic."))

(defmethod backend-open ((backend mock-backend) profile password)
  (when password (fill password #\Nul))
  (setf (mock-nick backend) (profile-nick profile))
  (backend-post backend (format nil ":demo 001 ~A :Welcome to the offline network." (mock-nick backend))))

(defmethod backend-close ((backend mock-backend))
  (backend-post backend '(:closed "Disconnected.")))

(defmethod backend-send ((backend mock-backend) line)
  (push line (mock-sent backend))
  (let* ((m (parse-irc-line line)) (cmd (message-command m))
         (who (mock-nick backend)) (to (first (message-params m)))
         (body (message-trailing m)))
    (flet ((reply (fmt &rest args) (backend-post backend (apply #'format nil fmt args))))
      (cond
        ((string= cmd "JOIN")
         (reply ":~A!me@demo JOIN :~A" who to)
         (reply ":demo 332 ~A ~A :~A" who to
                (if (string= to "#generix") "Desktop workshop  /  Interfaces, tools and live Lisp"
                    "After hours  /  Music and small machines"))
         (reply ":demo 324 ~A ~A +nt" who to)
         (reply ":demo 353 ~A = ~A :@ada @kai +milo +sora fern iris pixel ~A" who to who)
         (reply ":demo 366 ~A ~A :End of names" who to)
         (when (string= to "#generix")
           (reply ":ada!a@demo PRIVMSG ~A :Morning! Has anyone tried the new paper theme?" to)
           (reply ":milo!m@demo PRIVMSG ~A :Yes, the darker ink helps a lot. I can follow the conversation even with the sun coming through the window." to)
           (reply ":iris!i@demo JOIN ~A" to)
           (reply ":kai!k@demo PRIVMSG ~A :~CACTION puts the kettle on~C" to (code-char 1) (code-char 1))
           (reply ":sora!s@demo PRIVMSG ~A :~A, try dragging the dividers to make room for the transcript." to who)
           (reply ":ada!a@demo NOTICE ~A :Workshop starts at 10. Bring a sketch." to))
         (when (string= to "#afterhours")
           (reply ":fern!f@demo PRIVMSG ~A :Anyone up for a listening session?" to)
           (reply ":milo!m@demo PRIVMSG ~A :~A, I saved you a seat." who who)))
        ((string= cmd "NICK") (reply ":~A!me@demo NICK :~A" who to) (setf (mock-nick backend) to))
        ((string= cmd "PART") (reply ":~A!me@demo PART ~A :~A" who to (or body "")))
        ((string= cmd "TOPIC") (if body (reply ":~A TOPIC ~A :~A" who to body)
                                   (reply ":demo 332 ~A ~A :Desktop workshop" who to)))
        ((string= cmd "WHOIS") (reply ":demo 311 ~A ~A user demo * :Workshop member" who to))
        ((string= cmd "PRIVMSG")
         (reply ":~A!user@demo PRIVMSG ~A :~A, received loud and clear."
                (if (channel-p to) "ada" to) (if (channel-p to) to who) who))))))
