;;;; IRC wire format. No reader, package interning or evaluation of peer input.
(defpackage #:generix.irc
  (:use #:cl #:generix.ui #:generix.protocol #:generix.canvas #:generix.theme)
  (:local-nicknames (#:async #:generix.async) (#:net #:sb-bsd-sockets)
                    (#:win #:generix.windows) (#:session #:generix.session))
  (:export #:irc #:irc-app #:open-irc #:poll-irc
           #:irc-package-version #:irc-package-self-check
           #:parse-irc-line #:format-irc-line #:irc-message
           #:message-tags #:message-prefix #:message-nick #:message-user #:message-host
           #:message-command #:message-params #:message-trailing
           #:irc-profile #:make-irc-profile #:profile-host #:profile-port #:profile-tls-p #:profile-sasl-p
           #:profile-nick #:profile-username #:profile-channels #:*profile-path*
           #:irc-backend #:tcp-backend #:backend-open #:backend-send
           #:backend-close #:backend-drain #:backend-post #:*notify-mentions*))

(in-package #:generix.irc)

(defstruct (irc-message (:conc-name message-))
  "One decoded IRC line. The trailing parameter is separate even when empty."
  tags prefix nick user host command params trailing)

(setf (documentation 'message-tags 'function) "Return the alist of IRCv3 tags in wire order."
      (documentation 'message-prefix 'function) "Return the raw source without its colon."
      (documentation 'message-nick 'function) "Return the source nick or server name."
      (documentation 'message-user 'function) "Return the user part of the source mask."
      (documentation 'message-host 'function) "Return the host part of the source mask."
      (documentation 'message-command 'function) "Return an uppercase command or a three-digit reply."
      (documentation 'message-params 'function) "Return the ordered middle parameters."
      (documentation 'message-trailing 'function) "Return the trailing text or NIL if omitted.")

(defun clean-line-p (s)
  (and (stringp s) (not (find-if (lambda (c) (member c '(#\Nul #\Return #\Newline))) s))))

(defun token-p (s)
  (and (clean-line-p s) (plusp (length s)) (char/= #\: (char s 0))
       (not (find #\Space s))))

(defun command-p (word)
  (and (token-p word)
       (or (every (lambda (c) (and (< (char-code c) 128) (alpha-char-p c))) word)
           (and (= 3 (length word)) (every #'digit-char-p word)))))

(defparameter *tag-escapes*
  '((#\: . #\;) (#\s . #\Space) (#\\ . #\\) (#\r . #\Return) (#\n . #\Newline)))

(defun parse-tag (tag)
  (let ((equal (position #\= tag)))
    (cons (subseq tag 0 equal)
          (when equal
            (with-output-to-string (out)
              (loop for i from (1+ equal) below (length tag)
                    for c = (char tag i)
                    do (if (char/= c #\\) (write-char c out)
                           (when (< (incf i) (length tag))
                             (let ((next (char tag i)))
                               (write-char (or (cdr (assoc next *tag-escapes*)) next) out))))))))))

(defun parse-irc-line (line)
  "Decode a single IRC line with optional CRLF. Return NIL for malformed input."
  (let* ((s (string-right-trim '(#\Return #\Newline) line))
         (len (length s)) (i 0) tags prefix params trailing)
    (unless (and (<= len 8702) (clean-line-p s)) (return-from parse-irc-line nil))
    (labels ((at (c) (and (< i len) (char= c (char s i))))
             (word ()
               (let* ((end (or (position #\Space s :start i) len))
                      (token (subseq s i end)))
                 (setf i end)
                 (loop while (at #\Space) do (incf i))
                 token)))
      (when (at #\@)
        (incf i)
        (setf tags (mapcar #'parse-tag (uiop:split-string (word) :separator '(#\;)))))
      (when (at #\:) (incf i) (setf prefix (word)))
      (let* ((command (word))
             (bang (position #\! prefix))
             (host (position #\@ prefix :start (if bang (1+ bang) 0))))
        (unless (and (command-p command) (or (null prefix) (token-p prefix)))
          (return-from parse-irc-line nil))
        (loop while (< i len)
              do (cond ((at #\:) (setf trailing (subseq s (1+ i))) (return))
                       ((= 14 (length params)) (setf trailing (subseq s i)) (return))
                       (t (push (word) params))))
        (make-irc-message :tags tags :prefix prefix :command (string-upcase command)
                          :nick (and prefix (subseq prefix 0 (or bang host)))
                          :user (and bang (subseq prefix (1+ bang) host))
                          :host (and host (subseq prefix (1+ host)))
                          :params (nreverse params) :trailing trailing)))))

(defconstant +line-limit+ 510) ; 512 octets including CRLF

(defun utf8-length (text)
  (length (sb-ext:string-to-octets text :external-format :utf-8)))

(defun format-irc-line (command &key params trailing prefix tags)
  "Encode an IRC line without CRLF. Reject injection and oversized UTF-8 payloads."
  (unless (and (command-p command) (every #'token-p params)
               (or (not prefix) (token-p prefix))
               (or (not trailing) (clean-line-p trailing))
               (<= (+ (length params) (if trailing 1 0)) 15))
    (error "Invalid IRC parameters."))
  (let ((body (format nil "~@[:~A ~]~A~{ ~A~}~@[ :~A~]"
                      prefix (string-upcase command) params trailing)))
    (when (> (utf8-length body) +line-limit+)
      (error "IRC line exceeds 510 bytes."))
    (if (null tags) body
        (with-output-to-string (out)
          (write-char #\@ out)
          (loop for ((key . value) . rest) on tags do
            (unless (and (token-p key) (not (find #\; key)) (not (find #\= key))
                         (not (find #\Nul value)))
              (error "Invalid IRC tag."))
            (write-string key out)
            (when value
              (write-char #\= out)
              (loop for c across value for pair = (rassoc c *tag-escapes*)
                    do (when pair (write-char #\\ out))
                       (write-char (if pair (car pair) c) out)))
            (write-char (if rest #\; #\Space) out))
          (write-string body out)))))

(defun irc-fold (s)
  ;; RFC 1459 casemapping is ASCII, including the four punctuation pairs.
  (map 'string (lambda (c)
                 (cond ((char<= #\A c #\Z) (char-downcase c))
                       ((position c "[]\\^") (char "{}|~" (position c "[]\\^")))
                       (t c))) s))

(defun same-name-p (a b)
  (string= (irc-fold a) (irc-fold b)))

(defun channel-p (name)
  (and (plusp (length name)) (find (char name 0) "#&+!")))

(defun action-text (text)
  (when (and (>= (length text) 9) (= 1 (char-code (char text 0)))
             (string= "ACTION " text :start2 1 :end2 8)
             (= 1 (char-code (char text (1- (length text))))))
    (subseq text 8 (1- (length text)))))

;;; Credentials deliberately have no place in a profile.
(defclass irc-profile ()
  ((host :initarg :host :reader profile-host)
   (port :initarg :port :reader profile-port)
   (tls :initarg :tls-p :reader profile-tls-p)
   (sasl :initarg :sasl-p :reader profile-sasl-p)
   (nick :initarg :nick :reader profile-nick)
   (user :initarg :username :reader profile-username)
   (channels :initarg :channels :reader profile-channels :writer set-profile-channels))
  (:documentation "Non-secret connection settings for one network."))

(setf (documentation 'profile-host 'function) "Server DNS name or IPv4 address."
      (documentation 'profile-port 'function) "Server TCP port."
      (documentation 'profile-tls-p 'function) "Require verified TLS when true."
      (documentation 'profile-sasl-p 'function) "Require SASL PLAIN authentication during registration."
      (documentation 'profile-nick 'function) "Initial nickname."
      (documentation 'profile-username 'function) "Registration username."
      (documentation 'profile-channels 'function) "Auto-join channel names.")

(defun valid-target-p (name)
  (and (token-p name) (<= (length name) 80)
       (every #'graphic-char-p name) (not (find #\, name))))

(defun make-irc-profile (&key host (port 6697) (tls-p t) sasl-p nick (username nick) channels)
  "Validate and construct a connection profile. CHANNELS is a list of channel names."
  (unless (and (token-p host) (<= (length host) 253)
               (every (lambda (c) (and (< (char-code c) 128)
                                       (or (alphanumericp c) (find c ".-")))) host)
               (typep port '(integer 1 65535)) (typep tls-p 'boolean)
               (typep sasl-p 'boolean) (or tls-p (not sasl-p))
               (valid-target-p nick) (not (channel-p nick)) (valid-target-p username)
               (every (lambda (c) (and (valid-target-p c) (channel-p c))) channels))
    (error "Check server, port, nickname, username and #channels."))
  (make-instance 'irc-profile :host host :port port :tls-p tls-p :sasl-p sasl-p :nick nick
                              :username username
                              :channels (remove-duplicates channels :test #'same-name-p :from-end t)))

(defgeneric backend-open (backend profile password)
  (:documentation "Start registration without blocking. Take ownership of the mutable PASSWORD."))
(defgeneric backend-send (backend line)
  (:documentation "Queue a formatted line without CRLF. Never wait for a socket here."))
(defgeneric backend-close (backend)
  (:documentation "Request shutdown after pending writes. Do not join a worker on the desktop."))
(defclass irc-backend ()
  ((userhost :initform nil :accessor relay-userhost)
   (inbox :initform (async:make-async-channel) :reader inbox))
  (:documentation "Per-connection transport with a FIFO of lines and disconnect events."))

(defun backend-post (backend event)
  "Deliver a wire line or (:CLOSED reason) to the compositor."
  (async:channel-post (inbox backend) event))

(defun backend-drain (backend)
  "Take all pending events in arrival order, allocating nothing when idle."
  (async:channel-drain (inbox backend)))
