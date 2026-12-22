;;;; The desktop never loads OpenSSL or runs the remote-facing parser.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-concurrency))

(defpackage #:generix.relay
  (:use #:cl #:generix.protocol #:generix.ui #:generix.relay.policy)
  (:local-nicknames (#:json #:generix.json) (#:img #:generix.image)
                    (#:fs #:generix.file-browser) (#:async #:generix.async)
                    (#:session #:generix.session) (#:win #:generix.windows)
                    (#:agent #:generix.agentic) (#:amp #:generix.lispamp)
                    (#:mb #:sb-concurrency))
  (:export #:relay #:relay-app #:open-relay #:send-to-phone
           #:phone-device #:phone-notification #:phone-transfer #:phone-link
           #:relay-backend-protocol #:mock-relay-backend #:kde-connect-backend
           #:relay-package-version #:relay-package-self-check))
(in-package #:generix.relay)

(define-protocol relay-backend-protocol
  "A backend belongs to one generation of one desktop connection. Operations never replay."
  (:generic start-backend (backend endpoint) "Start discovery or a local demonstration.")
  (:generic stop-backend (backend) "Invalidate this generation and terminate its worker.")
  (:generic submit-operation (backend message) "Submit one explicit action without waiting for a socket."))

(defclass backend ()
  ((events :initform (async:make-async-channel) :reader events)
   (closed :initform nil :accessor closed-p)))
(defclass mock-relay-backend (backend) ()
  (:documentation "Local, deterministic sample data. No disk writes, sockets or external side effects."))
(defclass kde-connect-backend (backend)
  ((process :initform nil :accessor process-of)
   (commands :initform (mb:make-mailbox) :reader commands))
  (:documentation "One explicitly started KDE Connect worker with private pipes."))

(defun field (object key) (json:json-field object key))
(defun event (backend name &rest pairs)
  (unless (closed-p backend)
    (async:channel-post (events backend) (apply #'json:json-object "event" name pairs))))

(defmethod stop-backend ((b backend))
  (setf (closed-p b) t)
  (async:channel-drain (events b)))
(defmethod start-backend ((b mock-relay-backend) endpoint)
  (declare (ignore endpoint))
  (event b "connected" "tx" #("kdeconnect.share.request" "kdeconnect.findmyphone.request"
                              "kdeconnect.notification.request" "kdeconnect.notification.reply"
                              "kdeconnect.notification.action" "kdeconnect.notification"))
  (event b "battery" "charge" 82 "charging" :false)
  (event b "signal" "level" 4)
  (event b "clip" "text" "Water, camera, rain shell and a trail map.")
  (event b "url" "text" "https://trails.example/north-ridge")
  (event b "notification" "token" 2 "app" "Signal" "title" "Maya Chen"
         "text" "Meet at the trailhead at 9? I can bring the coffee." "reply" t "dismiss" t
         "actions" #("Mark as read" "Snooze"))
  (event b "file" "token" 1 "name" "Alpine Lake.png" "size" 2516582))
(defmethod submit-operation ((b mock-relay-backend) message)
  (let ((op (field message "op")) (token (field message "token")))
    (cond ((equal op "configure") nil)
          ((equal op "ring") (event b "notice" "message" "Demo ring requested."))
          ((equal op "save") (event b "saved" "token" token))
          ((equal op "dismiss") (event b "expired" "token" token))
          ((equal op "reply") (event b "replied" "token" token))
          ((equal op "action") (event b "acted" "token" token "action" (field message "text")))
          ((equal op "sync-alerts") (event b "notice" "message" "Demo notifications synced."))
          ((equal op "notify")
           (event b "forwarded" "app" (field message "app") "title" (field message "title")))
          ((member op '("url" "text" "send") :test #'equal)
           (event b "sent" "kind" "Demo share"))))
  t)

(defmethod submit-operation ((b kde-connect-backend) message)
  (when (and (not (closed-p b)) (< (mb:mailbox-count (commands b)) 16))
    (mb:send-message (commands b) message)
    t))
(defun kill-worker (b)
  (let ((p (process-of b)))
    (when (and p (sb-ext:process-alive-p p)) (ignore-errors (sb-ext:process-kill p 9)))))
(defmethod stop-backend :after ((b kde-connect-backend))
  (kill-worker b)
  (mb:send-message (commands b) :stop))

(defun write-command (out message)
  ;; SBCL pipes accept both UTF-8 JSON and a counted binary PNG. Never materialize
  ;; a screenshot on disk or put pixels into command arguments.
  (let* ((image (typep message 'img:generix-image))
         (bytes (when image (img:encode-rgba-png (img:image-rgba message)
                                                (img:image-width message) (img:image-height message))))
         (obj (if image (json:json-object "op" "image" "size" (length bytes)) message)))
    (when (> (length bytes) 16777216) (error "Image too large"))
    (write-line (json:encode-json obj) out)
    (when bytes (write-sequence bytes out))
    (finish-output out)))

(defun write-commands (b process)
  (handler-case
      (loop for message = (mb:receive-message (commands b))
            until (or (eq message :stop) (closed-p b))
            do (write-command (sb-ext:process-input process) message))
    (error () (kill-worker b))))

(defvar *relay-shim-path* nil)
(defun relay-asset (name)
  (or (let ((pkg (ignore-errors (asdf:find-system "generix-pkg-relay" nil))))
        (and pkg (probe-file (asdf:system-relative-pathname pkg name))))
      (asdf:system-relative-pathname :generix (concatenate 'string "apps/relay/" name))))
(defun project-file (name)
  (asdf:system-relative-pathname :generix name))
(defun worker-environment ()
  (cons (format nil "GENERIX_RELAY_ROOT=~A" (namestring (project-file "")))
        (remove-if (lambda (entry) (eql 0 (search "GENERIX_RELAY_ROOT=" entry)))
                   (sb-ext:posix-environ))))
(defun run-worker (b endpoint)
  (let ((writer nil))
    (unwind-protect
         (handler-case
             (unless (closed-p b)
               (let* ((script (truename (relay-asset "worker.lisp")))
                      (shim (truename (or *relay-shim-path* (project-file "build/libgenerix_relay.so"))))
                      (p (sb-ext:run-program "sbcl"
                           (list "--noinform" "--dynamic-space-size" "192" "--disable-debugger"
                                 "--script" (namestring script) endpoint)
                           :search t :wait nil :input :stream :output :stream :error nil
                           :environment (worker-environment) :external-format :utf-8)))
                 (declare (ignore shim))
                 (setf (process-of b) p)
                 (unless (closed-p b)
                   (setf writer (sb-thread:make-thread (lambda () (write-commands b p)) :name "Relay writer"))
                   (loop for line = (read-line (sb-ext:process-output p) nil)
                         while (and line (not (closed-p b)))
                         do (when (or (> (length line) 32768)
                                      (nthcdr 64 (symbol-value (events b))))
                              (error "Relay backlog"))
                            (async:channel-post (events b) (json:parse-json line :reject-duplicates t)))
                   (unless (closed-p b)
                     (sb-ext:process-wait p)
                     (unless (zerop (sb-ext:process-exit-code p))
                       (error "Worker exited with status ~D" (sb-ext:process-exit-code p)))))))
           (error () (event b "notice" "message" "Worker unavailable. Check the Relay build.")))
      (kill-worker b)
      (mb:send-message (commands b) :stop)
      (when writer (ignore-errors (sb-thread:join-thread writer)))
      (let ((p (process-of b)))
        (when p (ignore-errors (sb-ext:process-wait p)) (ignore-errors (sb-ext:process-close p))))
      (event b "exit"))))

(defmethod start-backend ((b kde-connect-backend) endpoint)
  (assert (or (private-address-p endpoint) (equal endpoint "forget")))
  (sb-thread:make-thread (lambda () (run-worker b endpoint)) :name "Relay supervisor"))
