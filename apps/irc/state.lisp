;;;; All mutable session state belongs to the compositor.
(in-package #:generix.irc)

(defvar *profile-path* nil
  "Override the default XDG config file generix/irc.tsv for saved connections.")
(defvar *notify-mentions* t
  "Show desktop toasts for direct messages and mentions outside the focused IRC window.")

(defun profile-path ()
  (or *profile-path* (uiop:xdg-config-home "generix/irc.tsv")))

(defun channel-list (text)
  (remove "" (uiop:split-string text :separator '(#\, #\Space)) :test #'equal))

(defun load-profiles ()
  ;; A fixed number of tab-separated fields. No Lisp reader, no connection
  ;; side effects and no authentication field, even in a hand-edited file.
  (with-open-file (in (profile-path) :if-does-not-exist nil :external-format :utf-8)
    (when in
      (loop for line = (read-line in nil) while line
            for profile = (ignore-errors
                            (destructuring-bind (host port tls nick user channels)
                                (uiop:split-string line :separator '(#\Tab))
                              (make-irc-profile :host host :port (parse-integer port)
                                                :tls-p (cond ((member tls '("tls" "sasl") :test #'equal) t)
                                                             ((equal tls "plain") nil)
                                                             (t (error "Unknown transport.")))
                                                :sasl-p (equal tls "sasl")
                                                :nick nick :username user :channels (channel-list channels))))
            when profile collect profile))))

(defun save-profiles (profiles)
  (let ((path (ensure-directories-exist (merge-pathnames (profile-path)))))
    (uiop:with-temporary-file (:stream out :pathname tmp :directory (uiop:pathname-directory-pathname path)
                               :external-format :utf-8)
      (dolist (p profiles)
        (format out "~{~A~^~C~}~%"
                (list (profile-host p) #\Tab (profile-port p) #\Tab
                      (cond ((profile-sasl-p p) "sasl") ((profile-tls-p p) "tls") (t "plain")) #\Tab (profile-nick p)
                      #\Tab (profile-username p) #\Tab (format nil "~{~A~^,~}" (profile-channels p)))))
      (finish-output out)
      (uiop:rename-file-overwriting-target tmp path))))

(defstruct network
  profile backend nick (status :connecting) buffers requested)

(defstruct conversation
  network kind name (topic "") (modes "") joined names-pending
  (members (make-hash-table :test #'equal)) (roster-version 0)
  (unread 0) (mentions 0) (draft "")
  (history (make-array 16 :adjustable t :fill-pointer 0)))

(defmethod print-object ((buffer conversation) stream)
  (print-unreadable-object (buffer stream :type t) (write-string (conversation-name buffer) stream)))

(defstruct entry
  time nick role style text highlight width lines)

(defstruct desk
  networks current (focused t) (notify *notify-mentions*))

(defun timestamp ()
  (multiple-value-bind (s m h) (get-decoded-time)
    (declare (ignore s))
    (format nil "~2,'0D:~2,'0D" h m)))

(defun append-entry (buffer style text &key (nick "•") highlight)
  (let ((history (conversation-history buffer)))
    (when (>= (length history) 1000)
      (replace history history :start2 1)
      (decf (fill-pointer history)))
    (vector-push-extend
     (make-entry :time (timestamp) :nick nick :style style :text text :highlight highlight
                 :role (case style
                         (:system :muted) (:error :err) (:notice :warn)
                         (t (aref #(:kw :ok :def :num :accent :str) (mod (sxhash nick) 6)))))
     history)))

(defun find-buffer (network name)
  (find name (rest (network-buffers network)) :key #'conversation-name :test #'same-name-p))

(defun ensure-buffer (network name)
  (or (find-buffer network name)
      (let ((buffer (make-conversation :network network :name name
                                       :kind (if (channel-p name) :channel :dm))))
        (setf (network-buffers network) (nconc (network-buffers network) (list buffer)))
        buffer)))

(defun select-buffer (desk buffer)
  (setf (desk-current desk) buffer
        (conversation-unread buffer) 0
        (conversation-mentions buffer) 0)
  buffer)

(defun status-buffer (network)
  (first (network-buffers network)))

(defun start-network (desk profile backend &optional password existing)
  ;; Do not attach the drafts or history of one account to a different
  ;; endpoint if the user edited the reconnect form.
  (let* ((old (and existing (network-profile existing)))
         (reuse (and old (string-equal (profile-host old) (profile-host profile))
                     (= (profile-port old) (profile-port profile))
                     (eq (profile-tls-p old) (profile-tls-p profile))
                     (eq (profile-sasl-p old) (profile-sasl-p profile))
                     (equal (profile-username old) (profile-username profile))
                     (same-name-p (profile-nick old) (profile-nick profile))))
         (network (if reuse existing (make-network))))
    (backend-open backend profile password)
    (unless reuse
      (setf (network-buffers network)
            (list (make-conversation :kind :server :network network :name (profile-host profile))))
      (setf (desk-networks desk) (append (desk-networks desk) (list network))))
    (setf (network-profile network) profile (network-backend network) backend
          (network-nick network) (profile-nick profile) (network-status network) :connecting
          (network-requested network) (first (profile-channels profile)))
    (select-buffer desk (status-buffer network))
    (append-entry (status-buffer network) :system "Connecting…")
    network))

(defun send-command (network command &optional params trailing)
  (backend-send (network-backend network)
                (format-irc-line command :params params :trailing trailing)))

(defun leave-channel (buffer)
  (clrhash (conversation-members buffer))
  (incf (conversation-roster-version buffer))
  (setf (conversation-joined buffer) nil
        (conversation-names-pending buffer) nil (conversation-modes buffer) ""))

(defun disconnected (network reason)
  (setf (network-status network) :offline)
  (dolist (b (network-buffers network))
    (leave-channel b)
    (append-entry b :system reason)))

(defun mention-p (text nick)
  (let ((line (irc-fold text)) (name (irc-fold nick)))
    (flet ((boundary (i)
             (or (minusp i) (>= i (length line))
                 (let ((c (char line i)))
                   (not (or (alphanumericp c) (find c "_-{}|~`")))))))
      (loop for start = 0 then (1+ pos)
            for pos = (search name line :start2 start)
            while pos thereis (and (boundary (1- pos)) (boundary (+ pos (length name))))))))

(defun incoming-chat (desk network sender target body notice)
  (let* ((self (same-name-p sender (network-nick network)))
         (direct (same-name-p target (network-nick network)))
         (buffer (cond ((and notice direct (not (find-buffer network sender))) (status-buffer network))
                       (direct (ensure-buffer network sender))
                       ((or self (channel-p target)) (ensure-buffer network target))
                       (t (status-buffer network))))
         (action (action-text body))
         (highlight (and (not self) (or (and direct (not notice))
                                        (mention-p body (network-nick network)))))
         (style (cond (action :action) (notice :notice) (t :chat))))
    (append-entry buffer style (or action body) :nick sender :highlight highlight)
    (unless (or self (and (eq buffer (desk-current desk)) (desk-focused desk)))
      (incf (conversation-unread buffer))
      (when highlight
        (incf (conversation-mentions buffer))
        (when (and (desk-notify desk) (not (desk-focused desk)))
          (generix.notifications:push-notification
           :app-name "IRC" :summary (format nil "~A on ~A" sender (profile-host (network-profile network)))
           :body (if direct "New direct message" (format nil "Mention in ~A" target))))))))

;;; Members are (nick . prefix-string). Keep compound prefixes, e.g. @+.
(defun member-record (buffer nick)
  (gethash (irc-fold nick) (conversation-members buffer)))

(defun add-member (buffer name)
  (let* ((start (or (position-if-not (lambda (c) (find c "~&@%+")) name) (length name)))
         (nick (subseq name start (position #\! name :start start))))
    (when (valid-target-p nick)
      (setf (gethash (irc-fold nick) (conversation-members buffer)) (cons nick (subseq name 0 start)))
      (incf (conversation-roster-version buffer)))))

(defun remove-member (buffer nick)
  (when (remhash (irc-fold nick) (conversation-members buffer))
    (incf (conversation-roster-version buffer))))

(defun change-flag (flags flag add)
  (cond ((not add) (remove flag flags))
        ((find flag flags) flags)
        (t (concatenate 'string flags (string flag)))))

(defun update-modes (buffer modes args)
  (loop with adding = t for mode across modes
        for rank = (position mode "qaohv")
        do (cond ((char= mode #\+) (setf adding t))
                 ((char= mode #\-) (setf adding nil))
                 (rank
                  (let ((record (member-record buffer (pop args))))
                    (when record
                      (incf (conversation-roster-version buffer))
                      (setf (cdr record) (change-flag (cdr record) (char "~&@%+" rank) adding)))))
                 (t
                  (when (or (find mode "bIek") (and adding (char= mode #\l))) (pop args))
                  (when (alpha-char-p mode)
                    (setf (conversation-modes buffer) (change-flag (conversation-modes buffer) mode adding)))))))

(defun rename-or-quit (network sender new)
  (when (and new (same-name-p sender (network-nick network)))
    (setf (network-nick network) new))
  (dolist (b (network-buffers network))
    (let ((record (member-record b sender))
          (dm (and (eq :dm (conversation-kind b)) (same-name-p sender (conversation-name b)))))
      (when (or dm record)
        (cond ((not new) (remove-member b sender))
              (record
               (remove-member b sender)
               (setf (car record) new (gethash (irc-fold new) (conversation-members b)) record))
              ((not (find-buffer network new)) (setf (conversation-name b) new)))
        (append-entry b :system (if new (format nil "~A is now ~A" sender new)
                                    (format nil "~A quit" sender)))))))

(defun handle-message (desk network m)
  (let* ((cmd (message-command m)) (params (message-params m)) (tail (message-trailing m))
         (a (first params)) (b (second params)) (sender (message-nick m))
         (body (or tail b "")) (self (and sender (same-name-p sender (network-nick network))))
         (status (status-buffer network)) (buffer (and a (find-buffer network a))))
    (flet ((is (name) (equal cmd name)))
      (cond
        ((is "PING") (send-command network "PONG" params tail))
        ((is "PONG") nil)
        ((and (is "001") (eq :connecting (network-status network)))
         (when (valid-target-p a) (setf (network-nick network) a))
         (setf (network-status network) :online)
         (append-entry status :system body)
         (dolist (channel (profile-channels (network-profile network)))
           (send-command network "JOIN" (list channel))))
        ((and (or (is "PRIVMSG") (is "NOTICE")) (valid-target-p a))
         (incoming-chat desk network (or sender "server") a body (is "NOTICE")))
        ((and (is "JOIN") sender (channel-p (or a tail)))
         (let* ((name (or a tail)) (room (ensure-buffer network name)))
           (when self
             (setf (conversation-joined room) t)
             (send-command network "MODE" (list name))
             (when (and (network-requested network) (same-name-p name (network-requested network)))
               (when (eq network (conversation-network (desk-current desk))) (select-buffer desk room))
               (setf (network-requested network) nil)))
           (add-member room sender)
           (append-entry room :system (format nil "~A joined ~A" sender name))))
        ((and (is "PART") sender buffer)
         (if self (leave-channel buffer) (remove-member buffer sender))
         (append-entry buffer :system (format nil "~A left~@[ (~A)~]" sender tail)))
        ((and (is "KICK") b buffer)
         (if (same-name-p b (network-nick network)) (leave-channel buffer) (remove-member buffer b))
         (append-entry buffer :error (format nil "~A kicked ~A~@[ (~A)~]" sender b tail)))
        ((and (is "QUIT") sender) (rename-or-quit network sender nil))
        ((and (is "NICK") sender (valid-target-p (or a tail))) (rename-or-quit network sender (or a tail)))
        ((and (is "TOPIC") buffer)
         (setf (conversation-topic buffer) body)
         (append-entry buffer :system (format nil "~A set the topic to ~A" sender body)))
        ((and (or (is "331") (is "332")) (find-buffer network b))
         (setf (conversation-topic (find-buffer network b)) (if (is "331") "" (or tail ""))))
        ((and (is "353") (third params))
         (let ((room (find-buffer network (third params))))
           (when room
             (unless (conversation-names-pending room)
               (clrhash (conversation-members room))
               (incf (conversation-roster-version room))
               (setf (conversation-names-pending room) t))
             (dolist (nick (channel-list (or tail (fourth params) ""))) (add-member room nick)))))
        ((and (is "366") (find-buffer network b))
         (setf (conversation-names-pending (find-buffer network b)) nil))
        ((and (is "324") (third params) (find-buffer network b))
         (let ((room (find-buffer network b)))
           (setf (conversation-modes room) "")
           (update-modes room (third params) (cdddr params))))
        ((and (is "MODE") buffer b)
         (update-modes buffer b (append (cddr params) (when tail (list tail))))
         (append-entry buffer :system (format nil "~A set mode ~A" sender b)))
        ((or (is "ERROR") (digit-char-p (char cmd 0)))
         (let* ((failure (or (is "ERROR") (char>= (char cmd 0) #\4)))
                (current (desk-current desk))
                (where (if (and (eq network (conversation-network current))
                                (or failure (member cmd '("301" "311" "312" "313" "317" "318" "319" "330")
                                                    :test #'equal)))
                           current status)))
           (append-entry where (if failure :error :system)
                         (format nil "~{~A~^ ~}" (append (rest params) (when tail (list tail))))
                         :nick cmd)))))))

(defun drain-network (desk network)
  (let ((events (backend-drain (network-backend network))))
    (dolist (event events)
      (cond ((consp event) (disconnected network (second event)))
            (t (let ((m (if (stringp event) (parse-irc-line event) event)))
                 (when m
                   (handler-case (handle-message desk network m)
                     (error () (append-entry (status-buffer network) :error "Invalid server reply."))))))))
    events))

(defun split-word (s)
  (let ((space (position #\Space s)))
    (values (subseq s 0 space) (if space (string-left-trim " " (subseq s space)) ""))))

(defun send-chat (desk network target text &optional action)
  (unless (and (valid-target-p target) (plusp (length text)))
    (error "Supply a nick or channel and a message."))
  (when (same-name-p target "NickServ")
    (error "Use the masked NickServ field in Connect."))
  (let ((body (if action (format nil "~CACTION ~A~C" (code-char 1) text (code-char 1)) text)))
    (send-command network "PRIVMSG" (list target) body)
    (incoming-chat desk network (network-nick network) target body nil)))

(defun submit (desk line)
  "Process a composer line. A failed submission leaves the draft editable."
  (unless (desk-current desk) (return-from submit nil))
  (let* ((buffer (desk-current desk)) (network (conversation-network buffer))
         (target (conversation-name buffer)) (channel (eq :channel (conversation-kind buffer))))
    (handler-case
        (multiple-value-bind (word args) (split-word line)
          (let ((cmd (string-downcase word)))
            (flet ((is (s) (string= cmd s))
                   (require-room ()
                     (unless (and channel (conversation-joined buffer))
                       (error "Join a channel first."))))
              (cond
                ((is "/clear") (setf (fill-pointer (conversation-history buffer)) 0))
                ((is "/help")
                 (dolist (hint '("/join #channel   /part [#channel] [reason]   /nick name"
                                 "/msg nick text   /me action   /topic [text]   /whois nick"
                                 "/quit [reason]   /clear   /help   Tab completes a nick"))
                   (append-entry buffer :system hint :nick "Help")))
                ((member (network-status network) '(:offline :closing))
                 (error "Disconnected. Use Reconnect."))
                ((is "/quit")
                 (send-command network "QUIT" nil (if (plusp (length args)) args "Leaving"))
                 (setf (network-status network) :closing)
                 (backend-close (network-backend network)))
                ((or (is "/nick") (is "/whois"))
                 (unless (and (valid-target-p args) (not (channel-p args))) (error "Supply one nickname."))
                 (send-command network (subseq cmd 1) (list args)))
                ((not (eq :online (network-status network))) (error "Waiting for registration."))
                ((is "/join")
                 (unless (and (channel-p args) (valid-target-p args)) (error "Use /join #channel."))
                 (let ((room (find-buffer network args)))
                   (if (and room (conversation-joined room)) (select-buffer desk room)
                       (progn (send-command network "JOIN" (list args))
                              (setf (network-requested network) args)))))
                ((is "/part")
                 (multiple-value-bind (first rest) (split-word args)
                   (if (channel-p first)
                       (send-command network "PART" (list first) (when (plusp (length rest)) rest))
                       (progn (require-room)
                              (send-command network "PART" (list target) (when (plusp (length args)) args))))))
                ((is "/topic")
                 (require-room)
                 (send-command network "TOPIC" (list target) (when (plusp (length args)) args)))
                ((is "/msg")
                 (multiple-value-bind (recipient text) (split-word args)
                   (send-chat desk network recipient text)
                   (select-buffer desk (ensure-buffer network recipient))))
                ((or (is "/me") (not (uiop:string-prefix-p "/" line)))
                 (unless (eq :dm (conversation-kind buffer)) (require-room))
                 (send-chat desk network target (if (is "/me") args line) (is "/me")))
                (t (error "Unknown command. Try /help.")))))
          t)
      (error (e)
        (append-entry buffer :error (princ-to-string e))
        nil))))

(defun sorted-members (buffer)
  (sort (loop for pair being the hash-values of (conversation-members buffer) collect pair)
        #'string-lessp :key #'car))

(defun complete-nick (buffer text)
  (let* ((start (1+ (or (position #\Space text :from-end t) -1)))
         (stem (irc-fold (subseq text start)))
         (hit (find-if (lambda (record) (uiop:string-prefix-p stem (irc-fold (car record))))
                       (sorted-members buffer))))
    (when (and (plusp (length stem)) hit)
      (concatenate 'string (subseq text 0 start) (car hit) (if (zerop start) ": " " ")))))
