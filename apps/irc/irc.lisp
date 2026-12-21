;;;; Retained IRC desk. Only the session poller consumes worker replies.
(in-package #:generix.irc)

(defclass irc-app (ui-window-app)
  ((desk :initform (make-desk) :reader model)
   (profiles :initform nil :accessor profiles)
   (stored-login :initform nil :accessor stored-login)
   (reconnect :initform nil :accessor reconnecting)
   (shown :initform nil :accessor shown)
   (member-key :initform nil :accessor member-key)
   (rail-key :initform nil :accessor rail-key))
  (:default-initargs :title "IRC  /  Messaging")
  (:documentation "Multi-network IRC window with saved profiles and per-conversation drafts."))

(defvar *irc-window* nil)

;;; Only wrap new or resized lines. A long unbroken URL must still fit. The
;;; two-column margin contracts when the rails leave little room for text.
(defclass transcript (ui-node)
  ((buffer :accessor transcript-buffer)
   (margin :accessor margin)
   (line-height :accessor line-height)))

(defun wrap-body (text width)
  (let ((lines nil) (start 0)
        (columns (max 1 (floor width (max 1 (measure-text "M" :font :mono))))))
    (loop while (< start (length text)) do
      (let* ((limit (min (length text) (+ start columns)))
             (end (if (= limit (length text)) limit
                      (or (position #\Space text :from-end t :start (1+ start) :end (1+ limit))
                          limit))))
        (push (subseq text start end) lines)
        (setf start (if (and (< end (length text)) (char= #\Space (char text end)))
                        (1+ end) end))))
    (or (nreverse lines) '(""))))

(defmethod ui-measure ((node transcript) w h)
  (declare (ignore h))
  (let* ((margin (cond ((< w 280) 82) ((< w 480) 128) (t 160)))
         (width (max 1 (- w margin 12)))
         (height (+ 4 (nth-value 1 (font-metrics :font :mono))))
         (total 16))
    (setf (margin node) margin (line-height node) height)
    (loop for entry across (conversation-history (transcript-buffer node)) do
      (unless (eql width (entry-width entry))
        (setf (entry-width entry) width
              (entry-lines entry) (wrap-body (entry-text entry) width)))
      (incf total (+ 7 (* height (length (entry-lines entry))))))
    (values w total)))

(defmethod ui-render ((node transcript) c theme root)
  (let* ((x (ui-draw-x node root)) (y (+ 8 (ui-draw-y node root))) (w (ui-w node))
         (top (ui-draw-y (ui-parent node) root)) (bottom (+ top (ui-h (ui-parent node))))
         (margin (margin node)) (lh (line-height node))
         (muted (theme-semantic-fg theme :muted)) (accent (theme-semantic-fg theme :accent))
         (nick-x (+ x (if (< margin 100) 7 57))) (body-x (+ x margin)))
    (canvas-fill-rect c (- body-x 9) top 1 (- bottom top) (theme-well-dim-bg theme))
    (loop for e across (conversation-history (transcript-buffer node))
          for height = (+ 7 (* lh (length (entry-lines e))))
          while (< y bottom) do
      (when (> (+ y height) top)
        (let* ((style (entry-style e))
               (ink (theme-semantic-fg theme (entry-role e)))
               (fg (case style (:system muted) ((:notice :error :action) ink)
                         (t (theme-well-fg theme)))))
          (when (entry-highlight e)
            (canvas-fill-rect c (+ x 2) y (max 0 (- w 4)) height (theme-well-dim-bg theme))
            (canvas-fill-rect c (+ x 2) y 3 height (theme-semantic-fg theme :warn)))
          (when (>= margin 100)
            (canvas-draw-text c (entry-time e) (+ x 10) (+ y 5) muted :font :mono-small))
          (with-widget-clip (c nick-x y (max 0 (- body-x nick-x 14)) height)
            (canvas-draw-text c (entry-nick e) nick-x (+ y 4) ink :font :mono))
          (when (eq style :action)
            (canvas-draw-text c "*" (- body-x 12) (+ y 4) accent :font :mono))
          (loop for line in (entry-lines e) for yy from (+ y 4) by lh
                do (canvas-draw-text c line body-x yy fg :font :mono))))
      (incf y height))))

;;; The member chip carries a snapshot, never a backend or a password.
(defstruct participant nick rank channel server)
(define-presentation-type participant (presentation-object)
  "A member of an IRC channel.")
(defmethod present-object ((person participant))
  (values 'participant (concatenate 'string (participant-rank person) (participant-nick person))))

(defclass member-chip (ui-presentation-chip) ())
(defmethod ui-pointer-action ((node member-chip) (button (eql 273)))
  (values :inspect "Inspect IRC member"))
(defmethod ui-handle-pointer ((node member-chip) phase x y button mods)
  (if (= button 273)
      (when (eq phase :press)
        (invoke-command 'open-inspector nil)
        (invoke-command 'inspect-anything (ui-object node))
        t)
      (call-next-method)))

(defclass rail-item (ui-button) ())
(defmethod ui-measure ((node rail-item) w h)
  (declare (ignore w h))
  (values 40 (ui-control-height)))

(defun section-label (title)
  (ui-lbl title :color-role :accent :font :mono-small :shrink-p t))

(defun current (app) (desk-current (model app)))
(defun active-network (app) (when (current app) (conversation-network (current app))))
(defun composer (app) (ui-widget app :compose))

(defun set-text (node text)
  (setf (ui-value node) text)
  (ui-text-set-caret node (length text)))

(declaim (ftype function refresh))
(defun visit (app buffer)
  (select-buffer (model app) buffer)
  (refresh app)
  (ui-focus (ui-app-root app) (composer app)))

(defun buffer-row (app buffer)
  (let* ((server (eq :server (conversation-kind buffer)))
         (network (conversation-network buffer))
         (name (conversation-name buffer))
         (mentions (conversation-mentions buffer))
         (count (conversation-unread buffer)))
    (ui-row :gap 3
      (when server
        (make-instance 'ui-status-led :state (case (network-status network)
                                               (:online :ok) (:offline :err) (t :warn))))
      (make-instance 'rail-item :weight 1 :text (if server name (concatenate 'string "  " name))
                     :object buffer :latched (eq buffer (current app)) :font :mono
                     :tooltip name :on-click (lambda () (visit app buffer)))
      (when (plusp count)
        (make-instance 'ui-badge :surface :pill :color-role (if (plusp mentions) :warn :accent)
                       :text (cond ((= count mentions) (format nil "@~D" mentions))
                                   ((plusp mentions) (format nil "~D  @~D" count mentions))
                                   (t (princ-to-string count))))))))

(defun refresh-rail (app)
  ;; Do not detach a pressed widget on unrelated incoming traffic.
  (let* ((networks (desk-networks (model app)))
         (key (cons (current app)
                    (loop for n in networks collect
                      (cons (network-status n)
                            (loop for b in (network-buffers n) collect
                              (list b (conversation-name b) (conversation-unread b) (conversation-mentions b))))))))
    (unless (equal key (rail-key app))
      (setf (rail-key app) key)
      (ui-rebuild-children
       (ui-widget app :networks)
       (loop for n in networks append
         (let ((rooms (rest (network-buffers n))))
           (append (list (buffer-row app (status-buffer n)))
                   (loop for kind in '(:channel :dm)
                         for title in '("CHANNELS" "DIRECT")
                         for group = (remove-if-not (lambda (b) (eq kind (conversation-kind b))) rooms)
                         when group append (cons (section-label title)
                                                 (mapcar (lambda (b) (buffer-row app b)) group)))
                   (list (make-instance 'ui-divider)))))))))

(defun member-group (record)
  (cond ((find-if (lambda (c) (find c "~&@%")) (cdr record)) :op)
        ((find #\+ (cdr record)) :voice)
        (t :regular)))

(defun participant-chip (app buffer record)
  (let* ((network (conversation-network buffer)) (nick (car record))
         (person (make-participant :nick nick :rank (cdr record) :channel (conversation-name buffer)
                                   :server (profile-host (network-profile network)))))
    (make-instance 'member-chip :object person :ptype 'participant :font :mono
                   :text (nth-value 1 (present-object person))
                   :tooltip "Message this member or right-click to inspect"
                   :action (lambda (chip)
                             (declare (ignore chip))
                             (visit app (ensure-buffer network nick))))))

(defun refresh-members (app buffer)
  (let ((key (cons buffer (conversation-roster-version buffer))))
    (unless (equal key (member-key app))
      (setf (member-key app) key)
      (let ((members (sorted-members buffer)))
        (setf (ui-label-text (ui-widget app :member-title)) (format nil "Members  ~D" (length members)))
        (ui-rebuild-children
         (ui-widget app :members)
         (if members
             (loop for group in '(:op :voice :regular)
                   for title in '("OPERATORS" "VOICE" "REGULAR")
                   for people = (remove-if-not (lambda (p) (eq group (member-group p))) members)
                   when people append (cons (section-label title)
                                            (loop for p in people collect (participant-chip app buffer p))))
             (list (ui-lbl "No channel roster" :color-role :muted :shrink-p t))))))))

(defun status-text (network)
  (format nil "~A  /  ~A" (cond ((profile-sasl-p (network-profile network)) "TLS + SASL")
                                ((profile-tls-p (network-profile network)) "TLS") (t "PLAIN TCP"))
          (network-status network)))

(defun update-counter (app text)
  (let ((badge (ui-widget app :budget)))
    (multiple-value-bind (used limit) (when (current app) (draft-size (current app) text))
      (let* ((left (when used (- limit used)))
             (role (cond ((not left) :muted) ((minusp left) :err) ((<= left 40) :warn) (t :muted))))
        (setf (ui-badge-color-role badge) role
              (ui-badge-led-role badge) (unless (eq role :muted) role)
              (ui-label-text badge)
              (if left
                  (format nil "~D / ~D bytes~A" used limit
                          (case role (:err "  OVER LIMIT") (:warn "  Near limit") (t "")))
                  "Enter to send"))))))

(defun refresh (app)
  (unless (current app) (return-from refresh))
  (let* ((buffer (current app)) (network (active-network app))
         (old (shown app)) (switched (not (eq old buffer)))
         (view (ui-widget app :history)) (log (ui-widget app :log))
         (following (>= (+ (ui-scroll-y view) (ui-h view)) (ui-h log)))
         (modes (conversation-modes buffer)) (topic (conversation-topic buffer))
         (online (eq :online (network-status network))))
    (when switched
      (when old (setf (conversation-draft old) (ui-value (composer app))))
      (setf (shown app) buffer (transcript-buffer log) buffer)
      (set-text (composer app) (conversation-draft buffer)))
    (setf (ui-node-tooltip (ui-widget app :topic)) (when (plusp (length topic)) topic)
          (ui-label-text (ui-widget app :title))
          (format nil "~A   /   ~A~@[   +~A~]" (profile-host (network-profile network))
                  (conversation-name buffer) (when (plusp (length modes)) modes))
          (ui-label-text (ui-widget app :topic))
          (case (conversation-kind buffer)
            (:dm "Direct message")
            (:server "Server messages    /join #channel to enter a room")
            (t (cond ((not (conversation-joined buffer)) "Outside channel    /join to return")
                     ((zerop (length topic)) "No topic set") (t topic))))
          (ui-label-text (ui-widget app :nick)) (network-nick network)
          (ui-label-text (ui-widget app :status)) (status-text network)
          (ui-badge-led-role (ui-widget app :status)) (if online :ok :warn)
          (ui-label-text (ui-widget app :connection))
          (if (eq (network-status network) :offline) "Reconnect" "Disconnect"))
    (update-counter app (ui-value (composer app)))
    (refresh-rail app)
    (refresh-members app buffer)
    (ui-invalidate log :layout t)
    (when (or switched following) (setf (ui-scroll-y view) most-positive-fixnum))))

(defun send-input (app)
  (let ((field (composer app)))
    (when (plusp (length (ui-value field)))
      (when (submit (model app) (ui-value field)) (set-text field ""))
      (refresh app)
      (ui-focus (ui-app-root app) field))))

(defun toggle-pane (app id)
  (let ((pane (ui-widget app id)))
    (setf (split-collapsed-p pane) (not (split-collapsed-p pane)))
    (ui-repair-root (ui-app-root app))
    (ui-focus (ui-app-root app) (composer app))))

;;; The editor only remembers which identity may use a stored password.
;;; A blank password field never transfers a secret to an edited endpoint.
(defun switch-page (app page)
  (ui-clear-secret (ui-widget app :secret))
  (setf (ui-selected-index (ui-widget app :pages)) page)
  (ui-focus (ui-app-root app) (if (zerop page) (composer app) (ui-widget app :host))))

(defun show-stored-login (app profile)
  (setf (stored-login app) profile
        (ui-value (ui-widget app :remember-password)) (not (null profile))
        (ui-visible-p (ui-widget app :forget)) (not (null profile))
        (ui-label-text (ui-widget app :password-hint))
        (if profile
            "Leave Password blank to reuse the saved login. Uncheck Remember to skip it this time."
            "Ctrl+V pastes a password. Use your username for SASL or leave SASL off for NickServ.")))

(defun forget-password (app)
  (handler-case
      (progn
        (store-password (stored-login app) nil)
        (ui-clear-secret (ui-widget app :secret))
        (show-stored-login app nil)
        (setf (ui-label-text (ui-widget app :problem)) ""))
    (error () (setf (ui-label-text (ui-widget app :problem)) "Could not remove the saved password."))))

(defun edit-profile (app &optional profile existing)
  (setf (reconnecting app) existing)
  (loop for id in '(:host :port :nickname :username :channels)
        for value in (if profile
                         (list (profile-host profile) (princ-to-string (profile-port profile))
                               (profile-nick profile) (profile-username profile)
                               (format nil "~{~A~^, ~}" (profile-channels profile)))
                         '("" "6697" "" "" ""))
        do (set-text (ui-widget app id) value))
  (setf (ui-value (ui-widget app :tls)) (or (null profile) (profile-tls-p profile))
        (ui-value (ui-widget app :sasl)) (and profile (profile-sasl-p profile))
        (ui-value (ui-widget app :remember)) (not (null (member profile (profiles app))))
        (ui-label-text (ui-widget app :cancel)) (if (current app) "Cancel" "Reset")
        (ui-label-text (ui-widget app :problem)) "")
  (show-stored-login app nil)
  (when (and profile (profile-tls-p profile))
    (handler-case
        (when (saved-password profile :present-only t) (show-stored-login app profile))
      (error () (setf (ui-label-text (ui-widget app :problem)) "Cannot read IRC passwords. Check mode 0600."))))
  (switch-page app 1))

(defun cancel-profile (app)
  (if (current app) (switch-page app 0) (edit-profile app)))

(defun refresh-profiles (app)
  (setf (ui-visible-p (ui-widget app :profile-list)) (not (null (profiles app))))
  (ui-rebuild-children
   (ui-widget app :saved)
   (loop for p in (profiles app) collect
     (let ((item p)
           (port (profile-port p))
           (mode (cond ((profile-sasl-p p) "SASL") ((profile-tls-p p) "TLS") (t "TCP"))))
       (make-instance 'rail-item :font :mono-small
                      :text (format nil "~A@~A~@[:~D~] ~A" (profile-nick p) (profile-host p)
                                    (unless (= port (if (profile-tls-p p) 6697 6667)) port) mode)
                      :tooltip (format nil "~A (~A) on ~A:~D / ~A"
                                       (profile-nick p) (profile-username p) (profile-host p) port mode)
                      :on-click (lambda () (edit-profile app item)))))))

(defun remember-profile (app profile)
  (let ((updated (cons profile (remove profile (profiles app) :test #'same-login-p))))
    (save-profiles updated)
    (setf (profiles app) updated)
    (refresh-profiles app)))

(defun connect-form (app &optional (backend (make-instance 'tcp-backend)))
  (flet ((field (id) (ui-value (ui-widget app id))))
    (when (and (field :sasl) (not (field :tls)))
      (setf (ui-label-text (ui-widget app :problem)) "Turn on TLS to use SASL.")
      (return-from connect-form))
    (handler-case
        (let* ((profile (make-irc-profile
                         :host (field :host) :port (parse-integer (field :port)) :tls-p (field :tls)
                         :sasl-p (field :sasl) :nick (field :nickname) :username (field :username)
                         :channels (channel-list (field :channels))))
               (secret (ui-widget app :secret))
               (entered (plusp (ui-secret-length secret)))
               (remember (field :remember-password)))
          (when (and (or entered remember) (not (profile-tls-p profile)))
            (error "Turn on TLS to use passwords."))
          (when (and remember (not entered)
                     (not (and (stored-login app) (same-login-p profile (stored-login app)))))
            (error "Enter a password for this server and account."))
          (let ((password (cond (entered (ui-take-secret secret))
                                (remember (saved-password profile)))))
            (unwind-protect
                 (progn
                   (when (and (or remember (profile-sasl-p profile)) (not password))
                     (error "Enter a password."))
                   (when (and password (not (profile-sasl-p profile)) (> (utf8-length password) 483))
                     (error "NickServ password exceeds 483 bytes."))
                   (when (or remember (field :remember)) (remember-profile app profile))
                   (when (and remember entered) (store-password profile password))
                   (start-network (model app) profile backend password (reconnecting app))
                   (setf password nil)) ; now owned by the worker
              (when password (fill password #\Nul))))
          (switch-page app 0)
          (refresh app))
      (error (e)
        (setf (ui-label-text (ui-widget app :problem))
              (if (typep e 'parse-error) "Enter a numeric port." (princ-to-string e)))))))

(defun connection-action (app)
  (let ((network (active-network app)))
    (case (network-status network)
      (:offline (edit-profile app (network-profile network) network))
      (:closing nil)
      (otherwise (submit (model app) "/quit") (refresh app)))))

(defun profile-editor (app)
  (flet ((field (name id &optional (type 'ui-text-input))
           (ui-row :padding 0 (ui-lbl name :min-w 134 :shrink-p t)
                   (make-instance type :id id :weight 1 :font :mono))))
    (ui-row :padding 12 :gap 12
      (ui-col :id :profile-list :padding 8 :raised-p t
        (section-label "SAVED PROFILES")
        (ui-scroll (ui-col :id :saved :padding 2) :min-w 210 :shrink-p t :auto-hide-p t))
      (ui-col :padding 12 :raised-p t :weight 1 :gap 6
        (section-label "CONNECT TO IRC")
        (field "Server" :host)
        (field "Port" :port)
        (ui-row :padding 0
          (make-instance 'ui-toggle :id :tls :label "Verified TLS" :value t)
          (make-instance 'ui-toggle :id :sasl :label "SASL PLAIN")
          (make-instance 'ui-toggle :id :remember :label "Save profile"
                         :action (lambda (n)
                                   (unless (ui-value n)
                                     (setf (ui-value (ui-widget app :remember-password)) nil)))))
        (field "Nickname" :nickname)
        (field "Username" :username)
        (field "Channels (CSV)" :channels)
        (field "Password" :secret 'ui-secret-input)
        (ui-row :padding 0
          (make-instance 'ui-toggle :id :remember-password :label "Remember password"
                         :tooltip "Save profile and password locally in separate files. Passwords are unencrypted (0600)."
                         :action (lambda (n)
                                   (when (ui-value n) (setf (ui-value (ui-widget app :remember)) t))))
          (ui-btn "Forget password" (lambda () (forget-password app)) :id :forget))
        (make-instance 'ui-wrapped-label :id :password-hint :color-role :muted :text "")
        (make-instance 'ui-wrapped-label :color-role :muted
                       :text "Saved passwords are unencrypted in an owner-only file (0600).")
        (ui-lbl "" :id :problem :color-role :err :shrink-p t)
        (ui-row :padding 0
          (ui-btn "Connect" (lambda () (connect-form app)) :primary t :id :connect)
          (ui-btn "Cancel" (lambda () (cancel-profile app)) :id :cancel))))))

(defun chat-page (app)
  (let* ((left
           (ui-col :padding 4 :min-w 150
             (ui-btn "+ Add server" (lambda () (edit-profile app)) :id :add :primary t)
             (ui-scroll (ui-col :id :networks :gap 3 :padding 2) :shrink-p t :auto-hide-p t)
             (ui-btn "Disconnect" (lambda () (connection-action app)) :id :connection)))
         (right
           (ui-col :padding 4 :min-w 124
             (ui-lbl "" :id :member-title :font :mono :shrink-p t)
             (ui-scroll (ui-col :id :members :gap 3 :padding 2) :shrink-p t :auto-hide-p t)
             (ui-lbl "Click to message" :color-role :muted :font :mono-small :shrink-p t)))
         (center
           (ui-col :padding 4 :gap 5 :min-w 264
             (ui-well :gap 0 :padding 4
               (ui-lbl "" :font :mono :color-role :accent :id :title :shrink-p t)
               (ui-lbl "" :id :topic :shrink-p t))
             (ui-scroll (make-instance 'transcript :id :log)
                        :id :history :shrink-p t :well-p t)
             ;; The shared composer measures the whole offered width. Give it
             ;; its own row so wraps and hit testing use the same dimensions.
             (make-instance 'generix.side2-ui:chat-composer-input :id :compose :font :mono
                            :placeholder "Message or /command"
                            :tooltip "Enter sends. Tab completes a nickname. Type /help for commands."
                            :on-change (lambda (input text) (declare (ignore input)) (update-counter app text))
                            :action (lambda (input) (declare (ignore input)) (send-input app)))
             (ui-row :padding 0
               (make-instance 'ui-badge :id :nick :weight 1 :color-role :ok)
               (make-instance 'ui-badge :id :budget :surface :chrome
                              :tooltip "UTF-8 payload after reserving the sender, target, command and CRLF.")
               (ui-btn "Send" (lambda () (send-input app)) :primary t :id :send))))
         (inner (make-instance 'ui-split-pane :id :right :ratio 0.78f0 :preserve-ratio-p t
                               :collapse-side :second :click-sash-to-reopen-p t :min-w 300
                               :children (list center right))))
    (ui-col :padding 4
      (ui-toolbar :raised-p t
        (ui-btn "Networks" (lambda () (toggle-pane app :left)) :id :toggle-left)
        (make-instance 'ui-badge :id :status :weight 1 :color-role :accent)
        (make-instance 'ui-toggle :label "Alerts" :value (desk-notify (model app))
                       :action (lambda (n) (setf (desk-notify (model app)) (ui-value n))))
        (ui-btn "Commands" (lambda () (submit (model app) "/help") (refresh app)))
        (ui-btn "Members" (lambda () (toggle-pane app :right)) :id :toggle-right))
      (make-instance 'ui-split-pane :id :left :ratio 0.19f0 :preserve-ratio-p t :weight 1
                     :collapse-side :first :click-sash-to-reopen-p t :children (list left inner)))))

(defun poll-irc (session)
  "Deliver pending IRC messages on the compositor thread, doing no work on an idle frame."
  (dolist (window (session:session-native-windows session))
    (let ((app (win:native-window-app window)))
      (when (and (typep app 'irc-app) (win:native-window-live-p window))
        (let* ((desk (model app))
               (focused (and (desk-current desk)
                             (= (generix.tier1:engine-focused-surface-id (session:session-engine session))
                                (generix.tier1:surface-entry-id (win:window-entry window)))
                             (zerop (ui-selected-index (ui-widget app :pages)))))
               (changed nil))
          (when (and focused (not (desk-focused desk)) (plusp (conversation-unread (current app))))
            (select-buffer desk (current app))
            (setf changed t))
          (setf (desk-focused desk) focused)
          (dolist (network (desk-networks desk))
            (let* ((profile (network-profile network)) (before (profile-channels profile)))
              (when (drain-network desk network)
                (setf changed t)
                (when (and (not (equal before (profile-channels profile)))
                           (member profile (profiles app)))
                  (handler-case (save-profiles (profiles app))
                    (error () (append-entry (status-buffer network) :error
                                            "Could not save channels for the next login.")))))))
          (when changed (refresh app)))))))

(defmethod initialize-instance :after ((app irc-app) &key)
  (ui-attach (ui-app-root app)
             (ui-register-widget app :pages
               (make-instance 'ui-deck :id :pages :children (list (chat-page app) (profile-editor app)))))
  (setf (profiles app) (ignore-errors (load-profiles)))
  (refresh-profiles app)
  (edit-profile app)
  (session:register-session-poller :irc 'poll-irc))

(defun paste-irc (app field engine)
  ;; Both HALs return a fresh string. Erase the local copy, leaving the
  ;; system clipboard and the global no-paste policy for secrets alone.
  (let ((clip (ignore-errors (generix.hal:backend-clipboard-get (generix.tier1:engine-backend engine)))))
    (when (plusp (length clip))
      (unwind-protect
           (if (eq field (composer app))
               ;; A single editable draft. Never submit a second command
               ;; (or silently lose the rest of a multi-line selection).
               (ui-text-insert field
                               (with-output-to-string (out)
                                 (loop for ch across clip for i from 0
                                       unless (and (plusp i) (char= ch #\Newline)
                                                   (char= (char clip (1- i)) #\Return))
                                         do (write-char (if (graphic-char-p ch) ch #\Space) out))))
               (let ((problem (ui-widget app :problem)))
                 (handler-case
                     (let ((end (or (position-if-not #'graphic-char-p clip) (length clip))))
                       (unless (and (plusp end)
                                    (not (position-if-not (lambda (c) (member c '(#\Return #\Newline)))
                                                          clip :start end)))
                         (error "Invalid password."))
                       ;; The masked input ignores trailing line endings.
                       (ui-text-insert field clip)
                       (setf (ui-label-text problem) ""))
                   (error () (setf (ui-label-text problem)
                                   "Paste one password of up to 128 characters.")))))
        (fill clip #\Nul)))))

(defmethod win:app-handle-key ((app irc-app) win engine kc ks mods state)
  (let ((field (ui-focused-node (ui-app-root app))))
    (when (and (= state 1) (or (eq field (composer app)) (eq field (ui-widget app :secret)))
               (or (and (logbitp 2 mods) (member ks '(#x76 #x56)))
                   (and (logbitp 0 mods) (= ks #xff63))))
      (paste-irc app field engine)
      (return-from win:app-handle-key t))
    ;; IRC has no literal newlines. Keep modified Return from sending
    ;; unexpectedly or leaving a draft that cannot be encoded.
    (when (and (= state 1) (eq field (composer app))
               (or (and (member ks '(#xff0d #xff8d)) (logtest mods #x9))
                   (and (logbitp 2 mods) (member ks '(#x6a #x4a)))))
      (return-from win:app-handle-key t)))
  (when (and (= state 1) (zerop mods))
    (cond
      ((and (= ks #xff1b) (= 1 (ui-selected-index (ui-widget app :pages))))
       (cancel-profile app)
       (return-from win:app-handle-key t))
      ((and (= ks #xff09) (eq (ui-focused-node (ui-app-root app)) (composer app)))
       (let ((text (complete-nick (current app) (ui-value (composer app)))))
         (when text (set-text (composer app) text) (return-from win:app-handle-key t))))))
  (call-next-method))

(defmethod win:app-window-closing :after ((app irc-app) window)
  (ui-clear-secret (ui-widget app :secret))
  (dolist (network (desk-networks (model app)))
    (backend-close (network-backend network)))
  (when (eq window *irc-window*) (setf *irc-window* nil))
  (unless (and session:*active-session*
               (loop for other in (session:session-native-windows session:*active-session*)
                     thereis (and (not (eq other window)) (win:native-window-live-p other)
                                  (typep (win:native-window-app other) 'irc-app))))
    (session:unregister-session-poller :irc)))

(define-application irc (:title "IRC" :default-activity :dev)
  "IRC channels and direct messages over TCP or verified TLS."
  (make-instance 'irc-app))

(defun open-irc ()
  "Open the IRC desktop or raise its existing window. No automatic network connections."
  (let ((window (session:open-session-tool 'irc :existing *irc-window*)))
    (when (win:native-window-live-p window) (setf *irc-window* window))))

(defun upgrade-irc-window (app)
  ;; Loading the first live package over a built-in window leaves the old
  ;; retained widgets in place. Keep its connections and unsent drafts.
  (let* ((pages (ui-widget app :pages)) (page (ui-selected-index pages))
         (fields '(:host :port :nickname :username :channels :tls :sasl :remember))
         (values (mapcar (lambda (id) (ui-value (ui-widget app id))) fields)))
    (when (shown app) (setf (conversation-draft (shown app)) (ui-value (composer app))))
    (ui-clear-secret (ui-widget app :secret))
    (setf (shown app) nil (rail-key app) nil (member-key app) nil)
    (ui-rebuild-children pages (list (chat-page app) (profile-editor app)))
    (refresh-profiles app)
    (show-stored-login app nil)
    (loop for id in fields for value in values for field = (ui-widget app id)
          do (if (stringp value) (set-text field value) (setf (ui-value field) value)))
    (setf (ui-label-text (ui-widget app :cancel)) (if (current app) "Cancel" "Reset"))
    (refresh app)
    (switch-page app page)))

(when (win:native-window-live-p *irc-window*)
  (let ((app (win:native-window-app *irc-window*)))
    (unless (ui-widget app :budget) (upgrade-irc-window app))))

(defun irc-package-version ()
  "Return the version of the live IRC package."
  "0.1.0")

(defun irc-package-self-check ()
  "Exercise IRC framing and UTF-8 accounting offline before hot-loading."
  (let* ((line (format-irc-line "PRIVMSG" :params '("#irc") :trailing "café"))
         (msg (parse-irc-line line)))
    (assert (and (equal "PRIVMSG" (message-command msg))
                 (equal '("#irc") (message-params msg))
                 (= 5 (utf8-length (message-trailing msg)))))
    (list :ok t :app :irc :version (irc-package-version))))
