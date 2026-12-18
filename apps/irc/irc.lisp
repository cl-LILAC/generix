;;;; Retained IRC desk. Only the session poller consumes worker replies.
(in-package #:generix.irc)

(defclass irc-app (ui-window-app)
  ((desk :initform (make-desk) :reader model)
   (profiles :initform nil :accessor profiles)
   (reconnect :initform nil :accessor reconnecting)
   (shown :initform nil :accessor shown)
   (member-key :initform nil :accessor member-key)
   (rail-key :initform nil :accessor rail-key))
  (:default-initargs :title "IRC  /  Messaging")
  (:documentation "Multi-network IRC window with an offline workshop and optional live connections."))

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
(defun active-network (app) (conversation-network (current app)))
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
  (format nil "~A  /  ~A" (cond ((typep (network-backend network) 'mock-backend) "DEMO")
                                ((profile-sasl-p (network-profile network)) "TLS + SASL")
                                ((profile-tls-p (network-profile network)) "TLS") (t "PLAIN TCP"))
          (network-status network)))

(defun refresh (app)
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

;;; Connection editor. Only non-secret fields are restored or persisted.
(defun switch-page (app page)
  (ui-clear-secret (ui-widget app :secret))
  (setf (ui-selected-index (ui-widget app :pages)) page)
  (ui-focus (ui-app-root app) (if (zerop page) (composer app) (ui-widget app :host))))

(defun edit-profile (app profile &optional existing)
  (setf (reconnecting app) existing)
  (loop for id in '(:host :port :nickname :username :channels)
        for value in (list (profile-host profile) (princ-to-string (profile-port profile))
                           (profile-nick profile) (profile-username profile)
                           (format nil "~{~A~^, ~}" (profile-channels profile)))
        do (set-text (ui-widget app id) value))
  (setf (ui-value (ui-widget app :tls)) (profile-tls-p profile)
        (ui-value (ui-widget app :sasl)) (profile-sasl-p profile)
        (ui-label-text (ui-widget app :problem)) "")
  (switch-page app 1))

(defun refresh-profiles (app)
  (ui-rebuild-children
   (ui-widget app :saved)
   (loop for p in (profiles app) collect
     (let ((item p))
       (ui-btn (format nil "~A @ ~A" (profile-nick p) (profile-host p))
               (lambda () (edit-profile app item)))))))

(defun remember-profile (app profile)
  (let ((updated (cons profile
                       (remove-if (lambda (p)
                                    (and (string-equal (profile-host p) (profile-host profile))
                                         (same-name-p (profile-nick p) (profile-nick profile))))
                                  (profiles app)))))
    (save-profiles updated)
    (setf (profiles app) updated)
    (refresh-profiles app)))

(defun connect-form (app)
  (flet ((field (id) (ui-value (ui-widget app id))))
    (when (and (field :sasl) (not (field :tls)))
      (setf (ui-label-text (ui-widget app :problem)) "Turn on TLS to use SASL.")
      (return-from connect-form))
    (handler-case
        (let* ((profile (make-irc-profile
                         :host (field :host) :port (parse-integer (field :port)) :tls-p (field :tls)
                         :sasl-p (field :sasl) :nick (field :nickname) :username (field :username)
                         :channels (channel-list (field :channels))))
               (secret (ui-widget app :secret)))
          (when (and (plusp (ui-secret-length secret)) (not (profile-tls-p profile)))
            (error "Turn on TLS to use NickServ."))
          (when (and (profile-sasl-p profile) (zerop (ui-secret-length secret)))
            (error "Enter your SASL password."))
          (when (field :remember) (remember-profile app profile))
          (start-network (model app) profile (make-instance 'tcp-backend)
                         (when (plusp (ui-secret-length secret)) (ui-take-secret secret))
                         (reconnecting app))
          (switch-page app 0)
          (refresh app))
      (error (e)
        (setf (ui-label-text (ui-widget app :problem))
              (if (typep e 'parse-error) "Enter a numeric port." (princ-to-string e)))))))

(defun connection-action (app)
  (let* ((network (active-network app)) (profile (network-profile network)))
    (case (network-status network)
      (:offline
       (if (typep (network-backend network) 'mock-backend)
           (progn (start-network (model app) profile (make-instance 'mock-backend) nil network)
                  (refresh app))
           (edit-profile app profile network)))
      (:closing nil)
      (otherwise (submit (model app) "/quit") (refresh app)))))

(defun profile-editor (app)
  (flet ((field (name id &optional (type 'ui-text-input))
           (ui-row :padding 0 (ui-lbl name :min-w 134 :shrink-p t)
                   (make-instance type :id id :weight 1 :font :mono))))
    (ui-row :padding 12 :gap 12
      (ui-col :padding 8 :raised-p t
        (section-label "SAVED PROFILES")
        (ui-scroll (ui-col :id :saved :padding 2) :min-w 210 :shrink-p t :auto-hide-p t))
      (ui-col :padding 12 :raised-p t :weight 1 :gap 6
        (section-label "CONNECT TO IRC")
        (field "Server" :host)
        (field "Port" :port)
        (ui-row :padding 0
          (make-instance 'ui-toggle :id :tls :label "Verified TLS" :value t)
          (make-instance 'ui-toggle :id :sasl :label "SASL PLAIN")
          (make-instance 'ui-toggle :id :remember :label "Save profile"))
        (field "Nickname" :nickname)
        (field "Username" :username)
        (field "Channels (CSV)" :channels)
        (field "Password" :secret 'ui-secret-input)
        (make-instance 'ui-wrapped-label :color-role :muted
                       :text "Use your username for SASL or leave SASL off for NickServ. Passwords are never saved.")
        (ui-lbl "" :id :problem :color-role :err :shrink-p t)
        (ui-row :padding 0
          (ui-btn "Connect" (lambda () (connect-form app)) :primary t :id :connect)
          (ui-btn "Cancel" (lambda () (switch-page app 0)) :id :cancel))))))

(defun chat-page (app)
  (let* ((left
           (ui-col :padding 4 :min-w 150
             (ui-btn "+ Add server" (lambda () (edit-profile app (make-irc-profile :host "irc.libera.chat"
                                                                                    :nick "guest")))
                     :id :add :primary t)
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
             (ui-row :padding 0
               (make-instance 'ui-badge :id :nick :color-role :ok)
               (make-instance 'ui-text-input :id :compose :weight 1 :font :mono
                              :tooltip "Enter sends. Tab completes a nickname. Type /help for commands."
                              :action (lambda (input) (declare (ignore input)) (send-input app)))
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
               (focused (and (= (generix.tier1:engine-focused-surface-id (session:session-engine session))
                                (generix.tier1:surface-entry-id (win:window-entry window)))
                             (zerop (ui-selected-index (ui-widget app :pages)))))
               (changed nil))
          (when (and focused (not (desk-focused desk)) (plusp (conversation-unread (current app))))
            (select-buffer desk (current app))
            (setf changed t))
          (setf (desk-focused desk) focused)
          (dolist (network (desk-networks desk))
            (when (drain-network desk network) (setf changed t)))
          (when changed (refresh app)))))))

(defmethod initialize-instance :after ((app irc-app) &key)
  (ui-attach (ui-app-root app)
             (ui-register-widget app :pages
               (make-instance 'ui-deck :id :pages :children (list (chat-page app) (profile-editor app)))))
  (setf (profiles app) (ignore-errors (load-profiles)))
  (refresh-profiles app)
  (let ((demo (start-network (model app)
                             (make-irc-profile :host "Workshop" :nick "you"
                                               :channels '("#generix" "#afterhours"))
                             (make-instance 'mock-backend))))
    (drain-network (model app) demo)
    (drain-network (model app) demo))
  (refresh app)
  (ui-focus (ui-app-root app) (composer app))
  (session:register-session-poller :irc 'poll-irc))

(defmethod win:app-handle-key ((app irc-app) win engine kc ks mods state)
  (when (and (= state 1) (zerop mods))
    (cond
      ((and (= ks #xff1b) (= 1 (ui-selected-index (ui-widget app :pages))))
       (switch-page app 0)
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
