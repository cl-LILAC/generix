(in-package #:generix.side2-ui)

;;; Side2 Mission Control: a retained generix.ui view of the side2d object
;;; model, plus the desktop toasts for agents that need the user.
;;;
;;; Everything here runs on the compositor thread. MISSION-CONTROL-SYNC is
;;; called every step and compares one generation counter; the widget tree is
;;; only touched when the model actually changed.

(defvar *side2-auto-connect* t
  "When true, opening Mission Control with no endpoint configured connects to
the default side2d socket.")

(defun ensure-side2-connection ()
  (when (and *side2-auto-connect* (null (side2-endpoints)))
    (side2-connect))
  (side2-endpoints))

;;; ---------------------------------------------------------------------------
;;; Attention toasts
;;; ---------------------------------------------------------------------------

(defvar *attention-queue* nil "Model events awaiting SIDE2-FLUSH-ATTENTION, newest first.")

(defun note-side2-event (kind object)
  "Hook for GENERIX.SIDE2: remember events that may deserve a toast."
  (when (member kind '(:agent-blocked :prompt-opened :link))
    (push (cons kind object) *attention-queue*)))
(setf *side2-event-hook* 'note-side2-event)

(defun open-mission-control ()
  (ignore-errors (invoke-command 'open-side2-mission-control nil)))

(defun side2-flush-attention ()
  "Turn the events of one poll into toasts. An agent that blocks because it
opened a prompt gets the prompt toast only."
  (let ((events (nreverse (shiftf *attention-queue* nil))))
    (dolist (event events)
      (destructuring-bind (kind . object) event
        (ecase kind
          (:prompt-opened
           (when (side2-prompt-open-p object)
             (let ((agent (side2-prompt-agent object)))
               (push-notification
                :app-name "side2"
                :summary (display-text (format nil "~A asks"
                                               (if agent (side2-agent-name agent) "An agent"))
                                       40)
                :body (display-text (side2-prompt-question object) 90)
                :urgency :critical :timeout-ms 12000 :action-fn #'open-mission-control))))
          (:agent-blocked
           (when (and (eq (side2-agent-state object) :blocked)
                      (notany (lambda (prompt)
                                (= (side2-prompt-session-id prompt) (side2-object-id object)))
                              (side2-open-prompts)))
             (push-notification
              :app-name "side2"
              :summary (display-text (format nil "~A is blocked" (side2-agent-name object)) 40)
              :body (display-text (let ((detail (side2-agent-detail object)))
                                    (if (plusp (length detail)) detail "Waiting for you"))
                                  90)
              :timeout-ms 9000 :action-fn #'open-mission-control)))
          (:link
           (when (eq (endpoint-state object) :version-mismatch)
             (push-notification
              :app-name "side2"
              :summary "side2d protocol mismatch"
              :body (display-text (endpoint-message object) 110)
              :urgency :critical :timeout-ms 12000 :action-fn #'open-mission-control))))))
    (and events t)))

;;; ---------------------------------------------------------------------------
;;; Widgets
;;; ---------------------------------------------------------------------------

(defclass mission-control-app (ui-window-app)
  ((widgets :initform (make-hash-table) :reader widgets)
   (generation :initform -1 :accessor seen-generation)
   (prompt :initform nil :accessor selected-prompt)
   (card-key :initform :unset :accessor card-key)
   (chips :initform (make-hash-table) :reader chip-table)
   (auto-expanded :initform (make-hash-table) :reader auto-expanded)
   (note :initform "" :accessor note)
   (on-close :initform nil :accessor on-close))
  (:default-initargs :title "Side2 Mission Control"))

(defun widget (app id) (gethash id (widgets app)))
(defun control (app type id &rest args)
  (setf (gethash id (widgets app)) (apply #'make-instance type :id id args)))
(defun button (text action &rest args)
  (apply #'make-instance 'ui-button :label text
         :action (lambda (node) (declare (ignore node)) (funcall action)) args))
(defun column (&rest children) (make-instance 'ui-vstack :children children))
(defun strip (&rest children) (make-instance 'ui-hstack :children children))
(defun scroller (content) (make-instance 'ui-scroll-view :children (list content) :weight 1))
(defun label (text) (make-instance 'ui-label :text text))

(defclass status-badge (ui-label) ())
(defmethod ui-render ((node status-badge) canvas theme root)
  (let ((ramp (theme-chrome-ramp theme)))
    (canvas-fill-bevel-rect canvas (ui-draw-x node root) (ui-draw-y node root)
                            (ui-w node) (ui-h node) (bevel-ramp-base ramp)
                            (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :sunken-p t)
    (call-next-method)))

;;; A question wraps against the card's width instead of widening the window.
(defclass wrapped-label (ui-label) ())
(defun wrapped-lines (text width)
  (let ((limit (max 24 (- width 12))) (lines nil) (line ""))
    (dolist (word (uiop:split-string text :separator " "))
      (let ((candidate (if (plusp (length line)) (concatenate 'string line " " word) word)))
        (if (or (zerop (length line)) (<= (measure-text candidate :font :ui) limit))
            (setf line candidate)
            (progn (push line lines) (setf line word)))))
    (nreverse (cons line lines))))
(defmethod ui-measure ((node wrapped-label) w h)
  (values 56 (+ 6 (* 18 (length (wrapped-lines (ui-label-text node) w))))))
(defmethod ui-render ((node wrapped-label) canvas theme root)
  (loop for line in (wrapped-lines (ui-label-text node) (ui-w node))
        for y from (+ (ui-draw-y node root) 3) by 18
        do (canvas-draw-text canvas line (+ (ui-draw-x node root) 5) y
                             (bevel-ramp-fg (theme-chrome-ramp theme)) :font :ui)))

;;; The sash starts at a fraction of the pane until the user drags it.
(defclass fraction-split (ui-split-pane)
  ((fraction :initarg :fraction :reader split-fraction)))
(defmethod ui-layout :before ((node fraction-split) x y w h)
  (let ((extent (if (eq (generix.ui::split-orientation node) :horizontal) w h)))
    (when (and (null (ui-sash-position node)) (plusp extent))
      (setf (ui-sash-position node) (floor (* (split-fraction node) (max 0 (- extent 8))))))))

(defun set-text (node text)
  (unless (string= text (ui-label-text node)) (setf (ui-label-text node) text)))
(defun set-rows (table rows)
  (unless (equal rows (ui-rows table)) (setf (ui-rows table) rows)))

;;; ---------------------------------------------------------------------------
;;; Model -> rows
;;; ---------------------------------------------------------------------------

(defun link-text (endpoint)
  (let ((daemon (endpoint-daemon endpoint)))
    (ecase (endpoint-state endpoint)
      (:connected (format nil "CONNECTED rev ~D~:[ (syncing)~;~]"
                          (if daemon (side2-daemon-version daemon) 0)
                          (endpoint-synced-p endpoint)))
      (:connecting "CONNECTING")
      (:disconnected "OFFLINE, reconnecting")
      (:version-mismatch "PROTOCOL MISMATCH")
      (:unavailable "UNAVAILABLE")
      (:closed "CLOSED"))))

(defun tree-rows ()
  (loop for endpoint in (side2-endpoints)
        for daemon = (endpoint-daemon endpoint)
        for text = (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 60)
        collect
        (if daemon
            (list* daemon text
                   (loop for space in (side2-daemon-spaces daemon)
                         collect
                         (list* space
                                (display-text
                                 (format nil "~A~:[~;  (active)~]" (side2-space-name space)
                                         (= (side2-object-id space)
                                            (side2-daemon-active-space-id daemon)))
                                 48)
                                (loop for tab in (side2-space-tabs space)
                                      collect
                                      (list* tab
                                             (display-text
                                              (format nil "~A~:[~;  [pinned]~]"
                                                      (side2-tab-title tab) (side2-tab-pinned-p tab))
                                              48)
                                             (loop for pane in (side2-tab-panes tab)
                                                   collect (list pane (side2-pane-label pane))))))))
            (list endpoint text))))

(defun agent-rank (agent)
  (or (position (side2-agent-state agent) '(:blocked :working :idle :exited :unknown)) 5))

(defun agent-rows ()
  (loop for agent in (stable-sort (side2-all-agents) #'< :key #'agent-rank)
        collect (list agent (side2-agent-name agent)
                      (agent-state-label (side2-agent-state agent))
                      (display-text (side2-agent-detail agent) 44))))

(defun terminal-rows ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for terminal in (side2-daemon-terminals daemon)
                       collect
                       (list terminal
                             (format nil "terminal #~D" (side2-object-id terminal))
                             (format nil "~Dx~D" (side2-terminal-cols terminal)
                                     (side2-terminal-rows terminal))
                             (format nil "~:[exited ~D~;alive~*~]~:[~; attention~]~:[~; unread~]"
                                     (side2-terminal-alive-p terminal)
                                     (side2-terminal-exit-status terminal)
                                     (side2-terminal-attention-p terminal)
                                     (side2-terminal-unread-p terminal))))))

(defun buffer-rows ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for buffer in (side2-daemon-buffers daemon)
                       collect
                       (list buffer
                             (display-text (file-namestring (side2-buffer-path buffer)) 36)
                             (format nil "rev ~D" (side2-buffer-revision buffer))
                             (if (side2-buffer-dirty-p buffer) "modified" "clean")))))

(defun prompt-rows ()
  (loop for prompt in (side2-open-prompts)
        for agent = (side2-prompt-agent prompt)
        collect (list prompt (format nil "prompt #~D" (side2-object-id prompt))
                      (if agent (side2-agent-name agent) "--")
                      (display-text (side2-prompt-question prompt) 44))))

;;; ---------------------------------------------------------------------------
;;; Refresh
;;; ---------------------------------------------------------------------------

(defun expand-new-branches (app tree rows)
  "Open each daemon, Space and Tab the first time it appears. The user's later
collapses are theirs to keep."
  (labels ((visit (row)
             (when (cddr row)
               (unless (gethash (first row) (auto-expanded app))
                 (setf (gethash (first row) (auto-expanded app)) t)
                 (pushnew (first row) (generix.ui::tree-expanded tree)))
               (mapc #'visit (cddr row)))))
    (mapc #'visit rows)))

(defun refresh-chips (app)
  "One retained chip per live object of interest: daemons, busy agents, prompts."
  (let* ((objects (append (loop for endpoint in (side2-endpoints)
                                collect (or (endpoint-daemon endpoint) endpoint))
                          (remove-if-not (lambda (agent)
                                           (member (side2-agent-state agent) '(:blocked :working)))
                                         (stable-sort (side2-all-agents) #'< :key #'agent-rank))
                          (side2-open-prompts)))
         (shown (subseq objects 0 (min 6 (length objects))))
         (table (chip-table app)))
    (maphash (lambda (object chip) (declare (ignore chip))
               (unless (member object shown) (remhash object table)))
             table)
    (let ((chips (loop for object in shown
                       collect (or (gethash object table)
                                   (setf (gethash object table)
                                         (make-instance 'ui-presentation-chip :object object
                                                        :ptype (present-object object)))))))
      (unless (equal chips (ui-children (widget app :chips)))
        (ui-rebuild-children (widget app :chips) chips))
      ;; Chip captions are live presentations; their widths follow the model.
      (ui-invalidate (widget app :chips) :layout t))))

(defun current-prompt (app)
  (let ((open (side2-open-prompts)))
    (if (member (selected-prompt app) open)
        (selected-prompt app)
        (setf (selected-prompt app) (first open)))))

(defun answer (app prompt index)
  (multiple-value-bind (sent problem)
      (if (minusp index)
          (invoke-command 'side2-cancel-prompt prompt)
          (invoke-command 'side2-answer-prompt prompt index))
    (setf (note app) (if sent "Answer sent to side2d" (or problem "The answer was not sent")))
    (refresh app)))

(defun refresh-card (app)
  (let* ((prompt (current-prompt app))
         (key (if prompt (list prompt (side2-prompt-status prompt)) (list :idle (note app)))))
    (unless (equal key (card-key app))
      (setf (card-key app) key)
      (ui-rebuild-children
       (widget app :card)
       (if prompt
           (let ((agent (side2-prompt-agent prompt))
                 (open (eq (side2-prompt-status prompt) :open)))
             (append
              (list (apply #'strip
                           (loop for object in (list prompt agent)
                                 when object
                                   collect (make-instance 'ui-presentation-chip :object object
                                                          :ptype (present-object object))))
                    (label (format nil "~A asks:" (if agent (side2-agent-name agent) "An agent")))
                    (make-instance 'wrapped-label
                                   :text (display-text (side2-prompt-question prompt) 400)))
              (loop for option in (side2-prompt-options prompt) for index from 0
                    collect (let ((choice index))
                              (button (format nil "~D   ~A" (1+ index) (display-text option 60))
                                      (lambda () (answer app prompt choice))
                                      :id (list :option index) :enabled-p open
                                      :primary (zerop index))))
              (list (button "Dismiss question" (lambda () (answer app prompt -1))
                            :id :dismiss :enabled-p open)
                    (label (if open "Your answer goes to the waiting agent."
                               "Sending answer to side2d...")))))
           (list (label "No agent is waiting on you.")
                 (make-instance 'wrapped-label :text (note app))))))))

(defun refresh (app)
  (let ((tree (widget app :tree)) (rows (tree-rows)))
    (expand-new-branches app tree rows)
    (unless (equal rows (ui-rows tree)) (setf (ui-rows tree) rows)))
  (set-rows (widget app :agents) (agent-rows))
  (set-rows (widget app :terminals) (terminal-rows))
  (set-rows (widget app :buffers) (buffer-rows))
  (set-rows (widget app :prompts) (prompt-rows))
  (refresh-chips app)
  (refresh-card app)
  (let ((endpoint (first (side2-endpoints))))
    (set-text (widget app :link)
              (if endpoint
                  (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 48)
                  "No side2d endpoint"))
    (set-text (widget app :detail)
              (display-text
               (cond ((null endpoint) "Connect to a side2d to see its spaces and agents.")
                     ((plusp (length (endpoint-message endpoint))) (endpoint-message endpoint))
                     (t (multiple-value-bind (blocked working idle prompts) (side2-agent-summary)
                          (format nil "~D blocked   ~D working   ~D idle   ~D open prompt~:P"
                                  blocked working idle prompts))))
               110))))

(defun mission-control-sync (app)
  "Compositor thread only. An unchanged model leaves the retained tree untouched."
  (let ((generation (side2-model-generation)))
    (unless (= generation (the fixnum (seen-generation app)))
      (setf (seen-generation app) generation)
      (refresh app)
      t)))

(defun describe-selection (app object)
  (setf (note app) (nth-value 1 (present-object object)))
  (setf (card-key app) :unset)
  (refresh-card app))

(defmethod initialize-instance :after ((app mission-control-app) &key)
  (let* ((tree (control app 'ui-tree :tree :headers '("Daemons / Spaces / Tabs / Panes")
                        :action (lambda (n) (describe-selection app (ui-value n)))))
         (agents (control app 'ui-table :agents :headers '("Agent" "State" "Detail")
                          :action (lambda (n)
                                    (let* ((agent (ui-value n))
                                           (prompt (find (side2-object-id agent) (side2-open-prompts)
                                                         :key #'side2-prompt-session-id)))
                                      (when prompt (setf (selected-prompt app) prompt))
                                      (describe-selection app agent)))))
         (status (column
                  (control app 'ui-table :terminals :headers '("Terminal" "Size" "Status")
                           :action (lambda (n) (describe-selection app (ui-value n))))
                  (control app 'ui-table :buffers :headers '("Buffer" "Revision" "State")
                           :action (lambda (n) (describe-selection app (ui-value n))))))
         (prompts (control app 'ui-table :prompts :headers '("Prompt" "Agent" "Question")
                           :action (lambda (n)
                                     (setf (selected-prompt app) (ui-value n)
                                           (card-key app) :unset)
                                     (refresh-card app))))
         (tabs (control app 'ui-tab-view :tabs :min-w 120 :min-h 72
                        :titles '("Agents" "Status" "Prompts")
                        :children (mapcar #'scroller (list agents status prompts))))
         (card (make-instance 'ui-scroll-view :weight 1
                              :children (list (control app 'ui-vstack :card))))
         (right (control app 'fraction-split :right :orientation :vertical :fraction 1/2
                         :children (list tabs card)))
         (outer (control app 'fraction-split :outer :fraction 3/10 :weight 1
                         :children (list (make-instance 'ui-scroll-view :min-w 80
                                                        :children (list tree))
                                         right)))
         (toolbar (strip (button "RECONNECT"
                                 (lambda ()
                                   (dolist (endpoint (or (side2-endpoints) (ensure-side2-connection)))
                                     (invoke-command 'side2-reconnect endpoint)))
                                 :id :reconnect)
                         (button "RESNAPSHOT"
                                 (lambda ()
                                   (dolist (endpoint (side2-endpoints))
                                     (invoke-command 'side2-refresh endpoint)))
                                 :id :resnapshot)
                         (control app 'status-badge :link)
                         (control app 'status-badge :detail :weight 1))))
    (ui-attach (ui-app-root app)
               (column toolbar (control app 'ui-hstack :chips) outer))
    (mission-control-sync app)
    (ui-focus (ui-app-root app) tabs)))

(defmethod app-window-closing :after ((app mission-control-app) win)
  (when (on-close app) (funcall (shiftf (on-close app) nil) win)))

(define-application side2-mission-control
    (:title "Side2 Mission Control" :default-activity :dev)
  "Watch side2d spaces, tabs and coding agents live, and answer their questions."
  (make-instance 'mission-control-app))
