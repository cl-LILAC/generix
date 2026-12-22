;;;; Session-only sources. Read the owning UI models on the session thread.
;;;; No live line, message, query or selection crosses the saved-index boundary.
(in-package #:generix.atlas)

(defconstant +live-characters+ (* 1024 1024))
(defconstant +chat-tail+ 120)

(defun stale-live-result ()
  ;; A closed document or revised message cannot be repaired by rescanning disk.
  (notice "This result changed or closed. Search again for its current location."))

(defun editor-window ()
  (let* ((session generix.session:*active-session*)
         (win (and session (generix.session:session-editor-win session))))
    (and (win:native-window-live-p win) win)))

(defun editor-buffers ()
  (let ((win (editor-window)))
    (when win (ed:editor-buffers (win:native-window-app win)))))

(defun workbench-buffers ()
  (let ((app (wb::picker-workbench)))
    (when app (wb::documents app))))

(defun notebook-page (buffer)
  (let ((app (wb::picker-workbench)))
    (and app (wb::notes-model app) (wb::note-buffer-p app buffer))))

(defun searchable-buffer-p (buffer)
  (let ((page (notebook-page buffer)))
    (or (null page)
        (and (eq :local (wb::page-kind page)) (setting-value :atlas-notes-p)))))

(defun current-buffer-p (owner buffer revision)
  ;; Buffer names and paths can collide. Never open a replacement document.
  (and (setting-value :atlas-buffers-p) (searchable-buffer-p buffer)
       (= revision (ed:buffer-revision buffer))
       (if (eq owner (wb::picker-workbench))
           (member buffer (workbench-buffers))
           (and (eq owner (editor-window)) (member buffer (editor-buffers))))))

(defun visit-buffer (owner buffer revision line column)
  (let ((workbench-p (eq owner (wb::picker-workbench))))
    (cond
      ((not (current-buffer-p owner buffer revision)) (stale-live-result))
      (workbench-p
       (setf (ed:buffer-cursor-line buffer) line (ed:buffer-cursor-col buffer) column)
       (wb::show-picked-buffer owner buffer)
       (wb::reveal-cursor (if (eq :notes (wb:workbench-mode owner))
                              (wb::widget owner :note-view) (wb:workbench-code owner))))
      (t
       (let ((app (win:native-window-app owner)))
         (generix.session:reveal-window (generix.tier1:surface-entry-id (win:window-entry owner)))
         (setf (ed:editor-current-buffer app) buffer)
         (ed:editor-jump-to-line app (1+ line))
         (setf (ed:buffer-cursor-col buffer) column (win:native-window-dirty-p owner) t))))))

(defun buffer-result (owner buffer kind i column length)
  (let* ((lines (ed:buffer-lines buffer)) (revision (ed:buffer-revision buffer))
         (path (ed:buffer-pathname buffer)))
    (flet ((context (n)
             (when (< -1 n (length lines))
               (let ((line (aref lines n))) (subseq line 0 (min 300 (length line)))))))
      (make-instance 'p::passage-item
        :kind kind :provider-id :buffers :object (unless (notebook-page buffer) path) :badge "[LIVE]"
        :key (list :buffers buffer i)
        :label (format nil "~A~A  /  line ~D" (ed:buffer-name buffer)
                       (if (or (not path) (ed:buffer-modified-p buffer)) " *" "") (1+ i))
        :detail (excerpt (aref lines i) column length)
        :before (context (1- i)) :after (context (1+ i))
        :current-p (lambda () (current-buffer-p owner buffer revision))
        :whole-fn (lambda () (visit-buffer owner buffer revision 0 0))
        :action-fn (lambda () (visit-buffer owner buffer revision i column))))))

(defun buffer-results (category term shadowed)
  (let ((left +live-characters+) (limit +match-limit+) (items nil))
    (labels ((scan (owner buffer)
               (let* ((page (notebook-page buffer)) (path (ed:buffer-pathname buffer))
                      (kind (case category
                              (:files (and path (not page) :file))
                              (:docs (and page :doc))
                              (otherwise :buf))))
                 (when (and kind (searchable-buffer-p buffer))
                   (when (and path (not (eq category :wins))) (setf (gethash path shadowed) t))
                   (loop for line across (ed:buffer-lines buffer) for i from 0
                         while (and (plusp left) (plusp limit))
                         do (let* ((n (min left (length line)))
                                   (column (p::%search-ci term line (length term) n)))
                              (decf left (1+ n))
                              (when column
                                (push (buffer-result owner buffer kind i column (length term)) items)
                                (decf limit))))))))
      (dolist (buffer (workbench-buffers)) (scan (wb::picker-workbench) buffer))
      (dolist (buffer (editor-buffers)) (scan (editor-window) buffer)))
    (nreverse items)))

;;; A retained SIDE2 entry can outlive a connection. Mark the entries actually
;;; delivered by the current stream without taking ownership of any text.
(defvar *origins* (make-hash-table :test #'eq :weakness :key))
(defvar *chat-revision* 0)

(defun live-client (terminal)
  (let* ((daemon (s2:side2-object-daemon terminal))
         (ep (s2:side2-daemon-endpoint daemon))
         (client (and (s2:side2-daemon-live-p daemon) (typep ep 's2:side2-cl-endpoint)
                      (s2:cl-endpoint-client ep))))
    (when (and client (cl2:client-connected-p client) (eq :v2 (cl2:client-protocol client))
               (s2:side2-terminal-alive-p terminal)
               (eq terminal (s2:side2-find-terminal daemon (s2:side2-object-id terminal))))
      client)))

(defun shell-key (terminal)
  (let* ((client (live-client terminal)) (fleet (and client (cl2:client-fleet client)))
         (session (and fleet (cl2:fleet-find-session fleet (s2:side2-object-id terminal))))
         (agent (and session (s2:side2-terminal-agent terminal))))
    (when (and agent (cl2:session-alive session)
               (plusp (length (s2:side2-agent-harness agent)))
               (equal (cl2:session-harness session) (s2:side2-agent-harness agent))
               (equal (cl2:session-external-id session) (s2:side2-agent-external-session-id agent)))
      (values (list (s2:side2-daemon-id (s2:side2-object-daemon terminal))
                    (cl2:fleet-conn-generation fleet) (cl2:session-boot-id session)
                    (cl2:session-created-at-ms session) (cl2:session-harness session)
                    (cl2:session-external-id session))
              session))))

(defun connected-shells ()
  (loop for daemon in (s2:side2-daemons) when (s2:side2-daemon-live-p daemon)
          append (loop for term in (s2:side2-daemon-terminals daemon)
                       for key = (shell-key term) when key collect (cons term key))))

(defun observe-chat (ep event)
  (let* ((daemon (s2:endpoint-daemon ep))
         (terminal (and daemon (s2:side2-find-terminal daemon (getf event :session-id))))
         (key (and terminal (eq ep (s2:side2-daemon-endpoint daemon)) (shell-key terminal))))
    (when key
      (dolist (entry (getf event :entries))
        (setf (gethash entry *origins*) key))
      (incf *chat-revision*))))

(defun shell-label (terminal)
  (let* ((daemon (s2:side2-object-daemon terminal)) (ep (s2:side2-daemon-endpoint daemon))
         (pane (s2:side2-terminal-pane terminal))
         (tab (and pane (s2:side2-pane-tab pane)))
         (title (cond ((and pane (plusp (length (s2:side2-pane-name pane))))
                       (s2:side2-pane-name pane))
                      ((and tab (plusp (length (s2:side2-tab-title tab))))
                       (s2:side2-tab-title tab)))))
    (format nil "~A~@[  /  ~A~]  /  ~A" (s2:endpoint-name ep) title
            (s2:side2-agent-name (s2:side2-terminal-agent terminal)))))

(defun current-message (shell uid origin)
  ;; Each delivery has a fresh stamp. Even a reset reusing both UID and
  ;; revision cannot turn a retained action into a jump to different text.
  (multiple-value-bind (key session) (shell-key (car shell))
    (when (and (setting-value :atlas-side2-p) (equal key (cdr shell)))
      (let ((entry (gethash uid (cl2:session-transcript-entries session))))
        (and entry (eq origin (gethash entry *origins*)) entry)))))

(defun focus-shell (shell)
  ;; Select the Workbench host only. Other detached viewers keep their place.
  (when (and (setting-value :atlas-side2-p) (equal (cdr shell) (shell-key (car shell))))
    (let* ((win (wb::surface-workbench)) (app (and win (win:native-window-app win))))
      (when app
        (wb:select-mode app :side2)
        (setf (wb::workbench-focused-split app) :primary)
        (let ((control (mc::%workbench-side2-mc app)))
          (when (and control (equal (cdr shell) (shell-key (car shell))))
            (mc::%focus-terminal-in-app control (car shell) :force-pty t)
            control))))))

(defun matching-shells (shell)
  (let* ((terminal (car shell)) (agent (s2:side2-terminal-agent terminal))
         (id (s2:side2-agent-external-session-id agent)))
    (if (zerop (length id)) (values (list shell) t)
        (let ((matches
                (loop for other in (connected-shells)
                      for candidate = (s2:side2-terminal-agent (car other))
                      when (and (equal id (s2:side2-agent-external-session-id candidate))
                                (equal (s2:side2-agent-harness agent)
                                       (s2:side2-agent-harness candidate)))
                        collect other)))
          (values matches (not (= (length matches) 1)))))))

(defun choose-shell (shell uid origin)
  (unless (current-message shell uid origin)
    (return-from choose-shell (stale-live-result)))
  (multiple-value-bind (matches ambiguous) (matching-shells shell)
    (if ambiguous
        (p:open-meta-run-picker "Atlas  /  Choose a connected shell"
          (loop for candidate in matches
                collect (let ((target candidate))
                          (p::make-palette-item
                           :kind :doc :badge "[SIDE2]" :label (shell-label (car target))
                           :detail (format nil "Daemon ~D~A"
                                           (s2:side2-daemon-id (s2:side2-object-daemon (car target)))
                                           (if (eq (car shell) (car target)) "  /  message source" ""))
                           :action-fn (lambda ()
                                        (unless (and (current-message shell uid origin)
                                                     (focus-shell target))
                                          (stale-live-result)))))))
        (unless (focus-shell shell) (stale-live-result)))))

;;; A fresh Workbench host has no geometry until its first layout. Resolve
;;; the card by UID once laid out, never by turn number or matching prose.
(defvar *chat-jump* nil)

(defun show-chat (shell uid origin)
  (let ((control (and (current-message shell uid origin) (focus-shell shell))))
    (if control
        (progn
          (mc:set-side2-terminal-view-mode control :chat)
          (setf *chat-jump*
                (list control shell uid origin
                      (+ (get-internal-real-time) (* 2 internal-time-units-per-second)))))
        (stale-live-result))))

(defun finish-chat-jump ()
  (destructuring-bind (control shell uid origin deadline) *chat-jump*
    (let* ((state (mc::%chat-stream-state control))
           (message (gethash uid (mc::chat-stream-state-messages state)))
           (card (and message (gethash message (mc::chat-stream-state-widgets state))))
           (scroll (mc::widget control :chat-scroll)))
      (cond
        ((or (mc::closed-p control) (not (eq (car shell) (mc::chat-watch-terminal control)))
             (not (current-message shell uid origin)) (> (get-internal-real-time) deadline))
         (setf *chat-jump* nil)
         (stale-live-result))
        ((and card (plusp (generix.ui:ui-h card)) (plusp (generix.ui:ui-h scroll)))
         (setf *chat-jump* nil)
         (generix.ui:ui-scroll-to scroll :y (- (generix.ui:ui-y card)
                                               (generix.ui:ui-y (mc::widget control :chat-messages))))
         (generix.ui:ui-invalidate scroll)
         (generix.ui:ui-invalidate (mc::widget control :chat-minimap)))))))

(defun chat-result (shell entry epoch text start end hit term-length line)
  (let ((uid (cl2:chat-entry-uid entry)) (origin (gethash entry *origins*)))
    (make-instance 'p::passage-item
      :kind :doc :provider-id :side2 :badge "[CHAT]"
      :key (list :side2 (car shell) epoch uid line)
      :label (format nil "~A  /  ~A" (shell-label (car shell)) (cl2:chat-entry-role entry))
      :detail (excerpt (subseq text start end) (- hit start) term-length)
      :before (when (> start 0) (subseq text (max 0 (- start 240)) (1- start)))
      :after (when (< end (length text)) (subseq text (1+ end) (min (length text) (+ end 241))))
      :current-p (lambda () (current-message shell uid origin))
      :action-fn (lambda () (choose-shell shell uid origin))
      :ctrl-action-fn (lambda () (show-chat shell uid origin)))))

(defun chat-results (shells term)
  (let ((left +live-characters+) (limit +match-limit+) (items nil))
    (dolist (shell shells (nreverse items))
      (multiple-value-bind (key session) (shell-key (car shell))
        (when (equal key (cdr shell))
          (loop repeat +chat-tail+ for entry in (nreverse (cl2:session-transcript-list session))
                while (and (plusp left) (plusp limit))
                when (and (equal key (gethash entry *origins*))
                          (member (cl2:chat-entry-role entry) '("user" "assistant") :test #'equal)
                          (member (cl2:chat-entry-kind entry) '("" "text" "message") :test #'equal))
                  do (let* ((text (cl2:chat-entry-text entry)) (size (min left (length text))))
                       (decf left size)
                       (loop for start = 0 then (1+ end) for line from 0
                             while (and (< start size) (plusp limit))
                             for end = (or (position #\Newline text :start start :end size) size)
                             for hit = (search term text :start2 start :end2 end :test #'char-equal)
                             when hit do
                               (push (chat-result shell entry (cl2:session-transcript-epoch session)
                                                  text start end hit (length term) line) items)
                               (decf limit)))))))))

;;; Only retain watches for the duration of a qualifying query. SIDE2
;;; reference-counts subscriptions so a mounted Chat keeps its own watch.
(defstruct live-search app query category buffers shells generation revision)
(defvar *live* nil)

(defstruct stamp buffer revision modified path page)

(defun buffer-stamps ()
  (loop for buffer in (append (workbench-buffers) (editor-buffers))
        collect (make-stamp :buffer buffer :revision (ed:buffer-revision buffer)
                            :modified (ed:buffer-modified-p buffer) :path (ed:buffer-pathname buffer)
                            :page (notebook-page buffer))))

(defun buffers-changed-p (stamps)
  (flet ((changed (buffers)
           (dolist (buffer buffers)
             (let ((stamp (pop stamps)))
               (unless (and stamp (eq buffer (stamp-buffer stamp))
                            (= (ed:buffer-revision buffer) (stamp-revision stamp))
                            (eq (ed:buffer-modified-p buffer) (stamp-modified stamp))
                            (eq (ed:buffer-pathname buffer) (stamp-path stamp))
                            (eq (notebook-page buffer) (stamp-page stamp)))
                 (return t))))))
    (or (changed (workbench-buffers)) (changed (editor-buffers)) stamps)))

(defun reconcile-watches (shells)
  (let ((old (and *live* (live-search-shells *live*))))
    (dolist (shell old)
      (let ((terminal (car shell)))
        (unless (member shell shells :test #'equal)
          ;; Never unsubscribe a new terminal reusing a removed session ID.
          (when (eq terminal (s2:side2-find-terminal (s2:side2-object-daemon terminal)
                                                     (s2:side2-object-id terminal)))
            (s2:side2-transcript-unsubscribe terminal)))))
    (dolist (shell shells)
      (unless (member shell old :test #'equal)
        (s2:side2-transcript-subscribe (car shell) :limit +chat-tail+)))))

(defun stop-live ()
  (when *live* (reconcile-watches nil) (setf *live* nil)))

(defun chats-p (category)
  (and (member category '(:all :docs)) (setting-value :atlas-side2-p)))

(defun live-results (app category term)
  (let* ((buffers (and app (setting-value :atlas-buffers-p)))
         (shells (when (and app (chats-p category)) (connected-shells)))
         (shadowed (when buffers (make-hash-table :test #'equal)))
         (groups (list (when buffers (buffer-results category term shadowed))
                       (when shells (chat-results shells term))
                       (when (and *index* (not (eq category :wins)))
                         (index-items *index* category term shadowed))))
         (items nil))
    (when app
      (reconcile-watches shells)
      (setf *live* (make-live-search :app app :query (p:meta-run-query app) :category category
                                     :buffers (when buffers (buffer-stamps))
                                     :shells shells :generation (s2:side2-model-generation)
                                     :revision *chat-revision*)))
    (loop with left = +match-limit+ while (and (plusp left) (some #'identity groups))
          do (loop for group on groups while (plusp left)
                   when (car group) do (push (pop (car group)) items) (decf left)))
    (nreverse items)))

(defun live-setting-changed (name value)
  (declare (ignore name value))
  (stop-live)
  (update-dialog))

(defun poll-live (session)
  (declare (ignore session))
  (when *chat-jump* (finish-chat-jump))
  (when *live*
    (let* ((app (live-search-app *live*)) (win (p:meta-run-window))
           (category (p:meta-run-category app)))
      (cond
        ((or (not (and win (eq app (win:native-window-app win))))
             (not (eq category (live-search-category *live*)))
             (not (equal (p:meta-run-query app) (live-search-query *live*))))
         (stop-live))
        ((or (and (setting-value :atlas-buffers-p) (buffers-changed-p (live-search-buffers *live*)))
             (and (chats-p category)
                  (or (/= *chat-revision* (live-search-revision *live*))
                      (and (/= (live-search-generation *live*) (s2:side2-model-generation))
                           (progn
                             (setf (live-search-generation *live*) (s2:side2-model-generation))
                             (not (equal (connected-shells) (live-search-shells *live*))))))))
         (update-dialog))))))

(dolist (key '(:atlas-side2-p :atlas-buffers-p))
  (register-setting-observer key 'live-setting-changed))
(s2:side2-register-transcript-stream-listener :atlas 'observe-chat)
(generix.session:register-session-poller :atlas-live 'poll-live)
