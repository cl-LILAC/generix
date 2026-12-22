;;;; In-memory Atlas sources, exercised through real editor views and the
;;;; cl-side2 v2 reducer. No home directory documents or agent sockets.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.atlas-live-tests
  (:use #:cl #:generix.protocol #:generix.session #:generix.windows #:generix.ui
        #:generix.test-helpers)
  (:local-nicknames (#:a #:generix.atlas) (#:p #:generix.palette)
                    (#:pm #:generix.presentation-menu) (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:s2 #:generix.side2) (#:mc #:generix.side2-ui) (#:c #:cl-side2)))
(in-package #:generix.atlas-live-tests)

(defun pump (s &optional (count 5))
  (dotimes (i count) (session-step s :timeout-ms 3)))

(defun press (s key &optional (mods 0))
  (dolist (state '(1 0)) (generix.hal:hal-inject-key (session-backend s) 0 key mods state))
  (pump s))

(defun dialog () (native-window-app (p:meta-run-window)))
(defun results () (p:meta-run-results (dialog)))
(defun selected () (nth (p:meta-run-selected-index (dialog)) (results)))
(defun passages ()
  (remove-if-not (lambda (x) (typep x 'p::passage-item)) (results)))
(defun query (s text)
  (p:meta-run-open-with-prefix text s)
  (pump s)
  (passages))
(defun preview () (ui-find-node (ui-app-root (dialog)) :atlas-preview))

(defun check-buffers (s root)
  (let* ((path (merge-pathnames "ferry.lisp" root))
         (wb (native-window-app (invoke-command 'open-workbench nil)))
         (text (format nil ";; The last boat leaves the island at dusk.~%;; Signal the west pier with the brass bell.~%;; Wait for the lantern before casting off."))
         (first (ed:make-editor-buffer :name "ferry.lisp" :pathname path :text text))
         (other (ed:make-editor-buffer :name "ferry.lisp" :text "Other document")))
    (with-open-file (out path :direction :output :if-exists :supersede) (write-line "obsolete crossing" out))
    (let ((saved (a::collect-sources nil nil (list (namestring root)))))
      (setf a::*index* (a::make-index :corpus saved :postings (a::build-postings (a::corpus-rows saved)))))
    (setf (ed:buffer-modified-p first) t)
    (wb::select-buffer wb first)
    (wb::select-buffer wb other)
    (invoke-command 'wb:toggle-super-workbench :visibility)
    (run-check "Open buffers shadow obsolete saved text even when the live line does not match"
      (not (query s "@obsolete crossing")))
    (run-check "Unsaved text is available in All, Files and Wins, outside the saved corpus"
      (and (query s "brass bell") (query s "@brass bell") (= 1 (length (query s "#brass bell")))
           (eq :buffers (p:palette-item-provider-id (selected)))
           (not (search "brass bell" (a::passage-text (aref (a::corpus-rows (a::index-corpus a::*index*)) 0))))))
    (press s #xffbf)
    (generix.notifications:dismiss-notification :all)
    (pump s)
    (capture-session-png s "build/atlas-live.png")
    (press s #xff0d)
    (run-check "Return restores the same modified buffer, line and column despite identical names"
      (and (eq first (wb:code-buffer (wb:workbench-code wb))) (ed:buffer-modified-p first)
           (= 1 (ed:buffer-cursor-line first)) (= 33 (ed:buffer-cursor-col first))))
    (query s "#brass bell")
    (press s #xffbf)
    (press s #xffc1)
    (run-check "Unsaved buffer actions target the exact live object, without a pin"
      (let ((menu (session-presentation-menu s)))
        (and (eq first (pm:presentation-menu-object menu))
             (not (pm:presentation-menu-item-rect menu :pin)))))
    (capture-session-png s "build/atlas-action-live.png")
    (press s #xff54)
    (press s #xff0d)
    (run-check "View whole document goes to the top of the modified buffer"
      (and (not (p:meta-run-window)) (zerop (ed:buffer-cursor-line first))
           (zerop (ed:buffer-cursor-col first)) (ed:buffer-modified-p first)))
    (query s "#brass bell")
    (let ((old (selected)))
      (press s #xffc1)
      (setf (ed:buffer-cursor-line first) 1 (ed:buffer-cursor-col first) 33)
      (ed:buffer-insert-text first "silver ")
      (pump s)
      (run-check "A live edit dismisses actions for the obsolete revision"
        (not (pm:presentation-menu-open-p (session-presentation-menu s))))
      (run-check "A live edit updates the preview without another keystroke"
        (search "silver brass bell" (p:palette-item-detail (selected))))
      (wb::select-buffer wb other)
      (funcall (p:palette-item-action-fn old))
      (run-check "An obsolete selection cannot reposition a modified buffer"
        (eq other (wb:code-buffer (wb:workbench-code wb)))))
    (setf (wb::documents wb) (remove first (wb::documents wb)))
    (pump s)
    (run-check "Closing a buffer drops its matches" (null (passages)))
    (run-check "The saved file is searchable again" (query s "@obsolete crossing"))
    (press s #xff1b)
    (let* ((win (invoke-command 'open-editor nil))
           (app (native-window-app win))
           (doc (ed:make-editor-buffer :name "*scratch*" :text (format nil "first~%an amber pennant"))))
      (push doc (ed:editor-buffers app))
      (query s "#amber pennant")
      (setf (setting-value :atlas-buffers-p) nil)
      (run-check "The buffers setting revokes live results" (null (passages)))
      (setf (setting-value :atlas-buffers-p) t)
      (press s #xff0d)
      (run-check "A standalone Lisp Editor scratch result lands at the matching character"
        (and (eq doc (ed:editor-current-buffer app))
             (= 1 (ed:buffer-cursor-line doc)) (= 3 (ed:buffer-cursor-col doc))))
      (invoke-command 'close-window (window-entry win))
      (pump s))))

(defun deliver (transport message)
  (c:mock-transport-inject-text transport (c:json-stringify message))
  (s2:side2-poll))

(defun welcome (transport daemon sid id)
  (deliver transport
    (c:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" daemon "epoch" "1"
             "daemon_id" daemon
             "terminals" (vector (c:jhash "session_id" sid "alive" :true "cols" 80 "rows" 24
                                          "harness" "codex" "external_session_id" id "state" "idle"))
             "workspace" (c:jhash
                          "active_space_id" "2"
                          "spaces" (vector (c:jhash "space_id" "2" "name" "Harbor"
                                                    "active_tab_id" "3" "tab_order" #("3")))
                          "tabs" (vector (c:jhash "tab_id" "3" "space_id" "2" "title" "Ferry"
                                                  "shells" (vector (c:jhash "kind" "terminal"
                                                                            "session_id" sid))))))))

(defun message (number role text &optional (rev 1))
  (c:jhash "uid" (format nil "m~D" number) "display_pos" number "rev" rev
           "role" role "text" text "status" "complete"))

(defun publish-entries (tr cursor entries &key reset)
  (deliver tr (c:jhash "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" cursor
                       "data" (c:jhash "session_id" "7" "epoch" "1" "change_cursor" cursor
                                       "reset" (if reset :true :false) "entries" entries))))

(defun control () (mc::%workbench-side2-mc (wb::picker-workbench)))

(defun check-idle (s)
  (generix.notifications:dismiss-notification :all)
  (setf (generix.session::next-widget-poll s) most-positive-fixnum)
  (pump s 15)
  (let ((root (ui-app-root (dialog))) (canvas (native-window-canvas (p:meta-run-window))))
    (dolist (theme (generix.theme:list-themes))
      (dotimes (i 16) (ui-render root canvas theme root))
      (sb-ext:gc :full t)
      (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
      (let ((before (settled-heap-bytes)))
        (dotimes (i 128) (ui-render root canvas theme root))
        (let ((n (- (settled-heap-bytes) before)))
          (run-check (format nil "128 live paints on ~A allocate ~D B" (generix.theme:theme-name theme) n)
            (zerop n))))))
  (sb-ext:gc :full t)
  (dotimes (i 64) (session-step s :timeout-ms 0))
  (let ((before (settled-heap-bytes)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((n (- (settled-heap-bytes) before)))
      (run-check (format nil "4096 idle ticks with live matches allocate ~D B" n) (zerop n)))))

(defun check-chat (s tr ep)
  (welcome tr "710" "7" "ferry-design")
  (let* ((daemon (s2:endpoint-daemon ep)) (terminal (s2:side2-find-terminal daemon 7))
         (text (format nil "The departure board is ready.~%A blue pennant means the tide is rising.~%Ring the bell before departure.")))
    (query s "?blue pennant")
    (run-check "A qualifying query watches the connected agent"
      (eql 1 (gethash 7 (s2::cl-endpoint-transcript-subs ep))))
    (publish-entries tr "20"
      (vector (message 1 "tool" "blue pennant tool output")
              (message 2 "reasoning" "blue pennant private")
              (message 3 "system" "blue pennant metadata")
              (message 4 "user" "How do we signal the tide?")
              (message 5 "assistant" text)
              (message 6 "user" "Where should I hang it?")))
    (pump s)
    (run-check "Only conversational text joins results when new entries arrive"
      (and (= 1 (length (passages))) (eq :side2 (p:palette-item-provider-id (selected)))
           (equal "A blue pennant means the tide is rising." (p:palette-item-detail (selected)))))
    (press s #xffbf)
    (run-check "The expanded preview includes context and an explicit Chat action"
      (and (ui-visible-p (ui-find-node (ui-app-root (dialog)) :atlas-chat))
           (equal "The departure board is ready." (p::passage-before (selected)))))
    (run-check "Rejecting an obsolete buffer does not trigger a disk scan"
      (not (or a::*due* a::*building*)))
    (check-idle s)
    (capture-session-png s "build/atlas-conversation.png")
    (press s #xffc1)
    (let* ((menu (session-presentation-menu s)) (target (pm:presentation-menu-object menu)))
      (run-check "Chat offers shell, Chat and inspection of public metadata only"
        (and (typep target 'a::result-info) (eq :side2 (a::result-info-source target))
             (not (search "blue pennant" (a::result-info-title target)))
             (equal '(:atlas :atlas-open :show-chat nil :inspect :cancel)
                    (map 'list #'pm:presentation-menu-item-id (pm:presentation-menu-items menu))))))
    (press s #xff54)
    (capture-session-png s "build/atlas-action-chat.png")
    (press s #xff1b)
    (press s #xff0d)
    (run-check "Return focuses the verified Workbench SIDE2 shell and releases the Atlas watch"
      (and (eq (wb:workbench-mode (wb::picker-workbench)) :side2) (control)
           (eq :pty (mc::term-view-mode (control)))
           (eq terminal (mc::term-terminal (mc::widget (control) :terminal-view)))
           (not (gethash 7 (s2::cl-endpoint-transcript-subs ep)))))
    (run-check "Files excludes conversations" (not (query s "@blue pennant")))
    (run-check "Search also finds the user side of the conversation"
      (eq :side2 (p:palette-item-provider-id (first (query s "signal the tide")))))
    (query s "?blue pennant")
    (publish-entries tr "21"
      (vector (message 7 "assistant" "Hang it above the ticket window, facing the west pier.")
              (message 8 "user" "Can we add the next departure time?")
              (message 9 "assistant" "Yes. Put the time below the destination and leave room for the tide mark.")
              (message 10 "user" "When is the next crossing?")
              (message 11 "assistant" "The ferry leaves at noon.")))
    (pump s)
    (press s #xff0d #x04)
    (pump s 6)
    (run-check "Ctrl+Return reveals the matching assistant card by UID above the tail"
      (let* ((mc (control)) (state (mc::%chat-stream-state mc))
             (item (gethash "m5" (mc::chat-stream-state-messages state)))
             (card (gethash item (mc::chat-stream-state-widgets state)))
             (scroll (mc::widget mc :chat-scroll)))
        (and (eq :chat (mc::term-view-mode mc)) (eq terminal (mc::chat-watch-terminal mc))
             (null a::*chat-jump*) card (plusp (ui-h card))
             (<= (ui-y scroll) (ui-y card) (+ (ui-y scroll) 16)))))
    (capture-session-png s "build/atlas-in-chat.png")
    (query s "?blue pennant")
    (press s #xffc1)
    (press s #xff0d #x04)
    (pump s 6)
    (run-check "Ctrl+Return in compact actions invokes Show in Chat"
      (and (not (p:meta-run-window)) (eq :chat (mc::term-view-mode (control)))
           (eq terminal (mc::chat-watch-terminal (control))) (not a::*chat-jump*)))
    (query s "?blue pennant")
    (press s #xffc1)
    (press s #xff57)
    (press s #xff52)
    (press s #xff0d)
    (run-check "Inspect result presents the message location without retaining its text"
      (let ((info (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))))
        (and (typep info 'a::result-info) (equal "Line 2 in the message" (a::result-info-location info))
             (not (search "blue pennant" (prin1-to-string info))))))
    (query s "?blue pennant")
    (press s #xff1b)
    (run-check "Dismissing search retains Chat's independent subscription"
      (eql 1 (gethash 7 (s2::cl-endpoint-transcript-subs ep))))
    (let* ((other (c:make-mock-transport :auto-open-p t))
           (ep2 (s2:side2-connect :transport other :name "North pier")))
      (unwind-protect
           (progn
             (welcome other "711" "7" "ferry-design")
             (query s "?blue pennant")
             (press s #xff0d)
             (run-check "Two shells claiming one agent require an explicit choice"
               (and (eq :picker (p:meta-run-category (dialog))) (= 2 (length (results)))
                    (eq :chat (mc::term-view-mode (control)))))
             (capture-session-png s "build/atlas-shell-choice.png")
             (p::edit-query (dialog) "North pier")
             (press s #xff0d)
             (run-check "The chosen shell can share a session number with the source"
               (eq (s2:side2-find-terminal (s2:endpoint-daemon ep2) 7)
                   (mc::term-terminal (mc::widget (control) :terminal-view)))))
        (s2:side2-disconnect ep2)))
    (query s "?blue pennant")
    (let ((old (selected)))
      (publish-entries tr "22" (vector (message 5 "assistant" "A green pennant replaces it." 2)))
      (pump s)
      (run-check "A revised message replaces the original passage" (null (passages)))
      (funcall (p::palette-item-ctrl-action-fn old))
      (run-check "A stale Chat action cannot jump to a replacement message" (not a::*chat-jump*)))
    (query s "?green pennant")
    (let ((old (selected)))
      (publish-entries tr "23" (vector (message 5 "assistant" "Raise the green pennant." 2)) :reset t)
      (pump s)
      (funcall (p::palette-item-ctrl-action-fn old))
      (run-check "A transcript reset cannot redirect a stale UID and revision"
        (and (not a::*chat-jump*) (equal "Raise the green pennant." (p:palette-item-detail (selected))))))
    (setf (setting-value :atlas-side2-p) nil)
    (run-check "Disabling SIDE2 clears matches and releases the subscription"
      (and (null (passages)) (not (gethash 7 (s2::cl-endpoint-transcript-subs ep)))))
    (setf (setting-value :atlas-side2-p) t)
    (press s #xffbf)
    (let ((old (selected)))
      (press s #xff1b)
      (run-check "Collapsing the preview drops its message widgets"
        (null (ui-children (preview))))
      (press s #xffbf)
      (press s #xffc1)
      (run-check "The current conversation has an open menu"
        (pm:presentation-menu-open-p (session-presentation-menu s)))
      (s2:side2-disconnect ep)
      (pump s)
      (run-check "Disconnect releases the menu and its closures"
        (let ((menu (session-presentation-menu s)))
          (and (null (pm:presentation-menu-object menu)) (zerop (length (pm:presentation-menu-items menu))))))
      (run-check "Disconnect clears matches, preview action and watched shells"
        (and old (null (passages)) (not (ui-visible-p (ui-find-node (ui-app-root (dialog)) :atlas-chat)))
             (null (a::live-search-shells a::*live*))))
      (funcall (p::palette-item-ctrl-action-fn old))
      (run-check "A disconnected result cannot reactivate Chat" (not a::*chat-jump*)))))

(defun check-unverified (s)
  (let* ((tr (c:make-mock-transport :auto-open-p t))
         (ep (s2:side2-connect :transport tr :name "West dock")))
    (welcome tr "712" "7" "")
    (publish-entries tr "1" (vector (message 1 "user" "Check the mooring line.")))
    (query s "?mooring line")
    (press s #xff0d)
    (run-check "A shell without an external conversation ID needs explicit confirmation"
      (and (eq :picker (p:meta-run-category (dialog))) (= 1 (length (results)))))
    (let ((action (p:palette-item-action-fn (selected))))
      (press s #xff1b)
      (query s "?mooring line")
      (c:mock-transport-inject-close tr)
      (s2:side2-poll)
      (pump s)
      (run-check "Transport loss removes passages before a reconnect"
        (and (not (eq :connected (s2:endpoint-state ep))) (null (passages))))
      ;; Mission Control can select the only remaining shell by itself.
      ;; Start from Editor so we observe whether the action switches modes.
      (wb:select-mode (wb::picker-workbench) :code)
      (funcall action)
      (run-check "The disconnected shell choice is no longer actionable"
        (eq :code (wb:workbench-mode (wb::picker-workbench)))))))

(with-checks ("Atlas live search")
  (with-temp-dir (root "atlas-live-" :in "/tmp/")
    (let* ((mc:*side2-auto-connect* nil)
           (wb:*workbench-state-path* (merge-pathnames "workbench.sexp" root))
           (generix.settings:*auto-save-config-p* nil)
           (a::*refresh-at* most-positive-fixnum)
           (s (make-workspace-session :headless-p t :nested-p nil :width 1160 :height 740
                                      :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect
           (progn
             (check-buffers s root)
             (let* ((tr (c:make-mock-transport :auto-open-p t))
                    (ep (s2:side2-connect :transport tr :name "Harbor")))
               (check-chat s tr ep))
             (check-unverified s))
        (s2:side2-disconnect-all)
        (destroy-desktop-session s)))))
