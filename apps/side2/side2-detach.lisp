;;;; Scoped Detached Side2 Mission Control Views (Host, Space, Tab, Agent)
;;;;
;;;; Supports arbitrary multi-window detached Side2 views alongside the primary
;;;; standalone window and embedded Super-Workbench :SIDE2 mode, with:
;;;; - Scoped tree-rows & detail filtering (:host, :space, :tab, :agent)
;;;; - Host sidebar-only mode with agent-click routing back to Workbench/primary
;;;; - Focus-wins PTY resize coordination (0 B steady-state idle check)
;;;; - Graceful disconnect/deletion banners and cached descriptive window titles

(in-package #:generix.side2-ui)

;;; ---------------------------------------------------------------------------
;;; Detach Scope Descriptor & Matching
;;; ---------------------------------------------------------------------------

(defun make-side2-detach-scope (&key kind endpoint-name daemon-id space-id tab-id terminal-id label)
  "Construct a detached Side2 scope plist for KIND (:HOST, :SPACE, :TAB, or :AGENT).
Carries stable numeric IDs plus ENDPOINT-NAME and fallback LABEL so disconnected
or removed targets degrade cleanly into a status banner."
  (check-type kind (member :host :space :tab :agent))
  (list :kind kind
        :endpoint-name endpoint-name
        :daemon-id daemon-id
        :space-id space-id
        :tab-id tab-id
        :terminal-id terminal-id
        :label label))

(defun side2-detach-scope (target)
  "Return the detach scope plist of TARGET (a MISSION-CONTROL-APP or embedded view), or NIL for full views."
  (let ((app (%resolve-mc-app target)))
    (and app (detach-scope app))))

(defun %scope-host-equal-p (a b)
  (let ((ea (getf a :endpoint-name))
        (eb (getf b :endpoint-name))
        (da (getf a :daemon-id))
        (db (getf b :daemon-id)))
    (cond
      ((and (stringp ea) (stringp eb) (plusp (length ea)) (plusp (length eb)))
       (string= ea eb))
      ((and (integerp da) (integerp db))
       (= da db))
      (t (and (equal ea eb) (eql da db))))))

(defun side2-detach-scope-equal-p (a b)
  "True when two detach scope plists A and B identify the same host/space/tab/agent."
  (and (listp a) (listp b)
       (getf a :kind)
       (eq (getf a :kind) (getf b :kind))
       (%scope-host-equal-p a b)
       (case (getf a :kind)
         (:host t)
         (:space (eql (getf a :space-id) (getf b :space-id)))
         (:tab (eql (getf a :tab-id) (getf b :tab-id)))
         (:agent (eql (getf a :terminal-id) (getf b :terminal-id)))
         (otherwise nil))))

(defun %endpoint-name-for-daemon (daemon &optional endpoint)
  (let ((ep (or endpoint (and daemon (side2-daemon-endpoint daemon)))))
    (when ep (endpoint-name ep))))

(defun build-host-detach-scope (target)
  "Build a :HOST detach scope plist from TARGET (endpoint, daemon, or side2-object)."
  (let* ((ep (typecase target
               (side2-endpoint target)
               (side2-daemon (side2-daemon-endpoint target))
               (side2-object (let ((d (side2-object-daemon target)))
                               (and d (side2-daemon-endpoint d))))
               (t nil)))
         (daemon (typecase target
                   (side2-daemon target)
                   (side2-endpoint (endpoint-daemon target))
                   (side2-object (side2-object-daemon target))
                   (t nil))))
    (when (or ep daemon)
      (make-side2-detach-scope
       :kind :host
       :endpoint-name (%endpoint-name-for-daemon daemon ep)
       :daemon-id (and daemon (side2-daemon-id daemon))
       :label (or (and ep (endpoint-label ep))
                  (and ep (endpoint-name ep))
                  (and daemon (format nil "daemon-~D" (side2-daemon-id daemon)))
                  "host")))))

(defun build-space-detach-scope (space)
  "Build a :SPACE detach scope plist from a live SIDE2-SPACE."
  (when (typep space 'side2-space)
    (let* ((daemon (side2-object-daemon space))
           (ep (and daemon (side2-daemon-endpoint daemon))))
      (make-side2-detach-scope
       :kind :space
       :endpoint-name (%endpoint-name-for-daemon daemon ep)
       :daemon-id (and daemon (side2-daemon-id daemon))
       :space-id (side2-object-id space)
       :label (side2-space-name space)))))

(defun build-tab-detach-scope (tab)
  "Build a :TAB detach scope plist from a live SIDE2-TAB."
  (when (typep tab 'side2-tab)
    (let* ((daemon (side2-object-daemon tab))
           (ep (and daemon (side2-daemon-endpoint daemon)))
           (space (side2-tab-space tab)))
      (make-side2-detach-scope
       :kind :tab
       :endpoint-name (%endpoint-name-for-daemon daemon ep)
       :daemon-id (and daemon (side2-daemon-id daemon))
       :space-id (and space (side2-object-id space))
       :tab-id (side2-object-id tab)
       :label (side2-tab-title tab)))))

(defun build-agent-detach-scope (terminal)
  "Build an :AGENT detach scope plist from a live SIDE2-TERMINAL (or agent/pane)."
  (let ((term (typecase terminal
                (side2-terminal terminal)
                (side2-agent (side2-agent-terminal terminal))
                (side2-pane (side2-pane-terminal terminal))
                (t nil))))
    (when term
      (let* ((daemon (side2-object-daemon term))
             (ep (and daemon (side2-daemon-endpoint daemon)))
             (pane (side2-terminal-pane term))
             (tab (and pane (side2-pane-tab pane)))
             (space (and tab (side2-tab-space tab))))
        (make-side2-detach-scope
         :kind :agent
         :endpoint-name (%endpoint-name-for-daemon daemon ep)
         :daemon-id (and daemon (side2-daemon-id daemon))
         :space-id (and space (side2-object-id space))
         :tab-id (and tab (side2-object-id tab))
         :terminal-id (side2-object-id term)
         :label (terminal-name term))))))

;;; ---------------------------------------------------------------------------
;;; Live Scope Resolution & Graceful Disconnection/Removal Detection
;;; ---------------------------------------------------------------------------

(defun %find-scope-endpoint (scope)
  "Locate the matching SIDE2-ENDPOINT in KNOWN-HOSTS for SCOPE."
  (let ((ep-name (getf scope :endpoint-name))
        (did (getf scope :daemon-id))
        (hosts (known-hosts)))
    (or (when (integerp did)
          (find-if (lambda (ep)
                     (let ((d (endpoint-daemon ep)))
                       (and d (eql did (side2-daemon-id d)))))
                   hosts))
        (when (and (stringp ep-name) (plusp (length ep-name)))
          (find ep-name hosts :key #'endpoint-name :test #'string=)))))

(defun resolve-detach-scope (scope)
  "Resolve detach SCOPE against the live Side2 model.
Returns (VALUES STATUS ENDPOINT DAEMON SPACE TAB TERMINAL AGENT), where STATUS is
:OK, :HOST-DISCONNECTED, :HOST-MISSING, :SPACE-MISSING, :TAB-MISSING, or :AGENT-MISSING."
  (unless (and (listp scope) (getf scope :kind))
    (return-from resolve-detach-scope (values nil nil nil nil nil nil nil)))
  (let* ((kind (getf scope :kind))
         (ep (%find-scope-endpoint scope))
         (daemon (and ep (endpoint-daemon ep)))
         (live-p (and daemon (side2-daemon-live-p daemon))))
    (cond
      ((null ep)
       (values :host-missing nil nil nil nil nil nil))
      ((not live-p)
       (values :host-disconnected ep daemon nil nil nil nil))
      (t
       (case kind
         (:host
          (values :ok ep daemon nil nil nil nil))
         (:space
          (let ((sp (side2-find-space daemon (getf scope :space-id))))
            (if sp
                (values :ok ep daemon sp nil nil nil)
                (values :space-missing ep daemon nil nil nil nil))))
         (:tab
          (let* ((tab (side2-find-tab daemon (getf scope :tab-id)))
                 (sp (or (and tab (side2-tab-space tab))
                         (and (getf scope :space-id)
                              (side2-find-space daemon (getf scope :space-id))))))
            (if tab
                (values :ok ep daemon sp tab nil nil)
                (values :tab-missing ep daemon sp nil nil nil))))
         (:agent
          (let* ((term (side2-find-terminal daemon (getf scope :terminal-id)))
                 (agent (and term (side2-terminal-agent term)))
                 (pane (and term (side2-terminal-pane term)))
                 (tab (or (and pane (side2-pane-tab pane))
                          (and (getf scope :tab-id) (side2-find-tab daemon (getf scope :tab-id)))))
                 (sp (or (and tab (side2-tab-space tab))
                         (and (getf scope :space-id) (side2-find-space daemon (getf scope :space-id))))))
            (if term
                (values :ok ep daemon sp tab term agent)
                (values :agent-missing ep daemon sp tab nil nil))))
         (otherwise
          (values :host-missing ep daemon nil nil nil nil)))))))

;;; ---------------------------------------------------------------------------
;;; Scoped Tree Rows, Terminals & Detail Scope Filtering
;;; ---------------------------------------------------------------------------

(defun %build-tab-tree-row (tab compact-p)
  (list* tab
         (%question-label
          tab (display-text
               (format nil "~A~:[~;  [pinned]~]"
                       (side2-tab-title tab) (side2-tab-pinned-p tab))
               48))
         (layout-rows tab compact-p)))

(defun %build-space-tree-row (daemon space compact-p)
  (list* space
         (%question-label
          space
          (display-text
           (format nil (if compact-p "~A~:[~;  ★~]" "~A~:[~;  (active)~]")
                   (side2-space-name space)
                   (and daemon (= (side2-object-id space)
                                  (side2-daemon-active-space-id daemon))))
           48))
         (loop for tab in (side2-space-tabs space)
               collect (%build-tab-tree-row tab compact-p))))

(defun %build-endpoint-tree-row (endpoint compact-p)
  (let* ((daemon (endpoint-daemon endpoint))
         (text (if compact-p
                   (multiple-value-bind (word _led) (host-state endpoint)
                     (declare (ignore _led))
                     (display-text (format nil "~A  ~A" (endpoint-label endpoint) word) 48))
                   (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 60))))
    (if daemon
        (list* daemon (%question-label daemon text)
               (loop for space in (side2-daemon-spaces daemon)
                     collect (%build-space-tree-row daemon space compact-p)))
        (list endpoint text))))

(defun scoped-tree-rows (scope &optional compact-p)
  "Build left navigation tree rows strictly filtered to detach SCOPE (:HOST, :SPACE, :TAB, or :AGENT)."
  (multiple-value-bind (status ep daemon space tab term agent)
      (resolve-detach-scope scope)
    (declare (ignore agent))
    (case (getf scope :kind)
      (:host
       (cond
         ((and (eq status :ok) ep)
          (list (%build-endpoint-tree-row ep compact-p)))
         (ep
          (list (%build-endpoint-tree-row ep compact-p)))
         (t nil)))
      (:space
       (when (and (eq status :ok) space)
         (list (%build-space-tree-row daemon space compact-p))))
      (:tab
       (when (and (eq status :ok) tab)
         (list (%build-tab-tree-row tab compact-p))))
      (:agent
       (when (and (eq status :ok) term)
         (let ((pane (side2-terminal-pane term)))
           (if pane
               (list (list pane (%question-label
                                 pane
                                 (if compact-p
                                     (display-text (%compact-pane-label pane) 42)
                                     (%pane-display-label pane)))))
               (list (list term (display-text (terminal-name term) 42)))))))
      (otherwise nil))))

(defun scoped-terminals (scope)
  "Return the list of live SIDE2-TERMINALs belonging strictly to detach SCOPE."
  (multiple-value-bind (status ep daemon space tab term agent)
      (resolve-detach-scope scope)
    (declare (ignore ep agent))
    (when (eq status :ok)
      (case (getf scope :kind)
        (:host (and daemon (copy-list (side2-daemon-terminals daemon))))
        (:space (and space (space-terminals space)))
        (:tab (and tab (tab-terminals tab)))
        (:agent (and term (list term)))
        (otherwise nil)))))

(defun detach-effective-scope (app)
  "Resolve the detail-view scope object enforced by APP's DETACH-SCOPE, or NIL if not detached.
When the user narrows SCOPE-TARGET inside a detached :HOST or :SPACE view, honors that
narrower child target if it remains inside the detached scope."
  (let ((dscope (detach-scope app)))
    (when dscope
      (multiple-value-bind (status ep daemon space tab term agent)
          (resolve-detach-scope dscope)
        (declare (ignore ep agent))
        (let ((base (when (eq status :ok)
                      (case (getf dscope :kind)
                        (:host daemon)
                        (:space space)
                        (:tab tab)
                        (:agent term)))))
          (if (null base)
              :detach-unavailable
              (let ((sub (scope-target app)))
                (if (and sub
                         (not (eq sub base))
                         (case (getf dscope :kind)
                           (:host (and (typep sub 'side2-object)
                                       (eq daemon (side2-object-daemon sub))))
                           (:space (and (typep sub 'side2-tab)
                                        (eq space (side2-tab-space sub))))
                           (otherwise nil)))
                    sub
                    base))))))))

;;; ---------------------------------------------------------------------------
;;; Descriptive Window Titles & Context Breadcrumbs (Cached for 0 B Idle)
;;; ---------------------------------------------------------------------------

(defun %detach-host-name (scope ep)
  (or (and ep (endpoint-name ep))
      (getf scope :endpoint-name)
      (getf scope :label)
      "host"))

(defun compute-detach-window-title (scope)
  "Compute a descriptive native window title for detach SCOPE:
\"Side2 · <host>\", \"Side2 · <space>\", \"Side2 · <tab>\", or \"Side2 · <agent>\"."
  (if (null scope)
      "Side2 Mission Control"
      (multiple-value-bind (status ep daemon space tab term agent)
          (resolve-detach-scope scope)
        (declare (ignore daemon))
        (let ((name
                (case (getf scope :kind)
                  (:host (or (and ep (endpoint-name ep))
                             (getf scope :endpoint-name)
                             (getf scope :label)
                             "host"))
                  (:space (or (and (eq status :ok) space (side2-space-name space))
                              (getf scope :label)
                              "space"))
                  (:tab (or (and (eq status :ok) tab (side2-tab-title tab))
                            (getf scope :label)
                            "tab"))
                  (:agent (or (and (eq status :ok) term (terminal-name term))
                              (and (eq status :ok) agent (side2-agent-name agent))
                              (getf scope :label)
                              "agent"))
                  (otherwise (or (getf scope :label) "Side2")))))
          (format nil "Side2 · ~A" (display-text name 36))))))

(defun compute-detach-header-text (scope)
  "Compute the compact header breadcrumb text for a detached window."
  (multiple-value-bind (status ep daemon space tab term agent)
      (resolve-detach-scope scope)
    (declare (ignore daemon))
    (let ((host (%detach-host-name scope ep)))
      (case (getf scope :kind)
        (:host
         (let ((state-str (cond
                            ((and ep (eq status :ok))
                             (multiple-value-bind (word _led) (host-state ep)
                               (declare (ignore _led))
                               word))
                            ((eq status :host-disconnected) "disconnected")
                            (t "offline"))))
           (format nil "HOST: ~A | ~A" (display-text host 24) state-str)))
        (:space
         (let ((sp-name (or (and space (side2-space-name space)) (getf scope :label) "space")))
           (format nil "SPACE: ~A / ~A" (display-text host 18) (display-text sp-name 24))))
        (:tab
         (let ((sp-name (and space (side2-space-name space)))
               (tb-name (or (and tab (side2-tab-title tab)) (getf scope :label) "tab")))
           (if sp-name
               (format nil "TAB: ~A / ~A / ~A"
                       (display-text host 14) (display-text sp-name 16) (display-text tb-name 20))
               (format nil "TAB: ~A / ~A" (display-text host 16) (display-text tb-name 24)))))
        (:agent
         (let ((sp-name (or (and space (side2-space-name space)) "-"))
               (tb-name (or (and tab (side2-tab-title tab)) "-"))
               (ag-name (or (and term (terminal-name term))
                            (and agent (side2-agent-name agent))
                            (getf scope :label)
                            "agent")))
           (format nil "~A / ~A / ~A | ~A"
                   (display-text host 14) (display-text sp-name 14)
                   (display-text tb-name 14) (display-text ag-name 22))))
        (otherwise "Side2")))))

(defun compute-detach-banner-text (scope)
  "Return (VALUES BANNER-TEXT RECONNECT-ENDPOINT) when SCOPE is disconnected/missing, or (VALUES NIL NIL) when live."
  (multiple-value-bind (status ep daemon space tab term agent)
      (resolve-detach-scope scope)
    (declare (ignore daemon space tab term agent))
    (let ((host (%detach-host-name scope ep))
          (lbl (or (getf scope :label) "target")))
      (case status
        (:ok (values nil nil))
        (:host-disconnected
         (values (format nil "Host ~A disconnected -- waiting for reconnect..."
                         (display-text host 28))
                 ep))
        (:host-missing
         (values (format nil "Host ~A is no longer configured." (display-text host 28))
                 nil))
        (:space-missing
         (values (format nil "Space ~A was closed or removed on ~A."
                         (display-text lbl 24) (display-text host 20))
                 nil))
        (:tab-missing
         (values (format nil "Tab ~A was closed or removed on ~A."
                         (display-text lbl 24) (display-text host 20))
                 nil))
        (:agent-missing
         (values (format nil "Agent ~A exited or was removed on ~A."
                         (display-text lbl 24) (display-text host 20))
                 nil))
        (otherwise (values nil nil))))))

(defmethod app-title ((app mission-control-app))
  (let ((scope (detach-scope app)))
    (if scope
        (or (cached-window-title app)
            (setf (cached-window-title app) (compute-detach-window-title scope)))
        (call-next-method))))

(defun sync-detached-window-title (app)
  "Update APP's cached title and owning native surface title only when the text actually changes."
  (let ((scope (detach-scope app)))
    (when scope
      (let ((new-title (compute-detach-window-title scope)))
        (unless (equal new-title (cached-window-title app))
          (setf (cached-window-title app) new-title)
          (let ((win (detached-window app)))
            (when (and win (native-window-live-p win))
              (let ((entry (window-entry win)))
                (when (and entry (not (equal new-title (generix.tier1:surface-entry-title entry))))
                  (setf (generix.tier1:surface-entry-title entry) new-title
                        (native-window-dirty-p win) t))))))))))

;;; ---------------------------------------------------------------------------
;;; Sidebar-Only Mode & Agent-Click Routing
;;; ---------------------------------------------------------------------------

(defun side2-sidebar-only-p (target)
  "True when TARGET is currently in narrow agent sidebar-only mode."
  (let ((app (%resolve-mc-app target)))
    (and app (not (null (sidebar-only-p app))))))

(defun set-side2-sidebar-only (target on)
  "Toggle narrow agent sidebar-only mode on TARGET (primarily :HOST detached windows).
When ON, hides the terminal/right pane and releases terminal/buffer watchers; when NIL,
restores the full split view."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((flag (not (null on))))
        (unless (eq flag (and (sidebar-only-p app) t))
          (setf (sidebar-only-p app) flag)
          (when flag
            ;; Release terminal/buffer readers cleanly while right pane is hidden.
            (let ((node (widget app :terminal-view)))
              (when (and node (term-terminal node) (eq (term-terminal node) (term-claim app)))
                (release-terminal-claim app)))
            (release-observed-terminal app)
            (chat-stop-watch app)
            (dolist (buffer (shiftf (watched-buffers app) nil))
              (release-reader buffer *buffer-readers* #'side2-unwatch-buffer)))
          (apply-chrome-visibility app)
          (refresh app))
        flag))))

(defun %active-detached-side2-app ()
  "Return the currently focused detached MISSION-CONTROL-APP, or the first live :HOST detached app."
  (let ((session (and (boundp 'generix.session:*active-session*)
                      (symbol-value 'generix.session:*active-session*))))
    (when (and session (fboundp 'generix.session:session-side2-detached-windows))
      (let ((dwins (ignore-errors (funcall 'generix.session:session-side2-detached-windows session))))
        (or (dolist (win dwins)
              (when (and win (native-window-live-p win))
                (let ((app (native-window-app win)))
                  (when (and (typep app 'mission-control-app) (%app-window-focused-p app))
                    (return app)))))
            (dolist (win dwins)
              (when (and win (native-window-live-p win))
                (let ((app (native-window-app win)))
                  (when (and (typep app 'mission-control-app)
                             (eq :host (getf (detach-scope app) :kind)))
                    (return app))))))))))

(define-command side2-toggle-sidebar-only ((target presentation-object)) ()
  "Toggle narrow sidebar-only mode on a detached Side2 host window (or TARGET app)."
  (let ((app (or (%resolve-mc-app target) (%active-detached-side2-app))))
    (when app
      (set-side2-sidebar-only app (not (sidebar-only-p app))))))

(defun %select-object-in-mc-app (target-app object &key terminal)
  "Select OBJECT / TERMINAL in TARGET-APP and switch it to Terminal/Chat view."
  (when (and target-app (not (closed-p target-app)))
    (let ((term (or terminal
                    (typecase object
                      (side2-terminal object)
                      (side2-agent (side2-agent-terminal object))
                      (side2-pane (side2-pane-terminal object))
                      (side2-unread-entry (unread-entry-terminal object))
                      (t nil)))))
      (when (typep object '(or side2-space side2-tab side2-pane side2-daemon side2-endpoint))
        (setf (layout-target target-app) object))
      (when term
        (setf (term-choice target-app) term)
        (let ((tabs (widget target-app :tabs))
              (want-view (if (eq (term-view-mode target-app) :chat) :chat :terminal)))
          (setf (active-view target-app) want-view)
          (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
            (setf (ui-selected-index tabs) *terminal-tab*
                  (last-tab target-app) *terminal-tab*))))
      (refresh target-app)
      (when (terminal-shown-p target-app)
        (if (eq (term-view-mode target-app) :chat)
            (focus-chat-input target-app)
            (focus-terminal target-app)))
      target-app)))

(defun %find-workbench-side2-app (&optional session)
  "Find the live Workbench window and its embedded Side2 MISSION-CONTROL-APP, if Workbench is open.
Returns (VALUES WB-WIN WB-APP MC-APP)."
  (let* ((sess (or session
                   (and (boundp 'generix.session:*active-session*)
                        (symbol-value 'generix.session:*active-session*))))
         (wb-win (and sess (fboundp 'generix.session:session-workbench-win)
                      (ignore-errors (funcall 'generix.session:session-workbench-win sess)))))
    (when (and wb-win (native-window-live-p wb-win))
      (let* ((wb-app (native-window-app wb-win))
             (root (and wb-app (ui-app-root wb-app)))
             (host (and root (ui-find-node root :side2-workbench-host)))
             (view (and host (fboundp 'side2-host-view) (funcall 'side2-host-view host)))
             (mc (and view (embedded-control view))))
        (values wb-win wb-app mc)))))

(defun %route-selection-to-main-view (source-app object &key terminal (fallback-inline-p t))
  "Route selection of OBJECT/TERMINAL to:
1) Live Super-Workbench :SIDE2 mode (revealing it),
2) Live primary standalone Side2 window (SESSION-SIDE2-WIN), or
3) Expanding SOURCE-APP inline (when FALLBACK-INLINE-P is true).
Returns :WORKBENCH, :STANDALONE, :INLINE, or NIL."
  (let ((session (and (boundp 'generix.session:*active-session*)
                      (symbol-value 'generix.session:*active-session*))))
    ;; 1. Live Workbench :side2
    (multiple-value-bind (wb-win wb-app mc-app) (%find-workbench-side2-app session)
      (when (and wb-win wb-app)
        (when (fboundp 'generix.workbench:select-mode)
          (ignore-errors (funcall 'generix.workbench:select-mode wb-app :side2)))
        (let* ((root (ui-app-root wb-app))
               (host (and root (ui-find-node root :side2-workbench-host))))
          (when (and host (fboundp '%ensure-side2-host-mounted))
            (funcall '%ensure-side2-host-mounted host))
          (let ((view (and host (fboundp 'side2-host-view) (funcall 'side2-host-view host))))
            (when view (setf mc-app (embedded-control view)))))
        (when mc-app
          (%select-object-in-mc-app mc-app object :terminal terminal)
          (when (fboundp 'generix.session:reveal-window)
            (ignore-errors (funcall 'generix.session:reveal-window wb-win)))
          (return-from %route-selection-to-main-view :workbench))))
    ;; 2. Live primary standalone Side2 window
    (let* ((s2-win (and session (fboundp 'generix.session:session-side2-win)
                        (ignore-errors (funcall 'generix.session:session-side2-win session))))
           (s2-app (and s2-win (native-window-live-p s2-win) (native-window-app s2-win))))
      (when (and (typep s2-app 'mission-control-app) (not (eq s2-app source-app)))
        (%select-object-in-mc-app s2-app object :terminal terminal)
        (when (fboundp 'generix.session:reveal-window)
          (ignore-errors (funcall 'generix.session:reveal-window s2-win)))
        (return-from %route-selection-to-main-view :standalone)))
    ;; 3. Inline fallback
    (when (and fallback-inline-p source-app)
      (when (sidebar-only-p source-app)
        (set-side2-sidebar-only source-app nil))
      (%select-object-in-mc-app source-app object :terminal terminal)
      (return-from %route-selection-to-main-view :inline))
    nil))

(defun handle-sidebar-only-tree-pick (app object)
  "Handle clicking a tree row while APP is in SIDEBAR-ONLY-P mode.
Clicking an agent/pane/terminal routes it to Workbench :side2 (or primary standalone
Side2, or expands inline if neither is open). Returns the route keyword or NIL."
  (when (sidebar-only-p app)
    (let ((term (typecase object
                  (side2-terminal object)
                  (side2-agent (side2-agent-terminal object))
                  (side2-pane (side2-pane-terminal object))
                  (side2-unread-entry (unread-entry-terminal object))
                  (t nil))))
      (when term
        (setf (layout-target app) object)
        (%route-selection-to-main-view app object :terminal term :fallback-inline-p t)))))

(defun detach-back-to-workbench (app)
  "Focus APP's scoped host/space/tab/agent back inside Super-Workbench :SIDE2 (or primary Side2)."
  (let* ((scope (detach-scope app))
         (tv (widget app :terminal-view))
         (cur-term (or (and tv (term-terminal tv)) (term-choice app))))
    (multiple-value-bind (status ep daemon space tab term agent)
        (if scope (resolve-detach-scope scope) (values nil nil nil nil nil nil nil))
      (declare (ignore status ep agent))
      (let ((target-obj (or term tab space daemon))
            (target-term (or term cur-term)))
        (or (%route-selection-to-main-view app target-obj :terminal target-term :fallback-inline-p nil)
            ;; Neither Workbench nor primary standalone Side2 was open: open Workbench :side2!
            (progn
              (when (find-command 'open-workbench)
                (ignore-errors (invoke-command 'open-workbench nil)))
              (%route-selection-to-main-view app target-obj :terminal target-term :fallback-inline-p nil))
            (progn
              (ignore-errors (invoke-command 'open-side2-mission-control nil))
              (%route-selection-to-main-view app target-obj :terminal target-term :fallback-inline-p nil)))))))

;;; ---------------------------------------------------------------------------
;;; Focus-Wins PTY Resize Coordination (0 B Steady-State Idle Check)
;;; ---------------------------------------------------------------------------

(defun %entry-focused-p (eng entry)
  "True when ENTRY is the currently focused surface on ENG, using raw u64 comparison (0 B GC)."
  (declare (type generix.tier1:tier1-engine eng)
           (type generix.tier1:surface-entry entry)
           (optimize (speed 3) (safety 1)))
  (= (generix.tier1:surface-entry-id entry)
     (generix.tier1:engine-focused-surface-id eng)))

(defun %resolve-owner-window-once (app session)
  "Find the NATIVE-LISP-WINDOW hosting APP (standalone, detached, or Workbench-embedded) and cache it."
  (when session
    (let ((found
            (or (let ((dw (detached-window app)))
                  (and dw (native-window-live-p dw) dw))
                (let ((sw (and (fboundp 'generix.session:session-side2-win)
                               (ignore-errors (funcall 'generix.session:session-side2-win session)))))
                  (and sw (native-window-live-p sw) (eq app (native-window-app sw)) sw))
                (when (fboundp 'generix.session:session-side2-detached-windows)
                  (dolist (dw (ignore-errors (funcall 'generix.session:session-side2-detached-windows session)))
                    (when (and dw (native-window-live-p dw) (eq app (native-window-app dw)))
                      (return dw))))
                (let* ((body (widget app :body))
                       (root (or (and body (ui-root-of body)) (ui-app-root app))))
                  (when root
                    (let ((wb (and (fboundp 'generix.session:session-workbench-win)
                                   (ignore-errors (funcall 'generix.session:session-workbench-win session)))))
                      (if (and wb (native-window-live-p wb)
                               (eq root (ui-app-root (native-window-app wb))))
                          wb
                          (when (fboundp 'generix.session:session-native-windows)
                            (dolist (nw (ignore-errors (funcall 'generix.session:session-native-windows session)))
                              (when (and nw (native-window-live-p nw)
                                         (or (eq app (native-window-app nw))
                                             (and (typep (native-window-app nw) 'ui-window-app)
                                                  (eq root (ui-app-root (native-window-app nw))))))
                                (return nw)))))))))))
      (when found
        (setf (owner-window app) found))
      found)))

(defun %app-native-window (app)
  "Return the live NATIVE-LISP-WINDOW hosting APP, caching it on APP for 0 B steady-state checks."
  (let ((cached (owner-window app)))
    (cond
      ((and cached (native-window-live-p cached)) cached)
      (t
       (when cached (setf (owner-window app) nil))
       (let ((session (and (boundp 'generix.session:*active-session*)
                           (symbol-value 'generix.session:*active-session*))))
         (%resolve-owner-window-once app session))))))

(defun %app-window-focused-p (app)
  "True when APP's hosting native window currently holds compositor focus (0 B steady-state)."
  (let ((session (and (boundp 'generix.session:*active-session*)
                      (symbol-value 'generix.session:*active-session*))))
    (when session
      (let ((eng (generix.session:session-engine session))
            (win (%app-native-window app)))
        (when (and eng win (native-window-live-p win))
          (let ((entry (window-entry win)))
            (and (typep eng 'generix.tier1:tier1-engine)
                 (typep entry 'generix.tier1:surface-entry)
                 (%entry-focused-p eng entry))))))))

(defun %terminal-viewers (terminal)
  "Return all live MISSION-CONTROL-APP instances currently displaying TERMINAL."
  (let ((viewers nil))
    (dolist (app (%live-mission-control-apps))
      (when (and (not (closed-p app)) (terminal-shown-p app))
        (let ((tv (widget app :terminal-view)))
          (when (and tv (eq terminal (term-terminal tv)))
            (pushnew app viewers :test #'eq)))))
    viewers))

(defun side2-app-may-claim-terminal-p (app terminal)
  "True when APP is allowed to claim PTY size for TERMINAL without thrashing.
Sole viewers may always claim; when multiple live Mission Control views show TERMINAL,
only the currently focused window may claim PTY size while unfocused viewers stay observers."
  (when (and app terminal (not (closed-p app)) (not (sidebar-only-p app)))
    (let* ((viewers (%terminal-viewers terminal))
           (others (remove app viewers :test #'eq)))
      (if (null others)
          t
          (not (null (%app-window-focused-p app)))))))

(defun %demote-other-terminal-claims (claiming-app terminal)
  "Clear stale TERM-CLAIM slots on any other live viewers of TERMINAL so they reflect observer mode
without sending a competing restore resize."
  (dolist (other (%live-mission-control-apps))
    (when (and (not (eq other claiming-app))
               (eq terminal (term-claim other)))
      (setf (term-claim other) nil
            (term-claim-restore other) nil
            (term-pending-size other) nil
            (term-claimed-size other) nil)
      (refresh-terminal-status other))))

(defun %other-app-claiming-terminal-p (app terminal)
  "True when some live MISSION-CONTROL-APP other than APP holds TERM-CLAIM on TERMINAL."
  (dolist (other (%live-mission-control-apps) nil)
    (when (and (not (eq other app))
               (not (closed-p other))
               (eq terminal (term-claim other)))
      (return t))))

(defun sync-detach-focus-claim (app)
  "Detect focus gain on APP with 0 B allocation when unchanged, and trigger auto-claim
if APP just became focused while sharing a terminal with another viewer."
  (let ((focused-p (not (null (%app-window-focused-p app)))))
    (unless (eq focused-p (last-window-focused-p app))
      (setf (last-window-focused-p app) focused-p)
      (when (and focused-p
                 (auto-claim-p app)
                 (terminal-shown-p app)
                 (eq (term-view-mode app) :pty)
                 (fboundp 'maybe-auto-claim-terminal))
        (funcall 'maybe-auto-claim-terminal app))
      t)))

;;; ---------------------------------------------------------------------------
;;; Detach UI Chrome: Header Bar, Graceful Status Banner, Picker & Hosts Bar
;;; ---------------------------------------------------------------------------

(defclass side2-detach-banner (ui-hstack)
  ((severity :initarg :severity :initform :warn :accessor banner-severity))
  (:default-initargs :gap 6 :padding 4 :align :center :visible-p nil)
  (:documentation "Surface-aware warning/error banner shown when a detached Side2 target disconnects or is removed."))

(defmethod ui-render ((node side2-detach-banner) canvas theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (bg (if (eq (banner-severity node) :err)
                 (theme-err-bg theme)
                 (theme-warn-bg theme)))
         (rule (if (litho-theme-p theme)
                   (theme-hairline theme)
                   (bevel-ramp-lo (theme-chrome-ramp theme)))))
    (when (and (plusp w) (plusp h))
      (with-widget-clip (canvas x y w h)
        (if (litho-theme-p theme)
            (progn
              (canvas-fill-rect canvas x y w h bg)
              (when (> h 1)
                (canvas-fill-rect canvas x (+ y h -1) w 1 rule)))
            (paint-bevel canvas x y w h bg
                         (bevel-ramp-hi (theme-chrome-ramp theme))
                         rule :bevel 1)))))
  (call-next-method))

(defun build-detach-header-bar (app)
  "Compact scoped header bar displayed at the top of detached Side2 windows."
  (control
   app 'side2-chrome-bar :detach-bar :rule-role :hairline :gap 6 :padding 4 :align :center :visible-p nil
   :children
   (list
    (control app 'ui-label :detach-header-label :text "Side2" :font :ui-bold :weight 1)
    (control app 'ui-button :sidebar-only-toggle :label "SIDEBAR ONLY" :visible-p nil
             :hint "Toggle narrow host agent sidebar-only view vs full split view"
             :action (lambda (node)
                       (declare (ignore node))
                       (set-side2-sidebar-only app (not (sidebar-only-p app)))))
    (control app 'ui-button :detach-show-tree :label "SHOW TREE" :visible-p nil
             :hint "Show or hide the navigation tree sidebar"
             :action (lambda (node)
                       (declare (ignore node))
                       (set-side2-nav-open app (not (nav-open-p app)))))
    (control app 'ui-button :detach-back-wb :label "BACK TO WB"
             :hint "Focus this Side2 context inside Super-Workbench"
             :action (lambda (node)
                       (declare (ignore node))
                       (detach-back-to-workbench app))))))

(defun build-detach-status-banner (app)
  "Banner shown inside detached windows when the scoped host disconnects or space/tab/agent is removed."
  (control
   app 'side2-detach-banner :detach-status-banner :visible-p nil
   :children
   (list
    (control app 'ui-label :detach-banner-label :text "" :color-role :warn :font :ui-bold :weight 1)
    (control app 'ui-button :detach-banner-reconnect :label "RECONNECT" :visible-p nil
             :hint "Reconnect the scoped Side2 host"
             :action (lambda (node)
                       (declare (ignore node))
                       (let ((ep (%find-scope-endpoint (detach-scope app))))
                         (when ep (invoke-command 'side2-reconnect ep))))))))

(defun build-detach-picker-bar (app)
  "Compact scoped detach strip toggled from the Side2 toolbar on full/embedded windows."
  (flet ((pick-btn (id label hint thunk)
           (control app 'ui-button id :label label :hint hint
                    :action (lambda (node)
                              (declare (ignore node))
                              (setf (detach-menu-open-p app) nil)
                              (apply-chrome-visibility app)
                              (funcall thunk)))))
    (control
     app 'side2-chrome-bar :detach-picker :rule-role :muted :gap 4 :padding 3 :align :center :visible-p nil
     :children
     (list
      (make-instance 'ui-label :text "DETACH:" :font :ui-small :color-role :muted)
      (pick-btn :detach-pick-host "DETACH HOST"
                "Open active host in a detached Side2 window"
                (lambda () (detach-side2-host app)))
      (pick-btn :detach-pick-host-sidebar "HOST SIDEBAR"
                "Open active host as a narrow sidebar-only agent window"
                (lambda ()
                  (let ((host (%resolve-host-target app)))
                    (when host
                      (open-detached-side2-window (build-host-detach-scope host)
                                                  :sidebar-only-p t)))))
      (pick-btn :detach-pick-space "DETACH SPACE"
                "Open active Space in a detached Side2 window"
                (lambda () (detach-side2-space app)))
      (pick-btn :detach-pick-tab "DETACH TAB"
                "Open active Tab in a detached Side2 window"
                (lambda () (detach-side2-tab app)))
      (pick-btn :detach-pick-agent "DETACH AGENT"
                "Open active Agent/Terminal in a minimal detached window"
                (lambda () (detach-side2-agent app)))))))

(defun ensure-side2-detach-controls (app)
  "Idempotently mount detach header/banner/picker controls on APP and DETACH HOST buttons on :HOSTS-BAR."
  (let ((body (widget app :body))
        (toolbar (widget app :toolbar))
        (hosts-bar (widget app :hosts-bar)))
    (when (and body (not (widget app :detach-bar)))
      (let* ((kids (ui-children body))
             (tb (first kids))
             (rest-kids (rest kids))
             (new-bars (list (build-detach-header-bar app)
                             (build-detach-status-banner app)
                             (build-detach-picker-bar app))))
        ;; Keep :toolbar first so ENSURE-WORKSPACE-CONTROLS stays invariant.
        (ui-rebuild-children body (list* tb (append new-bars rest-kids)))))
    (when (and toolbar (null (detach-scope app)) (not (widget app :detach-menu-toggle)))
      (let* ((kids (ui-children toolbar))
             (pop-out (find :pop-out kids :key #'ui-id))
             (btn (control app 'ui-toggle :detach-menu-toggle :label "DETACH..."
                           :hint "Open scoped detach bar (Host, Space, Tab, Agent)"
                           :value (and (detach-menu-open-p app) t)
                           :action (lambda (node)
                                     (setf (detach-menu-open-p app) (not (null (ui-value node))))
                                     (apply-chrome-visibility app)))))
        (ui-rebuild-children
         toolbar
         (if pop-out
             (let ((pos (position pop-out kids)))
               (append (subseq kids 0 pos) (list btn) (nthcdr pos kids)))
             (append kids (list btn))))))
    (when (and hosts-bar (not (widget app :host-detach)))
      (let* ((kids (ui-children hosts-bar))
             (status (find :host-status kids :key #'ui-id))
             (d-btn (control app 'ui-button :host-detach :label "DETACH HOST"
                             :hint "Open selected host in its own scoped Side2 window"
                             :action (lambda (node)
                                       (declare (ignore node))
                                       (when (selected-host app)
                                         (detach-side2-host (selected-host app))))))
             (s-btn (control app 'ui-button :host-detach-sidebar :label "SIDEBAR"
                             :hint "Open selected host in a narrow sidebar-only window"
                             :action (lambda (node)
                                       (declare (ignore node))
                                       (when (selected-host app)
                                         (open-detached-side2-window
                                          (build-host-detach-scope (selected-host app))
                                          :sidebar-only-p t))))))
        (ui-rebuild-children
         hosts-bar
         (if status
             (let ((pos (position status kids)))
               (append (subseq kids 0 pos) (list d-btn s-btn) (nthcdr pos kids)))
             (append kids (list d-btn s-btn))))))))

(defun refresh-side2-detach-controls (app)
  "Synchronize detached header breadcrumb, toggle labels, disconnect/removal banner,
cached window title, and Hosts bar detach buttons."
  (let ((host (selected-host app)))
    (when (widget app :host-detach)
      (set-enabled (widget app :host-detach) host))
    (when (widget app :host-detach-sidebar)
      (set-enabled (widget app :host-detach-sidebar) host)))
  (let ((scope (detach-scope app)))
    (when scope
      (sync-detached-window-title app)
      (let ((hdr (widget app :detach-header-label)))
        (when hdr
          (set-text hdr (compute-detach-header-text scope))))
      (let ((sb-btn (widget app :sidebar-only-toggle)))
        (when sb-btn
          (set-text sb-btn (if (sidebar-only-p app) "FULL" "SIDEBAR ONLY"))))
      (let ((tree-btn (widget app :detach-show-tree)))
        (when tree-btn
          (set-text tree-btn (if (nav-open-p app) "HIDE TREE" "SHOW TREE"))))
      (multiple-value-bind (banner-text reconnect-ep)
          (compute-detach-banner-text scope)
        (let ((banner (widget app :detach-status-banner))
              (lbl (widget app :detach-banner-label))
              (reconn (widget app :detach-banner-reconnect))
              (cache-key (list banner-text (not (null reconnect-ep)))))
          (unless (equal cache-key (cached-detach-banner app))
            (setf (cached-detach-banner app) cache-key)
            (when lbl (set-text lbl (or banner-text "")))
            (when reconn (setf (ui-visible-p reconn) (not (null reconnect-ep))))
            (when banner
              (setf (banner-severity banner) (if reconnect-ep :warn :err)
                    (ui-visible-p banner) (not (null banner-text)))
              (ui-invalidate banner :layout t))))))))

(defun apply-detach-chrome-visibility (app)
  "Apply scoped detached window visibility rules on top of APPLY-CHROME-VISIBILITY."
  (let* ((scope (detach-scope app))
         (kind (and scope (getf scope :kind)))
         (sb-only (and (eq kind :host) (sidebar-only-p app)))
         (focused (term-focused-p app))
         (outer (widget app :outer)))
    ;; Detach header bar (shown on all detached windows unless terminal-focused)
    (when (widget app :detach-bar)
      (setf (ui-visible-p (widget app :detach-bar)) (and (not (null scope)) (not focused))))
    (when (widget app :sidebar-only-toggle)
      (setf (ui-visible-p (widget app :sidebar-only-toggle)) (eq kind :host))
      (set-text (widget app :sidebar-only-toggle) (if sb-only "FULL" "SIDEBAR ONLY")))
    (when (widget app :detach-show-tree)
      (setf (ui-visible-p (widget app :detach-show-tree)) (eq kind :agent))
      (set-text (widget app :detach-show-tree) (if (nav-open-p app) "HIDE TREE" "SHOW TREE")))
    ;; Detach picker strip (only for non-detached windows)
    (when (widget app :detach-menu-toggle)
      (setf (ui-visible-p (widget app :detach-menu-toggle)) (and (null scope) (not focused)))
      (set-toggle (widget app :detach-menu-toggle) (detach-menu-open-p app)))
    (when (widget app :detach-picker)
      (setf (ui-visible-p (widget app :detach-picker))
            (and (null scope) (not focused) (detach-menu-open-p app))))
    (when scope
      ;; Never show multi-host bar or host toggle inside a scoped detached window.
      (when (widget app :hosts-bar)
        (setf (ui-visible-p (widget app :hosts-bar)) nil))
      (when (widget app :hosts-toggle)
        (setf (ui-visible-p (widget app :hosts-toggle)) nil))
      ;; In :AGENT minimal mode or :HOST SIDEBAR-ONLY mode, hide the full toolbar & chips.
      (when (or (eq kind :agent) sb-only)
        (when (widget app :toolbar)
          (setf (ui-visible-p (widget app :toolbar)) nil))
        (when (widget app :chips)
          (setf (ui-visible-p (widget app :chips)) nil)))
      ;; In SIDEBAR-ONLY mode, show ONLY the left tree pane (:FIRST) and hide the view switcher bar.
      (when sb-only
        (when (widget app :view-bar)
          (setf (ui-visible-p (widget app :view-bar)) nil))
        (when (widget app :view-menu)
          (setf (ui-visible-p (widget app :view-menu)) nil))
        (when (typep outer 'collapsible-split)
          (setf (split-only-child outer) :first
                (split-reopen-strip-p outer) nil)))
      ;; In :AGENT minimal mode with sidebar closed, suppress the reopen sash strip for crisp pane-only look.
      (when (and (eq kind :agent) (not (nav-open-p app)) (typep outer 'collapsible-split))
        (setf (split-only-child outer) :second
              (split-reopen-strip-p outer) nil)))))

;;; ---------------------------------------------------------------------------
;;; Window Lookup, Launch Hook & Target Resolution for Desktop Commands
;;; ---------------------------------------------------------------------------

(defvar *open-detached-window-fn* nil
  "Hook installed by GENERIX.SESSION to spawn or focus a detached Side2 NATIVE-LISP-WINDOW.")

(defun find-detached-side2-window (scope &optional session)
  "Return an already-open live detached Side2 NATIVE-LISP-WINDOW matching SCOPE, or NIL."
  (let ((sess (or session
                  (and (boundp 'generix.session:*active-session*)
                       (symbol-value 'generix.session:*active-session*)))))
    (when (and sess scope (fboundp 'generix.session:session-side2-detached-windows))
      (dolist (win (ignore-errors (funcall 'generix.session:session-side2-detached-windows sess)))
        (when (and win (native-window-live-p win))
          (let ((app (native-window-app win)))
            (when (and (typep app 'mission-control-app)
                       (side2-detach-scope-equal-p (detach-scope app) scope))
              (return win))))))))

(defun open-detached-side2-window (scope &key (sidebar-only-p nil sidebar-only-supplied-p) activity)
  "Open a new scoped detached Side2 NATIVE-LISP-WINDOW for SCOPE, or focus an existing
live window already opened for that exact SCOPE."
  (when (and scope *open-detached-window-fn*)
    (if sidebar-only-supplied-p
        (funcall *open-detached-window-fn* scope :sidebar-only-p sidebar-only-p :activity activity)
        (funcall *open-detached-window-fn* scope :activity activity))))

(defun %active-side2-source-app ()
  "Resolve the most relevant live MISSION-CONTROL-APP to infer detach targets from."
  (let ((apps (%live-mission-control-apps)))
    (or (find-if #'%app-window-focused-p apps)
        (multiple-value-bind (wb-win wb-app mc-app) (%find-workbench-side2-app)
          (declare (ignore wb-win wb-app))
          mc-app)
        (first apps))))

(defun %app-active-terminal (app)
  (when app
    (let ((tv (widget app :terminal-view)))
      (or (and tv (term-terminal tv))
          (term-choice app)
          (typecase (layout-target app)
            (side2-terminal (layout-target app))
            (side2-pane (side2-pane-terminal (layout-target app)))
            (side2-agent (side2-agent-terminal (layout-target app))))))))

(defun %resolve-host-target (target)
  "Resolve TARGET (or active Side2 context) into a SIDE2-ENDPOINT or SIDE2-DAEMON."
  (typecase target
    (side2-endpoint target)
    (side2-daemon target)
    (side2-object (side2-object-daemon target))
    (string (find target (known-hosts) :key #'endpoint-name :test #'string=))
    (t
     (let ((app (or (%resolve-mc-app target) (%active-side2-source-app))))
       (or (when app
             (let ((lt (layout-target app))
                   (sc (scope-target app))
                   (term (%app-active-terminal app)))
               (or (and (typep lt '(or side2-endpoint side2-daemon)) lt)
                   (and (typep lt 'side2-object) (side2-object-daemon lt))
                   (and (typep sc '(or side2-endpoint side2-daemon)) sc)
                   (and (typep sc 'side2-object) (side2-object-daemon sc))
                   (and term (side2-object-daemon term))
                   (selected-host app))))
           (first (side2-endpoints))
           (first (known-hosts)))))))

(defun %resolve-space-target (target)
  "Resolve TARGET (or active Side2 context) into a live SIDE2-SPACE."
  (typecase target
    (side2-space target)
    (side2-tab (side2-tab-space target))
    (side2-pane (side2-tab-space (side2-pane-tab target)))
    (side2-terminal (let* ((p (side2-terminal-pane target))
                           (tb (and p (side2-pane-tab p))))
                      (or (and tb (side2-tab-space tb))
                          (let ((d (side2-object-daemon target)))
                            (and d (or (side2-daemon-active-space d)
                                       (first (side2-daemon-spaces d))))))))
    (side2-agent (let ((term (side2-agent-terminal target)))
                   (when term (%resolve-space-target term))))
    (side2-daemon (or (side2-daemon-active-space target) (first (side2-daemon-spaces target))))
    (side2-endpoint (let ((d (endpoint-daemon target)))
                      (when d (%resolve-space-target d))))
    (t
     (let ((app (or (%resolve-mc-app target) (%active-side2-source-app))))
       (or (when app
             (or (layout-space (layout-target app))
                 (layout-space (scope-target app))
                 (let ((term (%app-active-terminal app)))
                   (when term (%resolve-space-target term)))
                 (let ((sh (selected-host app)))
                   (when sh (%resolve-space-target sh)))))
           (let ((d (find-if #'side2-daemon-live-p (side2-daemons))))
             (when d (%resolve-space-target d))))))))

(defun %resolve-tab-target (target)
  "Resolve TARGET (or active Side2 context) into a live SIDE2-TAB."
  (typecase target
    (side2-tab target)
    (side2-pane (side2-pane-tab target))
    (side2-terminal (let ((p (side2-terminal-pane target)))
                      (and p (side2-pane-tab p))))
    (side2-agent (let ((term (side2-agent-terminal target)))
                   (when term (%resolve-tab-target term))))
    (side2-space (or (side2-space-active-tab target) (first (side2-space-tabs target))))
    (side2-daemon (let ((sp (%resolve-space-target target)))
                    (when sp (%resolve-tab-target sp))))
    (side2-endpoint (let ((sp (%resolve-space-target target)))
                      (when sp (%resolve-tab-target sp))))
    (t
     (let ((app (or (%resolve-mc-app target) (%active-side2-source-app))))
       (or (when app
             (or (layout-tab (layout-target app))
                 (layout-tab (scope-target app))
                 (let ((term (%app-active-terminal app)))
                   (when term (%resolve-tab-target term)))
                 (let ((sp (%resolve-space-target app)))
                   (when sp (%resolve-tab-target sp)))))
           (let ((sp (%resolve-space-target nil)))
             (when sp (%resolve-tab-target sp))))))))

(defun %resolve-agent-target (target)
  "Resolve TARGET (or active Side2 context) into a live SIDE2-TERMINAL."
  (typecase target
    (side2-terminal target)
    (side2-agent (side2-agent-terminal target))
    (side2-pane (side2-pane-terminal target))
    (side2-tab (let ((ap (side2-tab-active-pane target)))
                 (or (and ap (side2-pane-terminal ap))
                     (first (tab-terminals target)))))
    (side2-space (let ((at (or (side2-space-active-tab target) (first (side2-space-tabs target)))))
                   (or (and at (%resolve-agent-target at))
                       (first (space-terminals target)))))
    (side2-daemon (or (find-if #'side2-terminal-alive-p (side2-daemon-terminals target))
                      (first (side2-daemon-terminals target))))
    (side2-endpoint (let ((d (endpoint-daemon target)))
                      (when d (%resolve-agent-target d))))
    (t
     (let ((app (or (%resolve-mc-app target) (%active-side2-source-app))))
       (or (when app (%app-active-terminal app))
           (find-if #'side2-terminal-alive-p (all-terminals))
           (first (all-terminals)))))))

;;; ---------------------------------------------------------------------------
;;; Exported Desktop Commands
;;; ---------------------------------------------------------------------------

(define-command detach-side2-host ((target presentation-object)) ()
  "Open or focus a detached Side2 window scoped strictly to TARGET host (or the active host).
Pass a plist (:TARGET host :SIDEBAR-ONLY-P t) to open directly in narrow sidebar-only mode."
  (let* ((plist-p (and (consp target) (keywordp (first target))))
         (raw-target (if plist-p (getf target :target) target))
         (sb-only (and plist-p (getf target :sidebar-only-p)))
         (sb-supplied (and plist-p (not (eq :missing (getf target :sidebar-only-p :missing)))))
         (host (%resolve-host-target raw-target))
         (scope (and host (build-host-detach-scope host))))
    (when scope
      (if sb-supplied
          (open-detached-side2-window scope :sidebar-only-p sb-only)
          (open-detached-side2-window scope)))))

(define-command detach-side2-space ((target presentation-object)) ()
  "Open or focus a detached Side2 window scoped strictly to TARGET Space (or the active Space)."
  (let* ((space (%resolve-space-target target))
         (scope (and space (build-space-detach-scope space))))
    (when scope
      (open-detached-side2-window scope))))

(define-command detach-side2-tab ((target presentation-object)) ()
  "Open or focus a detached Side2 window scoped strictly to TARGET Tab (or the active Tab)."
  (let* ((tab (%resolve-tab-target target))
         (scope (and tab (build-tab-detach-scope tab))))
    (when scope
      (open-detached-side2-window scope))))

(define-command detach-side2-agent ((target presentation-object)) ()
  "Open or focus a minimal detached Side2 window scoped strictly to TARGET Agent/Terminal (or the active one)."
  (let* ((term (%resolve-agent-target target))
         (scope (and term (build-agent-detach-scope term))))
    (when scope
      (open-detached-side2-window scope))))
