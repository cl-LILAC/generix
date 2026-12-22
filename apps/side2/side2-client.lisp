(in-package #:generix.side2)

;;; side2d companion client.

;;; The shared cl-side2 client owns the protocol, RPCs and connection state.
;;; Workbench interns presentation objects here and paints binary frames through
;;; libgenerix_side2_grid. Loading this file never opens a socket.


;; The reviewer's and the terminal's additions are exported here so
;; lisp/package.lisp, which other work owns, stays as it is.
(export '(side2-reviewer-available-p
          ;; UTF-8 geometry
          utf8-boundary-p utf8-floor utf8-char-count utf8-column-byte utf8-line-starts
          utf8-string
          ;; Buffers under review
          side2-find-buffer side2-buffer-label side2-buffer-text-state side2-buffer-octets
          side2-buffer-string side2-buffer-line-count side2-buffer-line-bounds
          side2-buffer-line-string side2-buffer-byte-line side2-buffer-byte-position
          side2-buffer-position-byte
          side2-buffer-highlights side2-buffer-proposals side2-buffer-hunks
          side2-buffer-diagnostics side2-buffer-annotations side2-buffer-stamp
          side2-buffer-watched-p side2-watch-buffer side2-unwatch-buffer side2-open-buffer
          ;; Proposals and hunks
          side2-proposal side2-proposal-buffer side2-proposal-label side2-proposal-hunks
          side2-hunk side2-hunk-proposal side2-hunk-buffer side2-hunk-index side2-hunk-start
          side2-hunk-end side2-hunk-replacement side2-hunk-status side2-hunk-note
          side2-hunk-open-p side2-hunk-name side2-hunk-preview side2-hunk-patched-string
          side2-resolve-hunk
          ;; Diagnostics and annotations
          side2-diagnostic side2-diagnostic-buffer side2-diagnostic-line
          side2-diagnostic-column side2-diagnostic-end-line side2-diagnostic-end-column
          side2-diagnostic-severity side2-diagnostic-severity-label side2-diagnostic-message
          side2-annotation side2-annotation-buffer side2-annotation-line side2-annotation-text
          ;; Talking to an agent
          side2-send-to-agent
          ;; Terminals
          side2-terminals-available-p side2-terminal-serial
          side2-terminal-done-unread-p side2-acknowledge-completion
          side2-agent-question-pending-p
          side2-terminal-attached-p side2-attach-terminal side2-detach-terminal
          side2-send-terminal-key side2-send-terminal-text side2-paste-to-terminal
          side2-claim-terminal-size side2-scroll-terminal
          side2-terminal-info side2-terminal-row-text side2-terminal-cell side2-terminal-error
          side2-terminal-geometry side2-terminal-frames side2-paint-terminal
          ghostty-key ghostty-mods keysym-text
          ;; Commands
          accept-hunk reject-hunk send-to-side2-agent open-side2-buffer
          attach-side2-terminal detach-side2-terminal))

;; Spaces, tabs and flat shell lists; remote hosts; hooks; Activity pairing.
(export '(side2-layout-available-p
          side2-tab-nodes side2-tab-node side2-tab-active-leaf side2-tab-active-pane
          side2-tab-shells side2-tab-active-shell side2-tab-active-session-id
          side2-tab-editable-p side2-find-space side2-find-tab side2-daemon-active-space
          side2-space-active-tab
          side2-tab-layout side2-layout-append side2-layout-remove side2-layout-close
          side2-layout-leaves side2-layout-valid-p
          side2-create-space side2-rename-space side2-select-space
          side2-create-tab side2-close-tab side2-select-tab side2-create-terminal
          side2-update-tab-layout side2-add-shell side2-select-shell side2-close-shell
          side2-close-pane side2-focus-pane
          create-side2-space rename-side2-space select-side2-space
          create-side2-tab close-side2-tab select-side2-tab
          add-side2-shell select-side2-shell close-side2-shell
          close-side2-pane focus-side2-pane
          ;; Remote hosts
          endpoint-ssh-host endpoint-local-forward-socket endpoint-ssh-process
          endpoint-tunnel-state endpoint-tunnel-message endpoint-tunnel-attempts
          endpoint-auto-reconnect-p endpoint-managed-p
          *ssh-tunnel-starter* *ssh-tunnel-stopper* *ssh-tunnel-alive-p*
          ssh-tunnel-command valid-ssh-host-p default-remote-socket default-forward-socket
          *side2-forward-directory*
          side2-connect-remote-host side2-disconnect-remote-host side2-reconnect-remote-host
          side2-find-endpoint reconnect-side2-host disconnect-side2-host
          side2-remote-hosts side2-forget-remote-host side2-object-current-p
          *side2-hosts-path* *side2-hosts-persist-p*
          side2-save-remote-hosts side2-load-saved-hosts
          ;; Hooks
          define-side2-hook register-side2-hook remove-side2-hook list-side2-hooks
          find-side2-hook reset-side2-hook side2-hook-events
          side2-hook side2-hook-name side2-hook-event side2-hook-function
          side2-hook-documentation side2-hook-runs side2-hook-fault-count
          side2-hook-tripped-p side2-hook-last-error
          ;; Activity pairing
          *side2-sync-activities-p* *side2-sync-endpoint* *side2-space-activity-function*
          side2-sync-daemon side2-space-activity-name side2-activity-space
          side2-sync-activity-to-space side2-on-activity-switched
          ;; Transcripts (ABI 5)
          side2-terminal-rename-available-p
          side2-rename-terminal-protocol
          *side2-pane-name-hook*
          ;; SpaceDelete / TerminalClose / starter template argv
          side2-delete-available-p
          side2-template-argv
          side2-delete-space
          side2-close-terminal
          side2-delete-terminal
          delete-side2-space
          close-side2-terminal
          ;; 2-way read/unread TerminalClearFlags sync
          side2-clear-flags-available-p
          side2-clear-terminal-flags
          *side2-terminal-unread-cleared-hook*
          ;; Wire v5 capabilities, heartbeat, Rev 6 ImageFetch, and daemon-owned FleetMesh
          +wire-cap-compact-frames+ +wire-cap-event-replay+ +wire-cap-transcript-push+
          +wire-cap-fleet-mesh+ +wire-cap-heartbeat+ +wire-cap-image-fetch+
          +wire-cap-terminal-rename+
          endpoint-capabilities endpoint-has-capability-p endpoint-rtt-ms
          side2-image-fetch-available-p side2-fetch-image
          side2-fleet-mesh-available-p side2-primary-fleet-endpoint
          side2-fleet-peer fleet-peer-id fleet-peer-label fleet-peer-ssh
          fleet-peer-state fleet-peer-error fleet-peer-active-target
          fleet-peer-transport fleet-peer-rtt-ms fleet-peer-daemon-id
          fleet-peer-protocol-version fleet-peer-capabilities
          endpoint-fleet-peers side2-fleet-peers
          side2-fleet-endpoint endpoint-fleet-peer-id endpoint-fleet-parent
          endpoint-fleet-ssh endpoint-fleet-peer-state endpoint-fleet-peer-error
          endpoint-fleet-transport endpoint-fleet-peer-rtt-ms
          *side2-auto-bind-fleet-peers-p*
          side2-connect-fleet-peer side2-list-fleet-peers
          side2-upsert-fleet-peer side2-remove-fleet-peer side2-reconnect-fleet-peer
          ;; Prompt V2 model accessors and rich answer API
          side2-prompt-schema-version
          side2-prompt-title
          side2-prompt-multi-select-p
          side2-prompt-allow-custom-p
          side2-prompt-custom-placeholder
          side2-prompt-questions
          side2-prompt-effective-questions
          side2-send-prompt-answer-v2
          ;; Activity timestamps, persisted local fallback, rollups & staleness
          side2-terminal-created-at-ms
          side2-terminal-last-activity-ms
          *side2-now-ms-fn*
          side2-default-now-ms
          side2-now-ms
          +side2-stale-threshold-ms+
          +side2-default-cleanup-threshold-ms+
          *side2-activity-path*
          *side2-activity-persist-p*
          *side2-activity-flush-interval-ms*
          side2-load-activity-timestamps
          side2-save-activity-timestamps
          side2-flush-activity-timestamps
          side2-record-terminal-activity
          side2-object-last-activity-ms
          side2-space-last-activity-ms
          side2-tab-last-activity-ms
          side2-daemon-last-activity-ms
          side2-object-age-ms
          side2-object-stale-p))
(defconstant +image-fetch-revision+ 6
  "Minimum side2d protocol revision supporting ImageFetch.")
(defconstant +terminal-rename-revision+ 7
  "Minimum side2d protocol revision supporting TerminalRename.")
(defconstant +wire-cap-compact-frames+  (ash 1 0) "Wire v5 capability: compact terminal frame encoding.")
(defconstant +wire-cap-event-replay+    (ash 1 1) "Wire v5 capability: event sequence markers and replay.")
(defconstant +wire-cap-transcript-push+ (ash 1 2) "Wire v5 capability: daemon-pushed transcript updates.")
(defconstant +wire-cap-fleet-mesh+      (ash 1 3) "Wire v5 capability: daemon-owned FleetMesh peer proxy.")
(defconstant +wire-cap-heartbeat+       (ash 1 4) "Wire v5 capability: Ping/Pong keepalive and RTT.")
(defconstant +wire-cap-image-fetch+     (ash 1 5) "Wire v6 capability: remote ImageFetch RPC.")
(defconstant +wire-cap-terminal-rename+ (ash 1 6) "Wire v7 capability: TerminalRename RPC.")

(defvar *grid-serial-sap* nil)
(declaim (type (or null sb-sys:system-area-pointer) *grid-serial-sap*))

(defun default-socket-path ()
  "WebSocket endpoint for the local side2d. SIDE2_SOCKET belongs to binary IPC."
  (let ((path (sb-posix:getenv "SIDE2_WS_SOCKET")))
    (if (plusp (length path)) path (cl-side2:default-side2-ws-unix-path))))

(defun side2-available-p () "Whether the Common Lisp client is present." t)
(defun side2-protocol-info ()
  "Return the protocol and client used for new connections."
  (list :available t :protocol :v2 :backend :cl-side2))
(defun side2-layout-available-p () "Whether the client supports workspace edits." t)
(defun side2-delete-available-p () "Whether the client supports removal." t)
(defun side2-clear-flags-available-p () "Whether the client can clear attention flags." t)
(defun side2-terminal-rename-available-p (&optional daemon)
  "Return true if DAEMON is live and accepts rename requests."
  (or (null daemon) (side2-daemon-live-p daemon)))
(defun side2-image-fetch-available-p (&optional daemon)
  "Return true if DAEMON is live and supports image fetch."
  (or (null daemon) (side2-daemon-live-p daemon)))

(defvar *side2-terminal-unread-cleared-hook* nil
  "Optional callback (lambda (terminal)) invoked when a live TerminalStatusUpdate
clears a terminal's unread/attention flags (e.g. read remotely in cadrlet).")

(defun side2-template-argv (template)
  "Map a starter template keyword or name (shell, claude, codex, agy) to TerminalCreate argv."
  (let ((key (cond ((null template) "shell")
                   ((symbolp template) (string-downcase (symbol-name template)))
                   ((stringp template) (string-downcase (string-trim '(#\Space #\Tab) template)))
                   (t "shell"))))
    (cond ((or (zerop (length key)) (string= key "shell")) nil)
          ((member key '("claude" "codex" "agy") :test #'string=) (list key))
          (t (list key)))))

(defun %normalize-template-name (template)
  (let ((key (cond ((null template) nil)
                   ((symbolp template) (string-downcase (symbol-name template)))
                   ((stringp template) (string-downcase (string-trim '(#\Space #\Tab) template)))
                   (t nil))))
    (when (and (stringp key) (plusp (length key))) key)))

(defclass side2-endpoint ()
  ((name :initarg :name :initform "local" :reader endpoint-name)
   (socket-path :initarg :socket-path :reader endpoint-socket-path)
   (client-name :initarg :client-name :initform "generix" :reader endpoint-client-name)
   ;; :companion never publishes EditorContext; side2d keeps one slot for it.
   (mode :initarg :mode :initform :companion :reader endpoint-mode)
   ;; Policy for a future terminal attach. :observer never sends TerminalResize.
   (resize-policy :initarg :resize-policy :initform :observer :reader endpoint-resize-policy)
   (state :initform :closed :accessor endpoint-state)
   (message :initform "" :accessor endpoint-message)
   (attempt :initform 0 :accessor endpoint-attempt)
   (retry-ms :initform 0 :accessor endpoint-retry-ms)
   (synced :initform nil :accessor endpoint-synced-p)
   (daemon :initform nil :accessor endpoint-daemon)
   (decode-faults :initform 0 :accessor endpoint-decode-faults)
   (capabilities :initform 0 :accessor endpoint-capabilities)
   (fleet-peers :initform nil :accessor endpoint-fleet-peers))
  (:documentation "One way to reach a side2d. The base class is a Unix socket on this host."))

(defclass side2-cl-endpoint (side2-endpoint)
  ((cl-client       :initarg :cl-client       :initform nil :accessor cl-endpoint-client)
   (cl-transport    :initarg :cl-transport    :initform nil :accessor cl-endpoint-transport)
   (cl-peer-id      :initarg :cl-peer-id         :initform ""  :accessor cl-endpoint-peer-id)
   (binary-frames-p :initarg :binary-frames-p :initform t   :accessor cl-endpoint-binary-frames-p)
   (grids           :initform (make-hash-table :test #'eql) :reader cl-endpoint-grids)
   (transcript-subs :initform (make-hash-table :test #'eql) :reader cl-endpoint-transcript-subs)
   (retry-at :initform nil :accessor retry-at)
   (refreshing :initform nil :accessor refreshing)
   (saved-edits :initform nil :accessor saved-edits)
   (terminal-errors :initform (make-hash-table) :reader terminal-errors)
   (buffer-changes :initform nil :accessor buffer-changes)
   (consume-frame :initform nil :accessor consume-frame))
  (:documentation "Side2 endpoint driven by pure-CL cl-side2 transport + thin C ABI grid/painter adapter."))
(defclass side2-fleet-peer ()
  ((id :initarg :id :reader fleet-peer-id)
   (label :initarg :label :initform "" :accessor fleet-peer-label)
   (ssh :initarg :ssh :initform "" :accessor fleet-peer-ssh)
   (state :initarg :state :initform :disconnected :accessor fleet-peer-state)
   (error :initarg :error :initform "" :accessor fleet-peer-error)
   (active-target :initarg :active-target :initform "" :accessor fleet-peer-active-target)
   (transport :initarg :transport :initform "" :accessor fleet-peer-transport)
   (rtt-ms :initarg :rtt-ms :initform 0 :accessor fleet-peer-rtt-ms)
   (daemon-id :initarg :daemon-id :initform 0 :accessor fleet-peer-daemon-id)
   (protocol-version :initarg :protocol-version :initform 0 :accessor fleet-peer-protocol-version)
   (capabilities :initarg :capabilities :initform 0 :accessor fleet-peer-capabilities))
  (:documentation "One remote side2d peer managed by a local side2d's FleetMesh."))

(defclass side2-fleet-endpoint (side2-cl-endpoint)
  ((peer-id :initarg :peer-id :reader endpoint-fleet-peer-id)
   (parent :initarg :parent :reader endpoint-fleet-parent)
   (ssh :initarg :ssh :initform "" :accessor endpoint-fleet-ssh)
   (peer-state :initarg :peer-state :initform :disconnected :accessor endpoint-fleet-peer-state)
   (peer-error :initarg :peer-error :initform "" :accessor endpoint-fleet-peer-error)
   (transport :initarg :transport :initform "" :accessor endpoint-fleet-transport)
   (peer-rtt-ms :initarg :peer-rtt-ms :initform 0 :accessor endpoint-fleet-peer-rtt-ms))
  (:documentation "A remote side2d reached via local side2d's daemon-owned FleetMesh (FleetBind)."))

(defun endpoint-has-capability-p (endpoint cap)
  "True when ENDPOINT negotiated wire capability bitmask CAP."
  (and endpoint (not (zerop (logand (endpoint-capabilities endpoint) cap)))))


(defun endpoint-rtt-ms (endpoint)
  "Measured RTT of a mesh endpoint, or zero if unknown."
  (if (typep endpoint 'side2-fleet-endpoint) (endpoint-fleet-peer-rtt-ms endpoint) 0))
(defun side2-fleet-mesh-available-p (&optional endpoint)
  "Whether ENDPOINT provides daemon-owned fleet routing."
  (or (null endpoint) (and (eq (endpoint-state endpoint) :connected)
                           (endpoint-has-capability-p endpoint +wire-cap-fleet-mesh+))))

(defclass side2-forwarded-endpoint (side2-cl-endpoint)
  ((ssh-host :initarg :ssh-host :initarg :remote-host :reader endpoint-ssh-host
             :reader endpoint-remote-host)
   (remote-socket :initarg :remote-socket :initform nil :reader endpoint-remote-socket)
   ;; True when Generix starts, watches and stops the tunnel (section 5d).
   (managed :initarg :managed :initform nil :reader endpoint-managed-p)
   (ssh-process :initform nil :accessor endpoint-ssh-process)
   ;; :external (not managed), :starting, :up, :failed or :stopped.
   (tunnel-state :initform :external :accessor endpoint-tunnel-state)
   (tunnel-message :initform "" :accessor endpoint-tunnel-message)
   (tunnel-attempts :initform 0 :accessor endpoint-tunnel-attempts)
   (auto-reconnect-p :initarg :auto-reconnect-p :initform t :accessor endpoint-auto-reconnect-p)
   (tunnel-deadline :initform 0 :accessor endpoint-tunnel-deadline))
  (:documentation "A side2d on another host whose socket is forwarded to SOCKET-PATH on
this host (ssh -L local.sock:remote.sock). SIDE2-CONNECT-REMOTE-HOST makes a
managed one, whose tunnel Generix runs. One made by hand and given to
SIDE2-CONNECT expects a tunnel that something else keeps up."))

(defun endpoint-local-forward-socket (endpoint)
  "The local socket the remote one is forwarded to: the endpoint's SOCKET-PATH."
  (endpoint-socket-path endpoint))

(defgeneric endpoint-label (endpoint)
  (:method ((endpoint side2-endpoint)) (endpoint-name endpoint))
  (:method ((endpoint side2-fleet-endpoint))
    (format nil "~A (mesh~:[~; ~A~])" (endpoint-name endpoint)
            (plusp (length (endpoint-fleet-ssh endpoint)))
            (endpoint-fleet-ssh endpoint)))
  (:method ((endpoint side2-forwarded-endpoint))
    (format nil "~A (ssh ~A)" (endpoint-name endpoint) (endpoint-remote-host endpoint))))

(defun endpoint-may-publish-editor-context-p (endpoint)
  "False for every companion endpoint: the daemon's single EditorContext slot
belongs to the editor the user is actually typing in."
  (not (eq (endpoint-mode endpoint) :companion)))

(defclass side2-object ()
  ((daemon :initarg :daemon :reader side2-object-daemon)
   (id :initarg :id :reader side2-object-id))
  (:documentation "A daemon-owned object, interned by id so views can hold it by identity."))

(defclass side2-daemon ()
  ((id :initarg :id :reader side2-daemon-id)
   (endpoint :initarg :endpoint :accessor side2-daemon-endpoint)
   (version :initform 0 :accessor side2-daemon-version)
   (workspace-rev :initform 0 :accessor side2-daemon-workspace-rev)
   (active-space-id :initform 0 :accessor side2-daemon-active-space-id)
   (spaces :initform nil :accessor side2-daemon-spaces)
   (terminals :initform nil :accessor side2-daemon-terminals)
   (buffers :initform nil :accessor side2-daemon-buffers)
   (agents :initform nil :accessor side2-daemon-agents)
   (prompts :initform nil :accessor side2-daemon-prompts)
   (tables :initform (make-hash-table :test #'equal) :reader %daemon-tables)))

(defclass side2-space (side2-object)
  ((name :initform "" :accessor side2-space-name)
   (cwd :initform "" :accessor side2-space-cwd)
   (active-tab-id :initform 0 :accessor side2-space-active-tab-id)
   ;; The most recent local choice while a view selection is in flight.
   (pending-pane-selection :initform nil :accessor %pending-pane-selection)
   (tabs :initform nil :accessor side2-space-tabs)
   (labels :initform nil :accessor side2-space-labels)))

(defclass side2-tab (side2-object)
  ((space :initform nil :accessor side2-tab-space)
   (title :initform "" :accessor side2-tab-title)
   (pinned :initform nil :accessor side2-tab-pinned-p)
   (panes :initform nil :accessor side2-tab-panes)
   (labels :initform nil :accessor side2-tab-labels)
   ;; Flat vector of SIDE2-PANE shells in this tab (legacy is_split trees are
   ;; auto-flattened into leaf order on read). ACTIVE-LEAF indexes NODES.
   (nodes :initform #() :accessor side2-tab-nodes)
   (active-leaf :initform 0 :accessor side2-tab-active-leaf)
   (tree-p :initform nil :accessor side2-tab-tree-p)))

(defclass side2-pane (side2-object)
  ((tab :initform nil :accessor side2-pane-tab)
   (index :initform 0 :accessor side2-pane-index)
   ;; Raw node index in the last wire TabState from side2d (differs from INDEX
   ;; only before a legacy split TabState has been flattened on the daemon).
   (wire-index :initform 0 :accessor %pane-wire-index)
   (kind :initform :terminal :accessor side2-pane-kind)
   (terminal :initform nil :accessor side2-pane-terminal)
   (buffer :initform nil :accessor side2-pane-buffer)
   (name :initform "" :accessor side2-pane-name)
   (harness :initform "" :accessor side2-pane-harness)
   (cwd :initform "" :accessor side2-pane-cwd)
   (active :initform nil :accessor side2-pane-active-p)))

(defclass side2-terminal (side2-object)
  (;; A close acknowledgement is independent of the process lifecycle.
   ;; Keep it on this exact object, never on a reusable session number.
   (delete-status :initform nil :accessor %terminal-delete-status)
   (cols :initform 0 :accessor side2-terminal-cols)
   (rows :initform 0 :accessor side2-terminal-rows)
   (alive :initform t :accessor side2-terminal-alive-p)
   (exit-status :initform -1 :accessor side2-terminal-exit-status)
   (attention :initform nil :accessor side2-terminal-attention-p)
   (unread :initform nil :accessor side2-terminal-unread-p)
   ;; One turn per daemon/session, shared by its views. :PENDING can
   ;; notify. :RESTORED can only recover a badge. Both need sustained idle.
   (turn :initform nil :accessor %terminal-turn)
   (idle-deadline :initform nil :accessor %terminal-idle-deadline)
   ;; True while the grid adapter keeps this terminal's screen (section 5b).
   (attached :initform nil :accessor side2-terminal-attached-p)
   ;; side2.v2 lifecycle state: :active, :exited, :detached, or :removed.
   (lifecycle :initform :active :accessor side2-terminal-lifecycle)
   ;; Last protocol pane_name observed for this terminal across WorkspaceState updates.
   (last-pane-name :initform "" :accessor %terminal-last-pane-name)
   ;; Activity timestamps (Unix epoch ms, or NIL before observed).
   (created-at-ms :initform nil :accessor side2-terminal-created-at-ms)
   (last-activity-ms :initform nil :accessor side2-terminal-last-activity-ms)
   ;; True once authoritative timestamps were supplied by side2d for this terminal.
   (server-timestamps-p :initform nil :accessor %terminal-server-timestamps-p)))

(setf (documentation 'side2-terminal-created-at-ms 'function)
      "Unix epoch millisecond timestamp when a SIDE2-TERMINAL was created, or NIL if unknown."
      (documentation 'side2-terminal-last-activity-ms 'function)
      "Unix epoch millisecond timestamp of the most recent activity on a SIDE2-TERMINAL, or NIL if unknown.")

(defclass side2-buffer (side2-object)
  ((path :initform "" :accessor side2-buffer-path)
   (revision :initform 0 :accessor side2-buffer-revision)
   (dirty :initform nil :accessor side2-buffer-dirty-p)
   ;; Review state. Text, highlights, diagnostics and annotations are held
   ;; only while the buffer is watched; proposals are always current.
   (watched :initform nil :accessor side2-buffer-watched-p)
   ;; NIL, :loading, :ready, :too-large or :missing.
   (text-state :initform nil :accessor side2-buffer-text-state)
   (octets :initform nil :accessor side2-buffer-octets)
   (line-starts :initform nil :accessor side2-buffer-line-starts)
   (highlights :initform nil :accessor side2-buffer-highlights)
   (highlight-revision :initform -1 :accessor side2-buffer-highlight-revision)
   (proposals :initform nil :accessor side2-buffer-proposals)
   (diagnostics :initform nil :accessor side2-buffer-diagnostics)
   (annotations :initform nil :accessor side2-buffer-annotations)
   (stamp :initform 0 :accessor side2-buffer-stamp))
  (:documentation "A side2d editor buffer. Its text is UTF-8 octets: every offset
side2d reports is a byte offset. STAMP changes whenever anything a review shows
about the buffer changes."))

(defclass side2-proposal (side2-object)
  ((buffer :initarg :buffer :reader side2-proposal-buffer)
   (label :initform "" :accessor side2-proposal-label)
   (hunks :initform nil :accessor side2-proposal-hunks))
  (:documentation "A set of edits an agent proposes for one buffer. Its id is the proposal id."))

(defclass side2-hunk (side2-object)
  ((proposal :initarg :proposal :reader side2-hunk-proposal)
   (index :initarg :index :reader side2-hunk-index)
   (start :initform 0 :accessor side2-hunk-start)
   (end :initform 0 :accessor side2-hunk-end)
   (replacement :initform (make-array 0 :element-type '(unsigned-byte 8))
                :accessor side2-hunk-replacement)
   ;; :open, :accepting, :rejecting, :accepted, :rejected or :gone.
   (status :initform :open :accessor side2-hunk-status)
   (note :initform "" :accessor side2-hunk-note))
  (:documentation "One edit of a proposal: replace the bytes [START, END) with
REPLACEMENT. Its id is (proposal-id . index)."))

(defclass side2-diagnostic (side2-object)
  ((buffer :initarg :buffer :reader side2-diagnostic-buffer)
   (line :initform 1 :accessor side2-diagnostic-line)
   (column :initform 1 :accessor side2-diagnostic-column)
   (end-line :initform 1 :accessor side2-diagnostic-end-line)
   (end-column :initform 1 :accessor side2-diagnostic-end-column)
   (severity :initform 1 :accessor side2-diagnostic-severity)
   (message :initform "" :accessor side2-diagnostic-message))
  (:documentation "A language-server finding. Lines and columns are 1-based and
columns count characters, as side2d reports them."))

(defclass side2-annotation (side2-object)
  ((buffer :initarg :buffer :reader side2-annotation-buffer)
   (line :initarg :line :reader side2-annotation-line)
   (text :initform "" :accessor side2-annotation-text))
  (:documentation "A note an agent left on a line (1-based). Its id is (buffer-id . line)."))

(defclass side2-agent (side2-object)
  ((state :initform :unknown :accessor side2-agent-state)
   (question-pending :initform nil :accessor side2-agent-question-pending-p)
   (harness :initform "" :accessor side2-agent-harness)
   (detail :initform "" :accessor side2-agent-detail)
   (source :initform "" :accessor side2-agent-source)
   (external-session-id :initform "" :accessor side2-agent-external-session-id)
   (seq :initform 0 :accessor side2-agent-seq))
  (:documentation "Agent status of one terminal session. Its id is the session id."))

(defclass side2-prompt (side2-object)
  ((epoch :initarg :epoch :reader side2-prompt-epoch)
   (session-id :initform 0 :accessor side2-prompt-session-id)
   (question :initform "" :accessor side2-prompt-question)
   (options :initform nil :accessor side2-prompt-options)
   (schema-version :initarg :schema-version :initform 1 :accessor side2-prompt-schema-version)
   (title :initarg :title :initform "" :accessor side2-prompt-title)
   (multi-select-p :initarg :multi-select-p :initform nil :accessor side2-prompt-multi-select-p)
   (allow-custom-p :initarg :allow-custom-p :initform nil :accessor side2-prompt-allow-custom-p)
   (custom-placeholder :initarg :custom-placeholder :initform "" :accessor side2-prompt-custom-placeholder)
   (questions :initarg :questions :initform nil :accessor side2-prompt-questions)
   ;; :open, :answering, or the daemon's final status string.
   (status :initform :open :accessor side2-prompt-status)
   (choice :initform nil :accessor side2-prompt-choice)))

(setf (documentation 'side2-prompt-schema-version 'function)
      "Wire schema version for a SIDE2-PROMPT (1 for legacy, 2 for Prompt V2)."
      (documentation 'side2-prompt-title 'function)
      "Optional display title for a Prompt V2 SIDE2-PROMPT."
      (documentation 'side2-prompt-multi-select-p 'function)
      "Non-NIL when multiple options may be selected on a SIDE2-PROMPT."
      (documentation 'side2-prompt-allow-custom-p 'function)
      "Non-NIL when free-form multiline custom replies are allowed on a SIDE2-PROMPT."
      (documentation 'side2-prompt-custom-placeholder 'function)
      "Optional placeholder string for the custom reply field of a SIDE2-PROMPT."
      (documentation 'side2-prompt-questions 'function)
      "Ordered list of CL-SIDE2:SIDE2-PROMPT-QUESTION items belonging to a SIDE2-PROMPT.")

(defvar *endpoints* nil "Endpoints with a live connection, oldest first.")
(defvar *daemons* (make-hash-table) "Daemon id -> SIDE2-DAEMON, kept across reconnects.")
(declaim (type fixnum *model-generation*))
(defvar *model-generation* 0 "Bumped whenever the object model changes.")
(defvar *side2-event-hook* nil
  "Function designator called on the compositor thread as (KIND OBJECT) for
:agent-blocked, :agent-finished, :prompt-opened, :prompt-resolved and :link.")
(defvar *side2-pane-name-hook* nil
  "Optional function designator called on the compositor thread as
(TERMINAL OLD-NAME NEW-NAME) when a workspace snapshot changes a terminal's
protocol pane_name.")

(defun side2-endpoints () (copy-list *endpoints*))
(defun side2-model-generation () *model-generation*)
(defun side2-daemons ()
  "Return each interned daemon once, in first endpoint order.
A direct connection and one or more fleet aliases can share the same model."
  (let ((daemons nil))
    (dolist (endpoint *endpoints* (nreverse daemons))
      (let ((daemon (endpoint-daemon endpoint)))
        (when daemon (pushnew daemon daemons :test #'eq))))))

(defun side2-daemon-live-p (daemon)
  (let ((endpoint (side2-daemon-endpoint daemon)))
    (and endpoint (eq (endpoint-daemon endpoint) daemon)
         (eq (endpoint-state endpoint) :connected))))

(defun %touch () (setf *model-generation* (logand (1+ *model-generation*) most-positive-fixnum)))
(defun %signal (kind object)
  (when *side2-event-hook*
    (handler-case (funcall *side2-event-hook* kind object)
      (error (c) (format *error-output* "~&[generix.side2] event hook: ~A~%" c)))))

(defun %intern (daemon class id &rest initargs)
  "Return the one CLASS instance for ID on DAEMON, and whether it is new."
  (let* ((key (cons class id)) (table (%daemon-tables daemon))
         (found (gethash key table)))
    (if found
        (values found nil)
        (values (setf (gethash key table)
                      (apply #'make-instance class :daemon daemon :id id initargs))
                t))))
(defun %lookup (daemon class id)
  (let ((key (cons class id)))
    (declare (dynamic-extent key))
    (gethash key (%daemon-tables daemon))))
(defun %retain (daemon class keep)
  "Forget interned CLASS instances that are not in KEEP."
  (let ((table (%daemon-tables daemon)) (dead nil))
    (maphash (lambda (key object)
               (when (and (eq (car key) class) (not (member object keep))) (push key dead)))
             table)
    (dolist (key dead) (remhash key table))))

(defun %retain-where (daemon class test keep)
  "Forget interned CLASS instances that satisfy TEST and are not in KEEP.
Returns the forgotten instances."
  (let ((table (%daemon-tables daemon)) (dead nil))
    (maphash (lambda (key object)
               (when (and (eq (car key) class) (funcall test object) (not (member object keep)))
                 (push (cons key object) dead)))
             table)
    (dolist (entry dead) (remhash (car entry) table))
    (mapcar #'cdr dead)))

(defun side2-find-buffer (daemon buffer-id) (%lookup daemon 'side2-buffer buffer-id))
(defun side2-hunk-buffer (hunk) (side2-proposal-buffer (side2-hunk-proposal hunk)))
(defun side2-hunk-open-p (hunk) (eq (side2-hunk-status hunk) :open))
(defun side2-buffer-hunks (buffer)
  "Every pending hunk of BUFFER, in proposal order."
  (loop for proposal in (side2-buffer-proposals buffer) append (side2-proposal-hunks proposal)))
(defun side2-find-terminal (daemon session-id) (%lookup daemon 'side2-terminal session-id))
(defun side2-find-agent (daemon session-id) (%lookup daemon 'side2-agent session-id))
(defun side2-agent-terminal (agent)
  (side2-find-terminal (side2-object-daemon agent) (side2-object-id agent)))
(defun side2-terminal-agent (terminal)
  (side2-find-agent (side2-object-daemon terminal) (side2-object-id terminal)))
(defun side2-terminal-done-unread-p (terminal)
  "True after a live agent has been idle and unseen for a full minute."
  (and (side2-terminal-alive-p terminal) (eq :finished (%terminal-turn terminal))))

(defun side2-acknowledge-completion (terminal)
  "Consume a pending or unread completion when TERMINAL is viewed locally or remotely.
Return true if a confirmed unread badge was cleared."
  (let ((done (side2-terminal-done-unread-p terminal)))
    ;; An unknown status cancels the clock but can leave an unseen result.
    (when (member (%terminal-turn terminal) '(:pending :restored :finished))
      (setf (%terminal-turn terminal) nil
            (%terminal-idle-deadline terminal) nil))
    done))
(defun side2-prompt-agent (prompt)
  (side2-find-agent (side2-object-daemon prompt) (side2-prompt-session-id prompt)))
(defun side2-prompt-open-p (prompt) (member (side2-prompt-status prompt) '(:open :answering)))
(defun side2-prompt-effective-questions (prompt)
  "Return the non-empty ordered list of CL-SIDE2:SIDE2-PROMPT-QUESTION items for PROMPT,
synthesizing a single-question entry when QUESTIONS is NIL so UI code handles v1 and v2 identically."
  (or (side2-prompt-questions prompt)
      (setf (side2-prompt-questions prompt)
            (list (make-instance 'cl-side2:side2-prompt-question
                                 :id ""
                                 :header ""
                                 :text (or (side2-prompt-question prompt) "")
                                 :options (loop for opt in (side2-prompt-options prompt)
                                                collect (if (typep opt 'cl-side2:side2-prompt-option)
                                                            opt
                                                            (make-instance 'cl-side2:side2-prompt-option
                                                                           :label (if (stringp opt)
                                                                                      opt
                                                                                      (princ-to-string opt)))))
                                 :multi-select-p (side2-prompt-multi-select-p prompt)
                                 :allow-custom-p (side2-prompt-allow-custom-p prompt)
                                 :custom-placeholder (or (side2-prompt-custom-placeholder prompt) ""))))))
(defun side2-terminal-pane (terminal)
  "The first pane showing TERMINAL, if any tab does."
  (dolist (space (side2-daemon-spaces (side2-object-daemon terminal)))
    (dolist (tab (side2-space-tabs space))
      (dolist (pane (side2-tab-panes tab))
        (when (eq (side2-pane-terminal pane) terminal) (return-from side2-terminal-pane pane))))))

(defun side2-all-agents ()
  "Agent rows of every live daemon."
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon) append (copy-list (side2-daemon-agents daemon))))
(defun side2-open-prompts ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (remove-if-not #'side2-prompt-open-p (side2-daemon-prompts daemon))))

(defun side2-session-prompt (session)
  "First waiting prompt for this terminal or agent on its own live daemon."
  (let ((daemon (and session (side2-object-daemon session))))
    (when (and daemon (side2-daemon-live-p daemon))
      (dolist (prompt (side2-daemon-prompts daemon))
        (when (and (eq daemon (side2-object-daemon prompt))
                   (= (side2-object-id session) (side2-prompt-session-id prompt))
                   (side2-prompt-open-p prompt))
          (return prompt))))))

(defun side2-session-display-state (session)
  "A synchronous SIDE2 prompt blocks its session until resolved. Preserve the
harness activity underneath it. Inline questions have a separate indicator."
  (let* ((agent (typecase session
                  (side2-agent session)
                  (side2-terminal (side2-terminal-agent session))))
         (state (and agent (side2-agent-state agent))))
    (if (and (not (eq state :exited)) (side2-session-prompt session))
        :blocked
        state)))

(defun side2-agent-summary ()
  "Values: blocked, working, idle agents, open prompts, and the link state of the
first endpoint (:none without one). Unknown and exited sessions are not counted."
  (let ((blocked 0) (working 0) (idle 0))
    (dolist (agent (side2-all-agents))
      (case (side2-session-display-state agent)
        (:blocked (incf blocked)) (:working (incf working)) (:idle (incf idle))))
    (values blocked working idle (length (side2-open-prompts))
            (cond ((null *endpoints*) :none)
                  ((find :connected *endpoints* :key #'endpoint-state) :connected)
                  (t (endpoint-state (first *endpoints*)))))))

;;; ---------------------------------------------------------------------------
;;; 2b. UTF-8 geometry
;;; ---------------------------------------------------------------------------
;;;
;;; side2d addresses buffer text by byte offset. A view needs lines and
;;; character columns. These functions map between the two without decoding
;;; more than the line being asked about.

(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))

(declaim (inline %continuation-byte-p))
(defun %continuation-byte-p (byte) (= #x80 (logand #xC0 byte)))

(defun utf8-boundary-p (octets index)
  "True when INDEX does not fall inside a multi-byte character of OCTETS."
  (or (<= index 0) (>= index (length octets))
      (not (%continuation-byte-p (aref octets index)))))

(defun utf8-floor (octets index)
  "INDEX clamped to OCTETS and moved back to the start of its character."
  (let ((index (max 0 (min index (length octets)))))
    (loop until (utf8-boundary-p octets index) do (decf index))
    index))

(defun utf8-char-count (octets start end)
  "Characters that start in the bytes [START, END) of OCTETS."
  (loop for i from (max 0 start) below (min end (length octets))
        count (not (%continuation-byte-p (aref octets i)))))

(defun utf8-column-byte (octets start end column)
  "Byte offset of character COLUMN (0-based) in the bytes [START, END),
clamped to END."
  (let ((i start))
    (loop while (and (plusp column) (< i end))
          do (incf i)
             (loop while (and (< i end) (%continuation-byte-p (aref octets i))) do (incf i))
             (decf column))
    i))

(defun utf8-string (octets &optional (start 0) (end (length octets)))
  (sb-ext:octets-to-string octets :start start :end end
                                  :external-format (list :utf-8 :replacement (code-char #xFFFD))))

(defun utf8-line-starts (octets)
  "Byte offset at which each line of OCTETS starts. There is always a first line."
  (let ((starts (list 0)))
    (dotimes (i (length octets))
      (when (= 10 (aref octets i)) (push (1+ i) starts)))
    (coerce (nreverse starts) 'simple-vector)))

(defun %line-of-byte (starts byte)
  "Index of the last line that starts at or before BYTE."
  (let ((low 0) (high (1- (length starts))))
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (svref starts middle) byte) (setf low middle) (setf high (1- middle)))))
    low))

(defun side2-buffer-line-count (buffer)
  "Lines of BUFFER's loaded text. A final newline does not start another line."
  (let ((octets (side2-buffer-octets buffer)) (starts (side2-buffer-line-starts buffer)))
    (cond ((null octets) 0)
          ((and (> (length starts) 1)
                (= (svref starts (1- (length starts))) (length octets)))
           (1- (length starts)))
          (t (length starts)))))

(defun side2-buffer-line-bounds (buffer line)
  "Byte range of LINE (0-based) of BUFFER, without its line terminator."
  (let* ((octets (side2-buffer-octets buffer)) (starts (side2-buffer-line-starts buffer))
         (line (max 0 (min line (1- (length starts)))))
         (start (svref starts line))
         (end (if (< (1+ line) (length starts)) (1- (svref starts (1+ line))) (length octets))))
    (when (and (> end start) (= 13 (aref octets (1- end)))) (decf end))
    (values start end)))

(defun side2-buffer-line-string (buffer line)
  (multiple-value-bind (start end) (side2-buffer-line-bounds buffer line)
    (utf8-string (side2-buffer-octets buffer) start end)))

(defun side2-buffer-byte-line (buffer byte)
  "The 0-based line of BUFFER that holds byte offset BYTE."
  (%line-of-byte (side2-buffer-line-starts buffer) byte))

(defun side2-buffer-byte-position (buffer byte)
  "Line and character column, both 0-based, of byte offset BYTE in BUFFER."
  (let* ((octets (side2-buffer-octets buffer)) (starts (side2-buffer-line-starts buffer))
         (byte (utf8-floor octets byte))
         (line (%line-of-byte starts byte)))
    (values line (utf8-char-count octets (svref starts line) byte))))

(defun side2-buffer-position-byte (buffer line column)
  "Byte offset of character COLUMN on LINE (both 0-based), clamped to the line."
  (multiple-value-bind (start end) (side2-buffer-line-bounds buffer line)
    (utf8-column-byte (side2-buffer-octets buffer) start end column)))

(defun side2-buffer-string (buffer)
  "BUFFER's loaded text as a string, or NIL."
  (let ((octets (side2-buffer-octets buffer))) (and octets (utf8-string octets))))

(defun %hunk-fits-p (hunk octets)
  (let ((start (side2-hunk-start hunk)) (end (side2-hunk-end hunk)))
    (and octets (<= 0 start end (length octets))
         (utf8-boundary-p octets start) (utf8-boundary-p octets end))))

(defun %hunk-region (hunk octets starts)
  "The whole lines HUNK touches. Values: first line, and the byte range of
those lines with their terminators. Lines inserted between two lines touch none."
  (let* ((start (side2-hunk-start hunk)) (end (side2-hunk-end hunk))
         (replacement (side2-hunk-replacement hunk))
         (first (%line-of-byte starts start)))
    (if (and (= start end) (= start (svref starts first))
             (or (= start (length octets))
                 (and (plusp (length replacement))
                      (= 10 (aref replacement (1- (length replacement)))))))
        (values first start start)
        (let ((last (%line-of-byte starts (if (> end start) (1- end) start))))
          (values first (svref starts first)
                  (if (< (1+ last) (length starts)) (svref starts (1+ last)) (length octets)))))))

(defun %region-lines (octets mark-start mark-end)
  "Split OCTETS into lines. Each is (string from to): the character columns of
the bytes [MARK-START, MARK-END) that lie on that line."
  (let ((lines nil) (pos 0) (n (length octets)))
    (loop while (< pos n) do
      (let* ((newline (position 10 octets :start pos))
             (end (or newline n))
             (text-end (if (and (> end pos) (= 13 (aref octets (1- end)))) (1- end) end))
             (from (max pos (min mark-start text-end)))
             (to (max from (min mark-end text-end))))
        (push (list (utf8-string octets pos text-end)
                    (utf8-char-count octets pos from)
                    (utf8-char-count octets pos to))
              lines)
        (setf pos (if newline (1+ newline) n))))
    (nreverse lines)))

(defun side2-hunk-preview (hunk)
  "How HUNK changes its buffer, as whole lines: a plist of :FIRST-LINE (0-based),
:OLD and :NEW. Each line is (string from to), where the characters at columns
[from, to) are the ones the hunk replaces or inserts. NIL while the buffer's
text is not loaded or the hunk no longer fits it."
  (let* ((buffer (side2-hunk-buffer hunk)) (octets (side2-buffer-octets buffer)))
    (when (%hunk-fits-p hunk octets)
      (multiple-value-bind (first region-start region-end)
          (%hunk-region hunk octets (side2-buffer-line-starts buffer))
        (let* ((start (side2-hunk-start hunk)) (end (side2-hunk-end hunk))
               (replacement (side2-hunk-replacement hunk))
               (offset (- start region-start)))
          (list :first-line first
                :old (%region-lines (subseq octets region-start region-end)
                                    offset (- end region-start))
                :new (%region-lines (concatenate 'octet-vector
                                                 (subseq octets region-start start)
                                                 replacement
                                                 (subseq octets end region-end))
                                    offset (+ offset (length replacement)))))))))

(defun side2-hunk-patched-string (hunk)
  "The buffer's whole text with HUNK applied, and the character range the
replacement occupies in it. NIL when the hunk does not fit the loaded text."
  (let* ((buffer (side2-hunk-buffer hunk)) (octets (side2-buffer-octets buffer)))
    (when (%hunk-fits-p hunk octets)
      (let* ((start (side2-hunk-start hunk)) (replacement (side2-hunk-replacement hunk))
             (from (utf8-char-count octets 0 start)))
        (values (utf8-string (concatenate 'octet-vector (subseq octets 0 start) replacement
                                          (subseq octets (side2-hunk-end hunk))))
                from
                (+ from (utf8-char-count replacement 0 (length replacement))))))))

;;; ---------------------------------------------------------------------------
;;; 2c. Hooks
;;; ---------------------------------------------------------------------------
;;;
;;; Lisp functions the user registers for side2d's lifecycle events, in place
;;; of side2's own Lua hooks. They run on the compositor thread, after the
;;; object model has taken the event in. Every hook takes two arguments:
;;;
;;;   :on-agent-state-change  the SIDE2-AGENT and the state it had before
;;;   :on-prompt-open         the SIDE2-PROMPT and the agent asking, or NIL
;;;   :on-prompt-close        the SIDE2-PROMPT and its final status string
;;;   :on-proposal-arrived    the new SIDE2-PROPOSAL and its SIDE2-BUFFER
;;;   :on-space-change        the daemon's newly active SIDE2-SPACE and the
;;;                           Space that was active before, or NIL
;;;   :on-endpoint-state      the SIDE2-ENDPOINT and its previous link state
;;;
;;; Each hook runs behind a GENERIX.ISOLATION guard. A hook that signals is
;;; rolled back to the definition it replaced, or switched off if it has none,
;;; and the fault is kept on the hook for inspection: it never reaches side2d's
;;; event loop or the compositor. A guard cannot stop a hook that never returns.
;;; An event nobody hooked costs one vector read.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *hook-events*
    #(:on-agent-state-change :on-prompt-open :on-prompt-close :on-proposal-arrived
      :on-space-change :on-endpoint-state)))

(defun side2-hook-events () (coerce *hook-events* 'list))

(defclass side2-hook ()
  ((name :initarg :name :reader side2-hook-name)
   (event :initarg :event :accessor side2-hook-event)
   (fn :initarg :function :accessor side2-hook-function)
   (doc :initarg :documentation :initform nil :accessor side2-hook-documentation)
   (guard :initarg :guard :reader side2-hook-guard)
   (runs :initform 0 :accessor side2-hook-runs))
  (:documentation "One registered side2 hook. RUNS counts the events it was called for."))

(declaim (type simple-vector *hook-table*))
(defvar *hook-table* (make-array (length *hook-events*) :initial-element nil)
  "Per event of *HOOK-EVENTS*, its hooks in the order they were first registered.")
(defvar *hooks* nil "Every registered hook, oldest first.")

(defun %hook-noop (object detail) (declare (ignore object detail)) nil)

(defun %hook-index (event)
  (or (position event *hook-events*)
      (error "~S is not a side2 hook event. The events are ~{~S~^, ~}."
             event (side2-hook-events))))

(defun %rebuild-hook-table ()
  (let ((table (make-array (length *hook-events*) :initial-element nil)))
    (dolist (hook (reverse *hooks*))
      (push hook (svref table (%hook-index (side2-hook-event hook)))))
    (setf *hook-table* table)))

(defun find-side2-hook (name) (find name *hooks* :key #'side2-hook-name))

(defun list-side2-hooks (&optional event)
  "The registered hooks, oldest first; those of EVENT when it is given."
  (if event
      (copy-list (svref *hook-table* (%hook-index event)))
      (copy-list *hooks*)))

(defun register-side2-hook (name event function &optional documentation)
  "Register FUNCTION, a function of two arguments or the name of one, as the
hook NAME for EVENT. Registering a name again replaces its function and keeps
its place. Returns the SIDE2-HOOK."
  (check-type name (and symbol (not null)))
  (check-type function (or symbol function))
  (%hook-index event)
  (let ((hook (find-side2-hook name)))
    (cond (hook
           (setf (side2-hook-event hook) event
                 (side2-hook-function hook) function
                 (side2-hook-documentation hook) documentation)
           (generix.isolation:update-guarded-hook (side2-hook-guard hook) function))
          (t
           (let ((guard (generix.isolation:make-guarded-hook name '%hook-noop)))
             (generix.isolation:update-guarded-hook guard function)
             (setf hook (make-instance 'side2-hook :name name :event event :function function
                                                   :documentation documentation :guard guard)
                   *hooks* (append *hooks* (list hook))))))
    (%rebuild-hook-table)
    (%touch)
    hook))

(defmacro define-side2-hook (name (event object detail) &body body)
  "Define, or redefine, the side2 hook NAME. BODY runs on the compositor thread
each time EVENT happens, with OBJECT and DETAIL bound as the table in section
2c lists them. A leading string is the hook's documentation.

  (define-side2-hook announce-blocked (:on-agent-state-change agent previous)
    \"Say when an agent starts waiting.\"
    (when (eq (side2-agent-state agent) :blocked)
      (format t \"~A is waiting (was ~A)~%\" (side2-agent-name agent) previous)))"
  (let* ((documented (and (stringp (first body)) (rest body)))
         (forms (if documented (rest body) body)))
    `(register-side2-hook ',name ,event
                          (lambda (,object ,detail)
                            (declare (ignorable ,object ,detail))
                            ,@forms)
                          ,(and documented (first body)))))

(defun remove-side2-hook (name)
  "Unregister the hook NAME. Returns true when there was one."
  (let ((hook (find-side2-hook name)))
    (when hook
      (setf *hooks* (remove hook *hooks*))
      (%rebuild-hook-table)
      (%touch)
      t)))

(defun side2-hook-fault-count (hook)
  (generix.isolation:guarded-hook-fault-count (side2-hook-guard hook)))
(defun side2-hook-tripped-p (hook)
  "True once the hook has signalled: it now runs the definition it replaced, or nothing."
  (generix.isolation:guarded-hook-tripped-p (side2-hook-guard hook)))
(defun side2-hook-last-error (hook)
  "The text of the last condition the hook signalled, or NIL."
  (let ((message (generix.isolation:guarded-hook-last-condition-message (side2-hook-guard hook))))
    (and (plusp (length message)) message)))

(defun reset-side2-hook (name)
  "Put the hook NAME's own function back in service after a fault. Returns the hook."
  (let ((hook (find-side2-hook name)))
    (when hook
      (generix.isolation:update-guarded-hook (side2-hook-guard hook) (side2-hook-function hook))
      (%touch)
      hook)))

(defun %switch-hook-off (hook condition)
  "The definition a faulted hook was rolled back to has failed as well."
  (let ((guard (side2-hook-guard hook)))
    (setf (generix.isolation:guarded-hook-active-fn guard) '%hook-noop
          (generix.isolation:guarded-hook-last-good-fn guard) '%hook-noop
          (generix.isolation:guarded-hook-tripped-p guard) t
          (generix.isolation:guarded-hook-last-condition-message guard)
          (or (ignore-errors (princ-to-string condition)) "unprintable condition"))
    (incf (generix.isolation:guarded-hook-fault-count guard))))

(defun %run-hooks (hooks object detail)
  (dolist (hook hooks)
    (incf (side2-hook-runs hook))
    (handler-case
        (generix.isolation:invoke-guarded-hook-2 (side2-hook-guard hook) object detail)
      (serious-condition (condition) (%switch-hook-off hook condition)))))

(defmacro %fire (event object detail)
  "Run EVENT's hooks. With none registered this reads one vector element."
  (let ((index (or (position event *hook-events*) (error "No side2 hook event ~S." event))))
    `(let ((hooks (svref *hook-table* ,index)))
       (when hooks (%run-hooks hooks ,object ,detail)))))

;;; State of sections 5d and 5e that the event code below reads.
(defvar *forwarded-endpoints* nil
  "Forwarded endpoints whose tunnel Generix runs, for SIDE2-POLL's upkeep.")
(defvar *remote-hosts* nil
  "Every remote host added in this session, connected or not, oldest first.
Kept in memory only.")
(defvar *side2-sync-activities-p* nil
  "When true, the active side2 Space and the active Generix Activity follow each
other (section 5e). Off unless the user turns it on.")
(defvar *side2-sync-endpoint* nil
  "The endpoint whose Spaces are paired with Activities, or NIL for the first
connected one.")
(defvar *activity-sync-origin* nil
  ":SIDE2 while an Activity is being switched because a Space changed, :GENERIX
while a Space is being selected because the Activity changed.")

(defvar *last-activity* nil "The active Activity as SIDE2-POLL last saw it, or NIL.")
(defvar *pending-space-selects* 0 "SpaceSelect requests of section 5e awaiting their reply.")
(defvar *requested-space-id* 0 "The Space the newest of those requests asked for.")

(defparameter *highlight-kinds*
  #(:keyword :type :function :string :comment :number :operator :property :constant))
(defun %bump (buffer)
  (setf (side2-buffer-stamp buffer)
        (logand (1+ (side2-buffer-stamp buffer)) most-positive-fixnum)))

(defun %set-buffer-text (buffer octets)
  (setf (side2-buffer-octets buffer) octets
        (side2-buffer-line-starts buffer) (and octets (utf8-line-starts octets))))

(defun %prune-review (daemon)
  "Forget proposals, hunks, diagnostics and annotations of buffers that are gone."
  (flet ((orphan (reader)
           (lambda (object) (not (member (funcall reader object) (side2-daemon-buffers daemon))))))
    (%retain-where daemon 'side2-proposal (orphan #'side2-proposal-buffer) nil)
    (%retain-where daemon 'side2-hunk (orphan #'side2-hunk-buffer) nil)
    (%retain-where daemon 'side2-diagnostic (orphan #'side2-diagnostic-buffer) nil)
    (%retain-where daemon 'side2-annotation (orphan #'side2-annotation-buffer) nil)))

(defun %apply-buffers (daemon event)
  (setf (side2-daemon-buffers daemon)
        (loop for item in (getf event :items)
              for buffer = (%intern daemon 'side2-buffer (getf item :id))
              do (setf (side2-buffer-path buffer) (getf item :path)
                       (side2-buffer-dirty-p buffer) (getf item :dirty))
                 ;; Loaded text carries its own revision: a listing must not
                 ;; move it past edits that are still on their way.
                 (unless (side2-buffer-octets buffer)
                   (setf (side2-buffer-revision buffer) (getf item :revision)))
              collect buffer))
  (%retain daemon 'side2-buffer (side2-daemon-buffers daemon))
  (%prune-review daemon))

(defun %buffer-for-event (daemon id)
  "Intern a buffer even if its snapshot precedes the next listing."
  (multiple-value-bind (buffer new) (%intern daemon 'side2-buffer id)
    (when new
      (setf (side2-daemon-buffers daemon) (append (side2-daemon-buffers daemon) (list buffer))))
    buffer))

(defun %apply-buffer-text (daemon event)
  (let* ((id (getf event :id))
         (buffer (if (getf event :missing)
                     (%lookup daemon 'side2-buffer id)
                     (%buffer-for-event daemon id))))
    (when buffer
      (cond ((getf event :missing)
             (%set-buffer-text buffer nil)
             (setf (side2-buffer-text-state buffer) :missing
                   (side2-buffer-highlights buffer) nil))
            (t
             (when (plusp (length (getf event :path)))
               (setf (side2-buffer-path buffer) (getf event :path)))
             (setf (side2-buffer-revision buffer) (getf event :revision)
                   (side2-buffer-dirty-p buffer) (getf event :dirty))
             ;; Text is kept only for a watched buffer: nothing would keep an
             ;; unwatched copy current.
             (when (side2-buffer-watched-p buffer)
               (cond ((getf event :truncated)
                      (%set-buffer-text buffer nil)
                      (setf (side2-buffer-text-state buffer) :too-large))
                     (t
                      (%set-buffer-text buffer (getf event :text))
                      (setf (side2-buffer-text-state buffer) :ready)))
               (unless (eql (side2-buffer-highlight-revision buffer)
                            (side2-buffer-revision buffer))
                 (setf (side2-buffer-highlights buffer) nil)))))
      (%bump buffer))))

(defun %apply-highlights (daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
    ;; Spans for a revision we have moved past would colour the wrong bytes.
    (when (and buffer (side2-buffer-octets buffer)
               (= (getf event :revision) (side2-buffer-revision buffer)))
      (setf (side2-buffer-highlights buffer) (getf event :spans)
            (side2-buffer-highlight-revision buffer) (getf event :revision))
      (%bump buffer))))

(defun %apply-proposals (daemon event)
  (let ((buffer (%buffer-for-event daemon (getf event :id))) (hunks nil) (arrived nil))
    (setf (side2-buffer-proposals buffer)
          (loop for item in (getf event :items)
                for proposal = (multiple-value-bind (proposal new)
                                   (%intern daemon 'side2-proposal (getf item :proposal-id)
                                            :buffer buffer)
                                 (when new (push proposal arrived))
                                 proposal)
                do (setf (side2-proposal-label proposal) (getf item :label)
                         (side2-proposal-hunks proposal)
                         (loop for entry in (getf item :hunks)
                               for hunk = (%intern daemon 'side2-hunk
                                                   (cons (getf item :proposal-id)
                                                         (getf entry :index))
                                                   :proposal proposal :index (getf entry :index))
                               do (setf (side2-hunk-start hunk) (getf entry :start)
                                        (side2-hunk-end hunk) (getf entry :end)
                                        (side2-hunk-replacement hunk) (getf entry :replacement))
                                  (push hunk hunks)
                               collect hunk))
                collect proposal))
    (%retain-where daemon 'side2-proposal
                   (lambda (proposal) (eq buffer (side2-proposal-buffer proposal)))
                   (side2-buffer-proposals buffer))
    ;; A hunk that left the listing was resolved, by us or by someone else.
    (dolist (hunk (%retain-where daemon 'side2-hunk
                                 (lambda (hunk) (eq buffer (side2-hunk-buffer hunk))) hunks))
      (setf (side2-hunk-status hunk)
            (case (side2-hunk-status hunk)
              (:accepting :accepted) (:rejecting :rejected) (:open :gone)
              (t (side2-hunk-status hunk)))))
    (%bump buffer)
    (dolist (proposal (nreverse arrived)) (%fire :on-proposal-arrived proposal buffer))))

(defun %apply-diagnostics (daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
    (when buffer
      (setf (side2-buffer-diagnostics buffer)
            (loop for item in (getf event :items)
                  for diagnostic = (%intern daemon 'side2-diagnostic
                                            (list (getf event :id) (getf item :line)
                                                  (getf item :column) (getf item :end-line)
                                                  (getf item :end-column) (getf item :severity)
                                                  (getf item :message))
                                            :buffer buffer)
                  do (setf (side2-diagnostic-line diagnostic) (getf item :line)
                           (side2-diagnostic-column diagnostic) (getf item :column)
                           (side2-diagnostic-end-line diagnostic) (getf item :end-line)
                           (side2-diagnostic-end-column diagnostic) (getf item :end-column)
                           (side2-diagnostic-severity diagnostic) (getf item :severity)
                           (side2-diagnostic-message diagnostic) (getf item :message))
                  collect diagnostic))
      (%retain-where daemon 'side2-diagnostic
                     (lambda (diagnostic) (eq buffer (side2-diagnostic-buffer diagnostic)))
                     (side2-buffer-diagnostics buffer))
      (%bump buffer))))

(defun %apply-annotations (daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
    (when buffer
      (setf (side2-buffer-annotations buffer)
            (sort (loop for item in (getf event :items)
                        for annotation = (%intern daemon 'side2-annotation
                                                  (cons (getf event :id) (getf item :line))
                                                  :buffer buffer :line (getf item :line))
                        do (setf (side2-annotation-text annotation) (getf item :text))
                        collect annotation)
                  #'< :key #'side2-annotation-line))
      (%retain-where daemon 'side2-annotation
                     (lambda (annotation) (eq buffer (side2-annotation-buffer annotation)))
                     (side2-buffer-annotations buffer))
      (%bump buffer))))

(defun %ensure-terminal (daemon session-id)
  (multiple-value-bind (terminal new) (%intern daemon 'side2-terminal session-id)
    (when new
      (setf (side2-daemon-terminals daemon)
            (append (side2-daemon-terminals daemon) (list terminal))))
    terminal))

(defun side2-find-space (daemon space-id) (%lookup daemon 'side2-space space-id))
(defun side2-find-tab (daemon tab-id) (%lookup daemon 'side2-tab tab-id))
(defun side2-daemon-active-space (daemon)
  (side2-find-space daemon (side2-daemon-active-space-id daemon)))
(defun side2-space-active-tab (space)
  (find (side2-space-active-tab-id space) (side2-space-tabs space) :key #'side2-object-id))
(defun side2-tab-node (tab index)
  "The flat SIDE2-PANE shell at INDEX of TAB, or NIL."
  (let ((nodes (side2-tab-nodes tab)))
    (and (< -1 index (length nodes)) (svref nodes index))))
(defun side2-tab-shells (tab)
  "Flat ordered list of shells (SIDE2-PANE entries) in TAB."
  (side2-tab-panes tab))
(defun side2-tab-active-pane (tab)
  "Active shell (SIDE2-PANE) of TAB, falling back to its first shell."
  (let ((node (side2-tab-node tab (side2-tab-active-leaf tab))))
    (if (typep node 'side2-pane) node (first (side2-tab-panes tab)))))
(defun side2-tab-active-shell (tab)
  "Active shell (SIDE2-PANE) of TAB (alias for SIDE2-TAB-ACTIVE-PANE)."
  (side2-tab-active-pane tab))
(defun side2-tab-active-session-id (tab)
  "Session ID of TAB's active shell terminal, or NIL if it has no terminal."
  (let* ((pane (side2-tab-active-pane tab))
         (term (and pane (side2-pane-terminal pane))))
    (and term (side2-object-id term))))
(defun side2-tab-editable-p (tab)
  "True when TAB holds a non-empty flat shell list that can be updated."
  (and (side2-tab-tree-p tab) (plusp (length (side2-tab-nodes tab)))))

(defvar *side2-auto-bind-fleet-peers-p* t
  "When T, automatically open a FleetBind endpoint for each Connected FleetMesh
peer reported by a primary side2d, preferring FleetMesh over legacy SSH tunnels.")

(defun %find-fleet-endpoint (parent peer-id)
  (find-if (lambda (ep)
             (and (typep ep 'side2-fleet-endpoint)
                  (eq (endpoint-fleet-parent ep) parent)
                  (string= peer-id (endpoint-fleet-peer-id ep))))
           (union *endpoints* *remote-hosts*)))

(defun %retire-shadowed-ssh-tunnel (peer)
  "If a legacy client-side SSH tunnel matches PEER's id/label/ssh, stop it so
daemon-owned FleetMesh owns the remote host cleanly with zero duplicate tunnels."
  (let* ((pid (fleet-peer-id peer))
         (lbl (fleet-peer-label peer))
         (ssh (fleet-peer-ssh peer))
         (matches (remove-if-not
                   (lambda (ep)
                     (and (typep ep 'side2-forwarded-endpoint)
                          (or (string= (endpoint-name ep) pid)
                              (and (plusp (length lbl)) (string= (endpoint-name ep) lbl))
                              (and (plusp (length ssh)) (string= (endpoint-ssh-host ep) ssh)))))
                   (union *endpoints* *remote-hosts*))))
    (dolist (ep matches)
      (when (member ep *endpoints*) (side2-disconnect ep))
      (%stop-tunnel ep)
      (setf *remote-hosts* (remove ep *remote-hosts*)))))

(defun side2-connect-fleet-peer (parent peer &key (backoff-min-ms 250) (backoff-max-ms 5000))
  "Open (or return) a SIDE2-FLEET-ENDPOINT bound through PARENT's side2d to PEER
via targeted WebSocket requests. A self alias reuses the parent connection."
  (let* ((info (if (typep peer 'side2-fleet-peer) peer
                   (and parent (find (string peer) (endpoint-fleet-peers parent)
                                     :key #'fleet-peer-id :test #'string=))))
         (id (and info (fleet-peer-daemon-id info)))
         (daemon (and parent (endpoint-daemon parent))))
    (when (and daemon (integerp id) (plusp id) (= id (side2-daemon-id daemon)))
      (return-from side2-connect-fleet-peer parent)))
  (let* ((peer-id (if (typep peer 'side2-fleet-peer) (fleet-peer-id peer) (string peer)))
         (label (if (and (typep peer 'side2-fleet-peer) (plusp (length (fleet-peer-label peer))))
                    (fleet-peer-label peer)
                    peer-id))
         (existing (%find-fleet-endpoint parent peer-id)))
    (when (typep peer 'side2-fleet-peer)
      (%retire-shadowed-ssh-tunnel peer))
    (if existing
        (let ((recovered (and (typep peer 'side2-fleet-peer)
                              (eq (fleet-peer-state peer) :connected)
                              (not (eq (endpoint-fleet-peer-state existing) :connected)))))
          (when (typep peer 'side2-fleet-peer)
            (setf (endpoint-fleet-ssh existing) (fleet-peer-ssh peer)
                  (endpoint-fleet-peer-state existing) (fleet-peer-state peer)
                  (endpoint-fleet-peer-error existing) (fleet-peer-error peer)
                  (endpoint-fleet-transport existing) (fleet-peer-transport peer)
                  (endpoint-fleet-peer-rtt-ms existing) (fleet-peer-rtt-ms peer)))
          ;; The hub can outlive the remote subscriptions. A client that is
          ;; already reconnecting will rebuild them on its own welcome.
          (cond ((not (cl-endpoint-client existing))
                 (side2-connect :endpoint existing :backoff-min-ms backoff-min-ms
                                                 :backoff-max-ms backoff-max-ms))
                ((and recovered (not (eq (endpoint-state existing) :connecting)))
                 (%restart-endpoint existing)))
          existing)
        (let ((ep (make-instance 'side2-fleet-endpoint
                                 :name label
                                 :socket-path (endpoint-socket-path parent)
                                 :peer-id peer-id
                                 :parent parent
                                 :ssh (if (typep peer 'side2-fleet-peer) (fleet-peer-ssh peer) "")
                                 :peer-state (if (typep peer 'side2-fleet-peer)
                                                 (fleet-peer-state peer)
                                                 :connecting)
                                 :peer-error (if (typep peer 'side2-fleet-peer) (fleet-peer-error peer) "")
                                 :transport (if (typep peer 'side2-fleet-peer) (fleet-peer-transport peer) "")
                                 :peer-rtt-ms (if (typep peer 'side2-fleet-peer) (fleet-peer-rtt-ms peer) 0))))
          (unless (member ep *remote-hosts*)
            (setf *remote-hosts* (append *remote-hosts* (list ep))))
          (side2-connect :endpoint ep :backoff-min-ms backoff-min-ms
                                      :backoff-max-ms backoff-max-ms)
          ep))))

(defun %fleet-self-route-p (parent daemon-id)
  "Match the hub by daemon identity, independent of peer names and addresses."
  (let ((hub (and parent (endpoint-daemon parent))))
    (and hub (eql daemon-id (side2-daemon-id hub)) (plusp daemon-id))))

(defun %sync-fleet-peer-endpoints (endpoint)
  "Keep SIDE2-FLEET-ENDPOINT children synchronized with ENDPOINT-FLEET-PEERS."
  (when (and *side2-auto-bind-fleet-peers-p*
             (not (typep endpoint 'side2-fleet-endpoint))
             (side2-fleet-mesh-available-p))
    ;; Keep the complete list for fleet administration. Connecting back
    ;; to the hub would duplicate events and redirect its interned daemon
    ;; (including terminal subscriptions) away from the direct socket.
    (let ((peers (remove-if (lambda (peer)
                              (%fleet-self-route-p endpoint (fleet-peer-daemon-id peer)))
                            (endpoint-fleet-peers endpoint))))
      (dolist (peer peers)
        (let ((ep (%find-fleet-endpoint endpoint (fleet-peer-id peer))))
          (cond
            ((eq (fleet-peer-state peer) :connected)
             (side2-connect-fleet-peer endpoint peer))
            (ep
             (setf (endpoint-fleet-ssh ep) (fleet-peer-ssh peer)
                   (endpoint-fleet-peer-state ep) (fleet-peer-state peer)
                   (endpoint-fleet-peer-error ep) (fleet-peer-error peer)
                   (endpoint-fleet-transport ep) (fleet-peer-transport peer)
                   (endpoint-fleet-peer-rtt-ms ep) (fleet-peer-rtt-ms peer))))))
      ;; Disconnect and drop any fleet endpoints whose peer was removed from the mesh.
      (let ((live-ids (mapcar #'fleet-peer-id peers)))
        (dolist (ep (copy-list (union *endpoints* *remote-hosts*)))
          (when (and (typep ep 'side2-fleet-endpoint)
                     (eq (endpoint-fleet-parent ep) endpoint)
                     (not (member (endpoint-fleet-peer-id ep) live-ids :test #'string=)))
            (when (member ep *endpoints*) (side2-disconnect ep))
            (setf *remote-hosts* (remove ep *remote-hosts*))))))))

(defun %same-fleet-peer-p (peer item)
  (and (equal (fleet-peer-id peer) (getf item :id))
       (equal (fleet-peer-label peer) (getf item :label))
       (equal (fleet-peer-ssh peer) (getf item :ssh))
       (eq (fleet-peer-state peer) (getf item :state))
       (equal (fleet-peer-error peer) (getf item :error))
       (equal (fleet-peer-active-target peer) (getf item :active-target))
       (equal (fleet-peer-transport peer) (getf item :transport))
       (eql (fleet-peer-rtt-ms peer) (getf item :rtt-ms))
       (eql (fleet-peer-daemon-id peer) (getf item :daemon-id))
       (eql (fleet-peer-protocol-version peer) (getf item :protocol-version))
       (eql (fleet-peer-capabilities peer) (getf item :capabilities))))

(defun %apply-fleet-peers (endpoint event)
  "Project a fleet reply, returning NIL for an unchanged full list."
  (let* ((items (getf event :peers))
         (full (getf event :full))
         (existing (endpoint-fleet-peers endpoint)))
    (when (and full (= (length items) (length existing))
               (every #'%same-fleet-peer-p existing items))
      ;; An explicit refresh can still need to restore a closed child or
      ;; retire a redundant tunnel even if the hub's snapshot is identical.
      (%sync-fleet-peer-endpoints endpoint)
      (return-from %apply-fleet-peers nil))
    (flet ((upsert-one (item)
             (let* ((id (getf item :id))
                    (peer (or (find id existing :key #'fleet-peer-id :test #'string=)
                              (make-instance 'side2-fleet-peer :id id))))
               (setf (fleet-peer-label peer) (getf item :label)
                     (fleet-peer-ssh peer) (getf item :ssh)
                     (fleet-peer-state peer) (getf item :state)
                     (fleet-peer-error peer) (getf item :error)
                     (fleet-peer-active-target peer) (getf item :active-target)
                     (fleet-peer-transport peer) (getf item :transport)
                     (fleet-peer-rtt-ms peer) (getf item :rtt-ms)
                     (fleet-peer-daemon-id peer) (getf item :daemon-id)
                     (fleet-peer-protocol-version peer) (getf item :protocol-version)
                     (fleet-peer-capabilities peer) (getf item :capabilities))
               peer)))
      (if full
          (setf (endpoint-fleet-peers endpoint) (mapcar #'upsert-one items))
          (dolist (item items)
            (let* ((id (getf item :id))
                   (state (getf item :state))
                   (err (or (getf item :error) "")))
              (if (and (eq state :disconnected) (string-equal err "removed"))
                  (setf existing (remove id existing :key #'fleet-peer-id :test #'string=)
                        (endpoint-fleet-peers endpoint) existing)
                  (let ((peer (upsert-one item)))
                    (unless (member peer existing)
                      (setf existing (append existing (list peer))
                            (endpoint-fleet-peers endpoint) existing))))))))
    (%sync-fleet-peer-endpoints endpoint)
    t))

(defun side2-poll ()
  "Drive nonblocking cl-side2 clients on the compositor thread."
  (let ((changed (%poll-cl-side2-endpoints)))
    (when *forwarded-endpoints*
      (when (%tunnel-upkeep) (setf changed t)))
    (if *side2-sync-activities-p*
        (%watch-activity)
        (setf *last-activity* nil *pending-space-selects* 0))
    changed))


(defun side2-connect (&key socket-path (name "local") endpoint (backoff-min-ms 250)
                        (backoff-max-ms 5000) probe backend transport (protocol :v2)
                        (binary-frames-p t))
  "Connect via cl-side2. An explicit SOCKET-PATH must speak WebSocket v2."
  (declare (ignore probe))
  (unless (and (member backend '(nil :cl-side2)) (eq protocol :v2) binary-frames-p)
    (error "Workbench requires cl-side2 with WebSocket v2 binary frames."))
  (%connect-cl-side2-endpoint socket-path name endpoint transport backoff-min-ms backoff-max-ms))

(defun side2-disconnect (endpoint)
  "Close ENDPOINT's connection and forget it. Its objects stay inspectable. A
tunnel Generix runs for it is stopped. Any FleetMesh child endpoints bound
through ENDPOINT are also closed."
  (when (typep endpoint 'side2-forwarded-endpoint) (%stop-tunnel endpoint))
  (unless (typep endpoint 'side2-fleet-endpoint)
    (dolist (child (copy-list (union *endpoints* *remote-hosts*)))
      (when (and (typep child 'side2-fleet-endpoint)
                 (eq (endpoint-fleet-parent child) endpoint))
        (when (member child *endpoints*) (side2-disconnect child))
        (setf *remote-hosts* (remove child *remote-hosts*)))))
  (%disconnect-cl-side2-endpoint endpoint))

(defun side2-disconnect-all () (mapc #'side2-disconnect (side2-endpoints)) nil)

(defun endpoint-counters (endpoint)
  "Report connection attempts and protocol faults for ENDPOINT."
  (list :connect-attempts (endpoint-attempt endpoint) :decode-faults (endpoint-decode-faults endpoint)))

(defun side2-send-prompt-answer-v2 (prompt &key option-index selected-indices custom-text
                                             answers cancel continuation)
  "Answer PROMPT using Prompt V2 fields (:OPTION-INDEX, :SELECTED-INDICES, :CUSTOM-TEXT,
:ANSWERS, or :CANCEL). Updates status to :ANSWERING, notifies the model, and invokes
CONTINUATION with a :PROMPT-RESULT or :ERROR event."
  (%cl-send-prompt-answer-v2 prompt
                             :option-index option-index
                             :selected-indices selected-indices
                             :custom-text custom-text
                             :answers answers
                             :cancel cancel
                             :continuation continuation))

(defun side2-send-prompt-answer (prompt option-index &optional continuation)
  "Answer PROMPT by option index, cancel with -1, or pass a Prompt V2 answer plist
(such as (:selected-indices (0 2) :custom-text \"...\") or (:answers (...)))."
  (if (and (consp option-index) (keywordp (car option-index)))
      (apply #'side2-send-prompt-answer-v2 prompt
             (if continuation
                 (append option-index (list :continuation continuation))
                 option-index))
      (%cl-send-prompt-answer prompt option-index continuation)))

(defun side2-unwatch-buffer (buffer)
  "Stop following BUFFER and drop what was held for it. Its proposals stay."
  (when (side2-buffer-watched-p buffer)
    (%set-buffer-text buffer nil)
    (setf (side2-buffer-watched-p buffer) nil
          (side2-buffer-text-state buffer) nil
          (side2-buffer-highlights buffer) nil
          (side2-buffer-diagnostics buffer) nil
          (side2-buffer-annotations buffer) nil)
    (%bump buffer)
    (%touch))
  buffer)

(defun side2-send-to-agent (agent text &optional continuation)
  "Paste TEXT into the input of AGENT's terminal, the way a paste in the side2
window would. It does not press Enter: the agent's user submits it. Returns
true when the request was queued, else NIL and the reason."
  (let* ((text (remove (code-char 0) (if (stringp text) text (princ-to-string text))))
         (terminal (side2-agent-terminal agent)))
    (cond ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
           (values nil "there is nothing to send"))
          ((> (length text) 65536) (values nil "the message is too long"))
          ((or (eq (side2-agent-state agent) :exited)
               (and terminal (not (side2-terminal-alive-p terminal))))
           (values nil "that terminal has exited"))
          (terminal (side2-paste-to-terminal terminal text continuation))
          (t (values nil "No terminal for this agent")))))

(defvar *terminal-scratch* nil "Foreign scratch for terminal queries. Compositor thread only.")
(defconstant +terminal-scratch-size+ 4096)
(defun %terminal-scratch ()
  (or *terminal-scratch*
      (setf *terminal-scratch*
            (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8)
                                                     +terminal-scratch-size+)))))

(defparameter *terminal-states* #(nil :attaching :live :missing :stale))

(defvar *side2-hidpi-view-scratch* nil
  "Pre-allocated 160-byte off-heap gx_term_view scratch for HiDPI side2 terminal painting (0 B/frame).")

(defun %side2-hidpi-view-sap ()
  (or *side2-hidpi-view-scratch*
      (setf *side2-hidpi-view-scratch*
            (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8) 160)))))

(defun %scratch-string (length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))) (sap (%terminal-scratch)))
    (dotimes (i length) (setf (aref octets i) (sb-sys:sap-ref-8 sap i)))
    (utf8-string octets)))

;;; Keys go to side2d as key events, not bytes: its encoder knows whether the
;;; program in the terminal asked for application cursor keys or the kitty
;;; keyboard protocol. The codes are Ghostty's, pinned by the side2 tree.
(defun ghostty-key (keysym)
  "The Ghostty key code for an XKB KEYSYM, or 0 when it has none."
  (cond ((<= #x61 keysym #x7a) (+ 20 (- keysym #x61)))
        ((<= #x41 keysym #x5a) (+ 20 (- keysym #x41)))
        ((<= #x30 keysym #x39) (+ 6 (- keysym #x30)))
        ((<= #xffbe keysym #xffc9) (+ 121 (- keysym #xffbe)))  ; F1 .. F12
        ((<= #xffb0 keysym #xffb9) (+ 80 (- keysym #xffb0)))   ; keypad digits
        (t (case keysym
             (#x20 63) (#xff0d 58) (#xff8d 97) (#xff08 53) ((#xff09 #xfe20) 64) (#xff1b 120)
             (#xffff 68) (#xff63 72) (#xff50 71) (#xff57 69) (#xff55 74) (#xff56 73)
             (#xff51 76) (#xff52 78) (#xff53 77) (#xff54 75)
             (#x60 1) (#x5c 2) (#x5b 3) (#x5d 4) (#x2c 5) (#x3d 16)
             (#x2d 46) (#x2e 47) (#x27 48) (#x3b 49) (#x2f 50)
             (t 0)))))

(defun keysym-text (keysym)
  "The character KEYSYM types, as a string; empty for a key that types none."
  (let ((char (generix.hal:keysym-character keysym)))
    (if char (string char) "")))

(defun ghostty-mods (mods)
  "Generix modifier bits (1 shift, 4 ctrl, 8 alt, #x40 super) as Ghostty's."
  (logior (if (logbitp 0 mods) 1 0) (if (logbitp 2 mods) 2 0)
          (if (logbitp 3 mods) 4 0) (if (logbitp 6 mods) 8 0)))


(defun side2-terminals-available-p ()
  "Whether Workbench can display the daemon's terminal frames."
  (side2-grid-cabi-available-p))
(defun side2-terminal-serial ()
  "Global frame counter for the terminal grid."
  (if *grid-serial-sap* (sb-sys:sap-ref-32 *grid-serial-sap* 0) 0))
(defun side2-attach-terminal (terminal)
  "Observe TERMINAL without resizing it." (%cl-attach-terminal terminal))
(defun side2-detach-terminal (terminal)
  "Release the terminal subscription and grid." (%cl-detach-terminal terminal))
(defun side2-send-terminal-key (terminal keysym mods &key repeat)
  "Queue a physical key event through cl-side2." (%cl-send-terminal-key terminal keysym mods repeat))
(defun side2-send-terminal-text (terminal text)
  "Queue literal text for TERMINAL." (%cl-send-terminal-text terminal text))
(defun side2-paste-to-terminal (terminal text &optional continuation)
  "Paste TEXT and notify CONTINUATION when the daemon responds."
  (%cl-paste-to-terminal terminal (remove (code-char 0) text) continuation))
(defun side2-claim-terminal-size (terminal columns rows &key (cell-width 0) (cell-height 0) continuation)
  "Explicitly resize the attached terminal."
  (%cl-claim-terminal-size terminal columns rows continuation cell-width cell-height))
(defun side2-scroll-terminal (terminal how &optional (amount 1))
  "Read missing scrollback and move the viewport."
  (%cl-scroll-terminal terminal how amount))
(defun side2-terminal-info (terminal)
  "Return the attached terminal's grid metadata."
  (let ((grid (%cl-terminal-grid terminal))) (when grid (side2-grid-info grid))))
(defun side2-terminal-geometry (terminal)
  "Return columns, rows, state, offset and history length."
  (%cl-terminal-geometry terminal))
(defun side2-terminal-frames (terminal)
  "Count frames received by this grid." (%cl-terminal-frames terminal))
(defun side2-paint-terminal (terminal pixels width height view full rectangle &optional (view-id 0))
  "Render the terminal into a BGRA canvas, tracking damage for VIEW-ID."
  (%cl-paint-terminal terminal pixels width height view full rectangle view-id))
(defun side2-terminal-row-text (terminal row)
  "Read one visible row of the grid."
  (let ((grid (%cl-terminal-grid terminal))) (when grid (side2-grid-read-text grid row))))
(defun side2-terminal-cell (terminal row column)
  "Read the character, colors and attributes at ROW and COLUMN."
  (let ((grid (%cl-terminal-grid terminal))) (when grid (side2-grid-read-cell grid row column))))
(defun side2-terminal-error (terminal)
  "Last input or attachment error for TERMINAL."
  (let ((ep (side2-daemon-endpoint (side2-object-daemon terminal))))
    (gethash (side2-object-id terminal) (terminal-errors ep) "")))

(defstruct (layout-node (:conc-name layout-node-))
  (split-p nil) (vertical-p nil) (ratio 500 :type fixnum)
  (first 0 :type fixnum) (second 0 :type fixnum)
  ;; A leaf's index in the tab as side2d has it, or -1 for a leaf to add.
  (origin -1 :type fixnum)
  (kind :terminal) (session-id 0) (buffer-id 0)
  ;; A terminal made for this pane: side2 restarts it as a shell.
  (fresh-p nil))

(defconstant +layout-max-nodes+ 64)
(defun side2-tab-layout (tab)
  "A fresh flat shell layout vector holding TAB's shells (is_split = false) in
order, carrying each shell's wire origin index, or NIL when TAB is not editable."
  (when (side2-tab-editable-p tab)
    (map 'vector
         (lambda (pane)
           (make-layout-node :split-p nil
                             :origin (%pane-wire-index pane)
                             :kind (side2-pane-kind pane)))
         (side2-tab-nodes tab))))

(defun side2-layout-valid-p (layout)
  "True when LAYOUT is a valid flat shell list: 1 to 64 leaf nodes (no splits)."
  (and (vectorp layout)
       (<= 1 (length layout) +layout-max-nodes+)
       (every (lambda (node)
                (and (typep node 'layout-node)
                     (not (layout-node-split-p node))))
              layout)))

(defun side2-layout-leaves (layout)
  "Flat leaf indices (0 .. N-1) for LAYOUT when valid, else NIL."
  (when (side2-layout-valid-p layout)
    (loop for i below (length layout) collect i)))

(defun %layout-leaf-p (layout index)
  (and (< -1 index (length layout)) (not (layout-node-split-p (aref layout index)))))

(defun side2-layout-append (layout new-leaf)
  "Append flat leaf NEW-LEAF (is_split = false) to flat LAYOUT.
Values: the new layout vector and NEW-LEAF's index, or NIL when LAYOUT is
invalid, full (64 shells), or NEW-LEAF is a split."
  (when (and (side2-layout-valid-p layout)
             (typep new-leaf 'layout-node)
             (not (layout-node-split-p new-leaf))
             (< (length layout) +layout-max-nodes+))
    (let* ((count (length layout))
           (new (make-array (1+ count))))
      (dotimes (i count)
        (setf (aref new i) (copy-layout-node (aref layout i))))
      (setf (aref new count) (copy-layout-node new-leaf))
      (values new count))))

(defun side2-layout-remove (layout leaf &optional (active leaf))
  "Remove the flat shell at index LEAF from LAYOUT. ACTIVE is the tab's active
shell index before the edit. Values: the new flat layout and the new active
index; NIL when LEAF is invalid or is the tab's only shell (close the tab instead)."
  (let ((count (and (side2-layout-valid-p layout) (length layout))))
    (when (and count (> count 1) (< -1 leaf count))
      (let ((out (make-array (1- count)))
            (j 0))
        (dotimes (i count)
          (unless (= i leaf)
            (setf (aref out j) (copy-layout-node (aref layout i)))
            (incf j)))
        (let ((next-active (cond ((not (and (integerp active) (< -1 active count)))
                                  (min leaf (- count 2)))
                                 ((< active leaf) active)
                                 ((> active leaf) (1- active))
                                 (t (min leaf (- count 2))))))
          (values out next-active))))))

(defun side2-layout-close (layout leaf &optional (active leaf))
  "Remove the flat shell at index LEAF from LAYOUT (alias for SIDE2-LAYOUT-REMOVE)."
  (side2-layout-remove layout leaf active))

(defun %refuse (continuation reason)
  "Report an edit that was not sent. Returns NIL and REASON."
  (when continuation (funcall continuation nil reason))
  (values nil reason))

(defun %name-problem (name what)
  (cond ((not (stringp name)) (format nil "~A must be text" what))
        ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) name)))
         (format nil "~A is empty" what))
        ((> (length name) 256) (format nil "~A is too long" what))
        ((find (code-char 0) name) (format nil "~A has a NUL in it" what))))

(defun %tab-current-p (tab)
  (eq tab (side2-find-tab (side2-object-daemon tab) (side2-object-id tab))))

(defun %pane-current-p (pane)
  (let ((tab (side2-pane-tab pane)))
    (and tab (%tab-current-p tab) (eq pane (side2-tab-node tab (side2-pane-index pane))))))

(defgeneric side2-object-current-p (object)
  (:documentation "True while OBJECT is still part of its daemon's workspace. A
tab edit renumbers a tab's flat shell list, so a pane held from before one may
no longer be current.")
  (:method ((object t)) nil)
  (:method ((object side2-space))
    (eq object (side2-find-space (side2-object-daemon object) (side2-object-id object))))
  (:method ((object side2-tab)) (%tab-current-p object))
  (:method ((object side2-pane)) (%pane-current-p object))
  (:method ((object side2-terminal))
    (eq object (side2-find-terminal (side2-object-daemon object) (side2-object-id object)))))

(defun side2-delete-terminal (terminal &key (signal 0) (remove-pane t) continuation)
  "Request TerminalClose and optionally remove the first pane showing TERMINAL.
CONTINUATION receives (T NIL) after success, (NIL reason) on refusal or failure,
or (:COMMITTED message) when close was acknowledged but pane removal is uncertain.
An unknown outcome returns (NIL reason) and also prevents a repeat signal on
this terminal object. Refresh and inspect the process and layout independently."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (endpoint (and daemon (side2-daemon-endpoint daemon))))
    (unless (and daemon (side2-daemon-live-p daemon) (side2-object-current-p terminal))
      (return-from side2-delete-terminal (%refuse continuation "That terminal is no longer current")))
    (when (%terminal-delete-status terminal)
      (return-from side2-delete-terminal (%refuse continuation (%terminal-delete-status terminal))))
    (let* ((client (cl-endpoint-client endpoint))
           (pane (and remove-pane (side2-terminal-pane terminal)))
           (tab (and pane (side2-pane-tab pane)))
           (revision (side2-daemon-workspace-rev daemon)))
      (labels ((finish (result problem)
                 (when continuation (funcall continuation result problem)))
               (partial (reason)
                 (let ((message (format nil "Close acknowledged. Pane removal unconfirmed. ~A" reason)))
                   (setf (%terminal-delete-status terminal) message)
                   (finish :committed message)))
               (same-owner-p ()
                 (and (eq endpoint (side2-daemon-endpoint daemon))
                      (side2-daemon-live-p daemon)
                      (eq client (cl-endpoint-client endpoint))))
               (after-pane (result problem)
                 (cond ((or (not result) (eq result :committed))
                        (partial (or problem "Check workspace.")))
                       ((or (not (same-owner-p))
                            (let ((current (side2-find-tab daemon (side2-object-id tab))))
                              (and current
                                   (loop for p in (side2-tab-panes current)
                                         for tm = (side2-pane-terminal p)
                                         thereis (and tm (eql (side2-object-id tm)
                                                              (side2-object-id terminal)))))))
                        (partial "Check current workspace."))
                       (t (finish t nil))))
               (after-close (ok problem)
                 ;; Once a signal may have been sent, never infer rejection
                 ;; from a lost reply or send a second signal to find out.
                 (let* ((rpc-error (and (typep problem 'cl-side2:side2-rpc-error) problem))
                        (outcome (and rpc-error (cl-side2:side2-rpc-error-outcome rpc-error)))
                        (code (and rpc-error (cl-side2:side2-rpc-error-code rpc-error)))
                        (missing-p (and (not ok)
                                        (eq outcome :failed)
                                        (stringp code)
                                        (string-equal code "not_found"))))
                   (cond ((eq outcome :outcome-unknown)
                          (let ((message "Close outcome unknown. Check the process and pane."))
                            (setf (%terminal-delete-status terminal) message)
                            (finish nil message)))
                         ((eq outcome :committed) (partial "Close reply could not be applied."))
                         ((and (not ok) (not missing-p))
                          (setf (%terminal-delete-status terminal) nil)
                          (finish nil (princ-to-string problem)))
                         (t
                          (setf (%terminal-delete-status terminal)
                                (if missing-p "Terminal already gone." "Close already acknowledged."))
                          (cond ((not pane) (finish t nil))
                                ((and (same-owner-p)
                                      (eql revision (side2-daemon-workspace-rev daemon))
                                      (side2-object-current-p terminal)
                                      (eq tab (side2-pane-tab pane)) (%pane-current-p pane)
                                      (eq terminal (side2-pane-terminal pane)))
                                 (side2-close-pane pane #'after-pane))
                                (t (partial "Workspace or target changed."))))))))
        (setf (%terminal-delete-status terminal) "Close pending.")
        (%request-terminal-close terminal signal #'after-close :raw-error-p t)))))

(defun %pane-cwd (pane)
  (let ((space (and pane (side2-pane-tab pane) (side2-tab-space (side2-pane-tab pane)))))
    (cond ((and pane (plusp (length (side2-pane-cwd pane)))) (side2-pane-cwd pane))
          (space (side2-space-cwd space))
          (t ""))))

(defun %tab-cwd (tab &optional pane)
  (let ((ref (or pane (side2-tab-active-pane tab)))
        (space (and tab (side2-tab-space tab))))
    (cond ((and ref (plusp (length (side2-pane-cwd ref)))) (side2-pane-cwd ref))
          (space (side2-space-cwd space))
          (t ""))))

(defun side2-focus-pane (pane &optional continuation)
  "Make PANE its tab's active shell (alias for SIDE2-SELECT-SHELL)."
  (side2-select-shell pane :select-tab t :continuation continuation))

;;; ---------------------------------------------------------------------------
;;; 5d. Remote hosts
;;; ---------------------------------------------------------------------------
;;;
;;; A side2d on another host is reached through `ssh -L local.sock:remote.sock`.
;;; SIDE2-CONNECT-REMOTE-HOST starts that tunnel and connects to its local end;
;;; SIDE2-POLL then notices a tunnel that exited and, when the endpoint asks for
;;; it, starts it again with a growing delay. The three variables below are the
;;; only place a process is made, stopped or examined, so a test binds them and
;;; no ssh ever runs.

(defvar *ssh-tunnel-starter* 'start-ssh-tunnel
  "Function of a SIDE2-FORWARDED-ENDPOINT that starts the tunnel from its
remote socket to its local one without waiting for it. Returns an object that
stands for the running tunnel, or NIL and the reason.")
(defvar *ssh-tunnel-stopper* 'stop-ssh-tunnel
  "Function of the object *SSH-TUNNEL-STARTER* returned that ends the tunnel.")
(defvar *ssh-tunnel-alive-p* 'ssh-tunnel-alive-p
  "Function of the object *SSH-TUNNEL-STARTER* returned: true while the tunnel runs.")

(defconstant +tunnel-probe-ms+ 500 "Interval between managed SSH process checks.")

(defun valid-ssh-host-p (host)
  "True for a host name, address or ssh_config alias, with an optional user@
part, that is safe to give to ssh as one argument."
  (and (stringp host) (<= 1 (length host) 255)
       (not (char= #\- (char host 0)))
       (not (char= #\@ (char host 0)))
       (<= (count #\@ host) 1)
       (every (lambda (ch)
                (or (and (< (char-code ch) 128) (alphanumericp ch)) (find ch ".-_@:[]%")))
              host)))

(defun %socket-path-problem (path what)
  (cond ((not (and (stringp path) (plusp (length path)) (char= #\/ (char path 0))))
         (format nil "the ~A socket must be an absolute path" what))
        ((> (length path) 100) (format nil "the ~A socket path is too long" what))
        ((notevery (lambda (ch) (and (graphic-char-p ch) (not (find ch ": "))))
                   path)
         (format nil "the ~A socket path has a space, colon or control character in it" what))))

(defun default-remote-socket ()
  "Where side2d listens on a host whose user id is the same as here."
  (let ((runtime (sb-posix:getenv "XDG_RUNTIME_DIR")))
    (if (and runtime (plusp (length runtime)))
        (format nil "~A/side2/ws.sock" runtime)
        (format nil "/run/user/~D/side2/ws.sock" (sb-posix:getuid)))))

(defvar *side2-forward-directory* nil
  "Directory for the local ends of tunnels, or NIL for generix/ under
XDG_RUNTIME_DIR. Only the user may be able to write there.")

(defun default-forward-socket (name)
  "The local end of the tunnel for the endpoint called NAME."
  (let ((runtime (sb-posix:getenv "XDG_RUNTIME_DIR"))
        (safe (substitute-if-not #\_ (lambda (ch)
                                       (or (and (< (char-code ch) 128) (alphanumericp ch))
                                           (find ch ".-")))
                                 name)))
    (format nil "~A/side2-~A.sock"
            (cond (*side2-forward-directory* (string-right-trim "/" *side2-forward-directory*))
                  ((and runtime (plusp (length runtime))) (format nil "~A/generix" runtime))
                  (t (format nil "/tmp/generix-~D" (sb-posix:getuid))))
            (subseq safe 0 (min 40 (length safe))))))

(defun ssh-tunnel-command (endpoint)
  "The program and arguments of ENDPOINT's tunnel. It never asks for a
password: the host must accept a key or an agent."
  (list "ssh" "-N" "-T"
        "-o" "BatchMode=yes"
        "-o" "ExitOnForwardFailure=yes"
        "-o" "StreamLocalBindUnlink=yes"
        "-o" "ServerAliveInterval=15"
        "-o" "ServerAliveCountMax=3"
        "-L" (format nil "~A:~A" (endpoint-local-forward-socket endpoint)
                     (endpoint-remote-socket endpoint))
        "--" (endpoint-ssh-host endpoint)))

(defun start-ssh-tunnel (endpoint)
  "The default *SSH-TUNNEL-STARTER*: run ssh, with no shell in between."
  (handler-case
      (let ((command (ssh-tunnel-command endpoint)))
        (ensure-directories-exist (endpoint-local-forward-socket endpoint) :mode #o700)
        (sb-ext:run-program (first command) (rest command)
                            :search t :wait nil :input nil :output nil :error nil))
    (error (condition) (values nil (princ-to-string condition)))))

(defun stop-ssh-tunnel (process)
  (when (sb-ext:process-p process)
    (when (sb-ext:process-alive-p process) (sb-ext:process-kill process 15))
    (sb-ext:process-close process)))

(defun ssh-tunnel-alive-p (process)
  (and (sb-ext:process-p process) (sb-ext:process-alive-p process)))

(defun %tunnel-alive-p (endpoint)
  (let ((process (endpoint-ssh-process endpoint)))
    (and process
         (handler-case (and (funcall *ssh-tunnel-alive-p* process) t)
           (error () nil)))))

(defun %tunnel-retry-delay (attempts)
  "Seconds before start number ATTEMPTS + 1: 1, 2, 4 ... 30."
  (min 30 (ash 1 (min 5 (max 0 (1- attempts))))))

(defun %tunnel-failed (endpoint reason)
  (setf (endpoint-ssh-process endpoint) nil
        (endpoint-tunnel-state endpoint) :failed
        (endpoint-tunnel-message endpoint) reason
        (endpoint-tunnel-deadline endpoint)
        (+ (cl-side2:monotonic-ms)
           (* 1000 (%tunnel-retry-delay (endpoint-tunnel-attempts endpoint)))))
  (%touch))

(defun %kill-tunnel (endpoint)
  (let ((process (shiftf (endpoint-ssh-process endpoint) nil)))
    (when process
      (handler-case (funcall *ssh-tunnel-stopper* process)
        (error (c) (format *error-output* "~&[generix.side2] stopping a tunnel: ~A~%" c))))))

(defun %start-tunnel (endpoint)
  "Start ENDPOINT's tunnel, replacing one that is running. Returns true when
the starter gave a process."
  (%kill-tunnel endpoint)
  (incf (endpoint-tunnel-attempts endpoint))
  (setf (endpoint-tunnel-deadline endpoint) (+ (cl-side2:monotonic-ms) +tunnel-probe-ms+))
  (multiple-value-bind (process problem)
      (handler-case (funcall *ssh-tunnel-starter* endpoint)
        (error (condition) (values nil (princ-to-string condition))))
    (cond (process
           (setf (endpoint-ssh-process endpoint) process
                 (endpoint-tunnel-state endpoint) :starting
                 (endpoint-tunnel-message endpoint) "")
           (%touch)
           t)
          (t (%tunnel-failed endpoint (or problem "the tunnel could not be started"))
             nil))))

(defun %stop-tunnel (endpoint)
  "End ENDPOINT's tunnel for good: SIDE2-POLL stops looking after it."
  (%kill-tunnel endpoint)
  (setf *forwarded-endpoints* (remove endpoint *forwarded-endpoints*))
  (when (endpoint-managed-p endpoint)
    (setf (endpoint-tunnel-state endpoint) :stopped
          (endpoint-tunnel-message endpoint) "")))

(defun %tunnel-wait-ms (timeout-ms now)
  (dolist (ep *forwarded-endpoints* timeout-ms)
    (when (or (member (endpoint-tunnel-state ep) '(:starting :up))
              (and (eq (endpoint-tunnel-state ep) :failed) (endpoint-auto-reconnect-p ep)))
      (setf timeout-ms (min timeout-ms (max 0 (- (endpoint-tunnel-deadline ep) now)))))))

(defun %tunnel-upkeep ()
  "Look after the managed tunnels. Returns true when one changed state."
  (let ((changed nil) (now (cl-side2:monotonic-ms)))
    (dolist (endpoint *forwarded-endpoints*)
      (case (endpoint-tunnel-state endpoint)
        ((:starting :up)
         (when (and (eq (endpoint-tunnel-state endpoint) :starting)
                    (eq (endpoint-state endpoint) :connected))
           (setf (endpoint-tunnel-state endpoint) :up
                 (endpoint-tunnel-attempts endpoint) 0
                 changed t)
           (%touch))
         (when (>= now (endpoint-tunnel-deadline endpoint))
           (setf (endpoint-tunnel-deadline endpoint) (+ now +tunnel-probe-ms+))
           (unless (%tunnel-alive-p endpoint)
             (%kill-tunnel endpoint)
             (%tunnel-failed endpoint "the ssh tunnel exited")
             (setf changed t))))
        (:failed
         (when (and (endpoint-auto-reconnect-p endpoint)
                    (>= now (endpoint-tunnel-deadline endpoint)))
           (%start-tunnel endpoint)
           (setf changed t)))))
    changed))

(defun side2-find-endpoint (name)
  "The endpoint called NAME, or NIL: a connected one, or a remote host that
was disconnected and not forgotten."
  (or (find name *endpoints* :key #'endpoint-name :test #'string=)
      (find name *remote-hosts* :key #'endpoint-name :test #'string=)))

(defun side2-remote-hosts ()
  "The remote hosts added in this session, connected or not, oldest first."
  (copy-list *remote-hosts*))

(defvar *side2-hosts-path* nil
  "Optional override path for remembered Side2 remote hosts; NIL uses ~/.config/generix/side2-hosts.sexp.")
(defvar *side2-hosts-persist-p* nil
  "When T (or when interactive *AUTO-SAVE-CONFIG-P* is T), remote Side2 hosts persist across restarts.")
(defvar *side2-saved-hosts-loaded-p* nil
  "True once SIDE2-LOAD-SAVED-HOSTS has restored saved hosts in this process.")
(defvar *suppress-side2-host-save* nil)

(defun %side2-hosts-file (&optional path)
  (or path *side2-hosts-path*
      (merge-pathnames ".config/generix/side2-hosts.sexp" (user-homedir-pathname))))

(defun side2-hosts-persistence-active-p ()
  "True when remote host changes should be saved/restored on disk."
  (or *side2-hosts-persist-p*
      (let* ((pkg (find-package :generix.settings))
             (sym (and pkg (find-symbol "*AUTO-SAVE-CONFIG-P*" pkg))))
        (and sym (boundp sym) (not (null (symbol-value sym)))))))

(defun side2-save-remote-hosts (&optional path)
  "Persist remembered managed remote Side2 hosts atomically as S-expressions."
  (let* ((target (%side2-hosts-file path))
         (tmp (make-pathname :name (format nil ".~A.tmp" (pathname-name target)) :defaults target))
         (entries (loop for ep in *remote-hosts*
                        when (and (typep ep 'side2-forwarded-endpoint) (endpoint-managed-p ep))
                          collect (list :host (endpoint-ssh-host ep)
                                        :name (endpoint-name ep)
                                        :remote-socket (endpoint-remote-socket ep)
                                        :auto-connect (not (eq (endpoint-state ep) :closed))))))
    (ensure-directories-exist target)
    (with-open-file (out tmp :direction :output :if-exists :supersede :if-does-not-exist :create
                             :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* t) (*print-case* :downcase))
          (prin1 (list :schema :generix-side2-hosts :version 1 :hosts entries) out)
          (terpri out))))
    (rename-file tmp target)
    entries))

(defun %maybe-save-remote-hosts ()
  (when (and (not *suppress-side2-host-save*) (side2-hosts-persistence-active-p))
    (ignore-errors (side2-save-remote-hosts))))

(defun %saved-websocket-path (path)
  ;; Only translate the daemon's old standard name. A custom forwarded
  ;; socket may point at any WebSocket proxy the user configured.
  (let ((suffix "/side2/side2d.sock"))
    (if (and (stringp path) (uiop:string-suffix-p path suffix))
        (concatenate 'string (subseq path 0 (- (length path) (length suffix))) "/side2/ws.sock")
        path)))

(defun side2-load-saved-hosts (&optional path &key force)
  "Restore remembered remote Side2 hosts from disk (idempotent unless FORCE is true).
Hosts saved with :AUTO-CONNECT T reconnect immediately; disconnected hosts stay
listed in SIDE2-REMOTE-HOSTS ready for one-click RECONNECT."
  (when (and (not force) *side2-saved-hosts-loaded-p*)
    (return-from side2-load-saved-hosts nil))
  (setf *side2-saved-hosts-loaded-p* t)
  (let ((file (%side2-hosts-file path)))
    (when (probe-file file)
      (let ((data (ignore-errors
                    (with-open-file (in file :direction :input :external-format :utf-8)
                      (let ((*read-eval* nil))
                        (read in nil nil))))))
        (when (and (listp data) (eq (getf data :schema) :generix-side2-hosts))
          (let ((*suppress-side2-host-save* t)
                (restored nil))
            (dolist (entry (getf data :hosts))
              (let ((host (getf entry :host))
                    (name (or (getf entry :name) (getf entry :host)))
                    (remote-sock (%saved-websocket-path (getf entry :remote-socket)))
                    (auto-connect (if (member :auto-connect entry) (getf entry :auto-connect) t)))
                (when (and (stringp host) (plusp (length host))
                           (stringp name) (plusp (length name))
                           (not (side2-find-endpoint name))
                           ;; Skip legacy SSH tunnel if a FleetMesh peer already covers this host.
                           (not (find-if (lambda (ep)
                                           (and (typep ep 'side2-fleet-endpoint)
                                                (or (string= (endpoint-fleet-peer-id ep) name)
                                                    (string= (endpoint-fleet-ssh ep) host))))
                                         (union *endpoints* *remote-hosts*))))
                  (if auto-connect
                      (let ((ep (side2-connect-remote-host host :name name
                                                           :remote-socket remote-sock)))
                        (when ep (push ep restored)))
                      (let ((local (default-forward-socket name))
                            (remote (or remote-sock (default-remote-socket))))
                        (when (and (valid-ssh-host-p host)
                                   (null (%name-problem name "the endpoint name"))
                                   (null (%socket-path-problem remote "remote"))
                                   (null (%socket-path-problem local "local")))
                          (let ((ep (make-instance 'side2-forwarded-endpoint
                                                   :name name :ssh-host host
                                                   :remote-socket remote
                                                   :socket-path local
                                                   :managed t
                                                   :auto-reconnect-p t)))
                            (setf (endpoint-state ep) :closed)
                            (setf *remote-hosts* (append *remote-hosts* (list ep)))
                            (push ep restored))))))))
            (when restored (%touch))
            (nreverse restored)))))))

;;; ---------------------------------------------------------------------------
;;; Activity Timestamps, Persisted Local Fallback, Rollups & Staleness Checks
;;; ---------------------------------------------------------------------------

(defconstant +side2-stale-threshold-ms+ (* 48 60 60 1000)
  "Default staleness threshold in milliseconds (48 hours = 172,800,000 ms).")

(defconstant +side2-default-cleanup-threshold-ms+ (* 24 60 60 1000)
  "Default stale cleanup age threshold in milliseconds (24 hours = 86,400,000 ms).")

(defun side2-default-now-ms ()
  "Return the current Unix epoch time in milliseconds (0 B fixnum on 64-bit SBCL)."
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ (* sec 1000) (truncate usec 1000))))

(defvar *side2-now-ms-fn* #'side2-default-now-ms
  "Zero-argument clock function returning Unix epoch milliseconds. Override in tests for deterministic age checks.")

(declaim (inline side2-now-ms))
(defun side2-now-ms ()
  "Return the current Unix epoch millisecond timestamp via *SIDE2-NOW-MS-FN*."
  (funcall *side2-now-ms-fn*))

(defvar *side2-activity-path* nil
  "Optional override pathname for local Side2 terminal activity fallback timestamps; NIL uses ~/.local/share/generix/side2-activity.sexp.")
(defvar *side2-activity-persist-p* t
  "When T, fallback terminal activity timestamps for older side2d peers persist to *SIDE2-ACTIVITY-PATH*.")
(defvar *side2-activity-flush-interval-ms* 5000
  "Minimum debounce interval in milliseconds between automatic disk flushes of fallback activity timestamps.")

(defvar *side2-activity-table* (make-hash-table :test #'equal)
  "Maps (daemon-id . terminal-id) -> (created-at-ms . last-activity-ms) for fallback timestamp persistence.")
(defvar *side2-activity-loaded-path* :unloaded
  "Resolved namestring most recently loaded into *SIDE2-ACTIVITY-TABLE*.")
(defvar *side2-activity-dirty-p* nil
  "Non-NIL when *SIDE2-ACTIVITY-TABLE* has unsaved mutations awaiting debounced flush.")
(defvar *side2-activity-last-flush-ms* 0
  "Clock timestamp (Unix epoch ms) of the last flush of *SIDE2-ACTIVITY-TABLE*.")

(defun %side2-home-pathname ()
  (let ((env-home (sb-posix:getenv "HOME")))
    (if (and (stringp env-home) (plusp (length env-home)))
        (uiop:ensure-directory-pathname env-home)
        (user-homedir-pathname))))

(defun %side2-activity-file (&optional path)
  (or path *side2-activity-path*
      (merge-pathnames ".local/share/generix/side2-activity.sexp" (%side2-home-pathname))))

(defun side2-load-activity-timestamps (&key path force)
  "Load persisted fallback terminal activity timestamps from PATH (or ~/.local/share/generix/side2-activity.sexp).
Uses safe *READ-EVAL* NIL reading and reloads automatically when PATH changes or FORCE is true."
  (let* ((file (%side2-activity-file path))
         (key (namestring file)))
    (when (and (not force) (equal key *side2-activity-loaded-path*))
      (return-from side2-load-activity-timestamps *side2-activity-table*))
    (clrhash *side2-activity-table*)
    (setf *side2-activity-loaded-path* key
          *side2-activity-dirty-p* nil)
    (when (probe-file file)
      (let ((data (ignore-errors
                    (with-open-file (in file :direction :input :external-format :utf-8)
                      (with-standard-io-syntax
                        (let ((*read-eval* nil))
                          (read in nil nil)))))))
        (when (and (listp data) (eq (getf data :schema) :generix-side2-activity))
          (dolist (entry (getf data :entries))
            (when (and (listp entry) (>= (length entry) 4))
              (destructuring-bind (did sid created last &rest ignored) entry
                (declare (ignore ignored))
                (when (and (integerp did) (integerp sid)
                           (or (null created) (and (integerp created) (plusp created)))
                           (or (null last) (and (integerp last) (plusp last))))
                  (setf (gethash (cons did sid) *side2-activity-table*)
                        (cons created last)))))))))
    *side2-activity-table*))

(defun side2-save-activity-timestamps (&optional path)
  "Atomically persist fallback Side2 terminal activity timestamps as S-expressions."
  (let* ((target (%side2-activity-file path))
         (tmp (make-pathname :name (format nil ".~A.tmp" (pathname-name target)) :defaults target))
         (entries nil))
    (maphash (lambda (k v)
               (when (and (consp k) (consp v)
                          (integerp (car k)) (integerp (cdr k))
                          (or (and (integerp (car v)) (plusp (car v)))
                              (and (integerp (cdr v)) (plusp (cdr v)))))
                 (push (list (car k) (cdr k) (car v) (cdr v)) entries)))
             *side2-activity-table*)
    (setf entries (sort entries (lambda (a b)
                                  (if (= (first a) (first b))
                                      (< (second a) (second b))
                                      (< (first a) (first b))))))
    (ensure-directories-exist target)
    (with-open-file (out tmp :direction :output :if-exists :supersede :if-does-not-exist :create
                             :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* t) (*print-case* :downcase))
          (prin1 (list :schema :generix-side2-activity :version 1 :entries entries) out)
          (terpri out))))
    (rename-file tmp target)
    (setf *side2-activity-loaded-path* (namestring target)
          *side2-activity-dirty-p* nil
          *side2-activity-last-flush-ms* (side2-now-ms))
    entries))

(defun side2-flush-activity-timestamps (&key force path)
  "Flush pending local fallback activity timestamps to disk when dirty and debounce interval elapsed.
Allocates 0 B when nothing is dirty."
  (when (and *side2-activity-dirty-p* *side2-activity-persist-p*)
    (let ((now (side2-now-ms)))
      (when (or force
                (>= (- now *side2-activity-last-flush-ms*)
                    *side2-activity-flush-interval-ms*))
        (ignore-errors (side2-save-activity-timestamps path))
        t))))

(defun %ensure-activity-timestamps-loaded ()
  "Load fallback activity timestamps if not yet loaded for the active path."
  (when *side2-activity-persist-p*
    (side2-load-activity-timestamps)))

(defun %forget-terminal-activity (daemon-id session-id)
  "Remove a deleted terminal's entry from the local fallback activity store."
  (when (and (integerp daemon-id) (integerp session-id))
    (let ((key (cons daemon-id session-id)))
      (when (remhash key *side2-activity-table*)
        (setf *side2-activity-dirty-p* t)))))

(defun side2-record-terminal-activity (terminal &key created-at-ms last-activity-ms
                                                  (now-ms nil) (persist-p t))
  "Monotonically update TERMINAL's CREATED-AT-MS and LAST-ACTIVITY-MS timestamps and
optionally record them in the local persisted fallback store for older side2d peers."
  (when (typep terminal 'side2-terminal)
    (let* ((daemon (side2-object-daemon terminal))
           (did (and daemon (side2-daemon-id daemon)))
           (sid (side2-object-id terminal))
           (now (or now-ms (side2-now-ms)))
           (changed nil))
      (when (and (integerp created-at-ms) (plusp created-at-ms))
        (unless (eql (side2-terminal-created-at-ms terminal) created-at-ms)
          (setf (side2-terminal-created-at-ms terminal) created-at-ms
                changed t)))
      (let ((target-last (cond ((and (integerp last-activity-ms) (plusp last-activity-ms))
                                last-activity-ms)
                               ((null last-activity-ms) now)
                               (t nil))))
        (when (and (integerp target-last) (plusp target-last))
          (let ((cur (side2-terminal-last-activity-ms terminal)))
            (when (or (null cur) (> target-last cur))
              (setf (side2-terminal-last-activity-ms terminal) target-last
                    changed t)))))
      (when (null (side2-terminal-created-at-ms terminal))
        (setf (side2-terminal-created-at-ms terminal)
              (or (side2-terminal-last-activity-ms terminal) now)
              changed t))
      (when (and persist-p *side2-activity-persist-p* (integerp did) (integerp sid))
        (%ensure-activity-timestamps-loaded)
        (let* ((key (cons did sid))
               (entry (gethash key *side2-activity-table*))
               (c (side2-terminal-created-at-ms terminal))
               (l (side2-terminal-last-activity-ms terminal)))
          (cond
            ((null entry)
             (setf (gethash key *side2-activity-table*) (cons c l)
                   *side2-activity-dirty-p* t))
            (t
             (when (and (integerp c) (plusp c) (not (eql (car entry) c)))
               (setf (car entry) c
                     *side2-activity-dirty-p* t))
             (when (and (integerp l) (plusp l) (or (null (cdr entry)) (> l (cdr entry))))
               (setf (cdr entry) l
                     *side2-activity-dirty-p* t)))))
        (side2-flush-activity-timestamps))
      changed)))

(defun %touch-fallback-terminal-activity (daemon terminal)
  "Low-overhead monotonic bump for fallback timestamps on older peers during live S2F2 output.
Mutates existing table cons in-place when at least 1s has elapsed (0 B steady state)."
  (when (and daemon terminal (not (%terminal-server-timestamps-p terminal)))
    (let* ((now (side2-now-ms))
           (cur (side2-terminal-last-activity-ms terminal)))
      (when (or (null cur) (>= (- now cur) 1000))
        (setf (side2-terminal-last-activity-ms terminal) now)
        (when (null (side2-terminal-created-at-ms terminal))
          (setf (side2-terminal-created-at-ms terminal) now))
        (when *side2-activity-persist-p*
          (let ((entry (gethash (cons (side2-daemon-id daemon) (side2-object-id terminal))
                                *side2-activity-table*)))
            (if entry
                (progn
                  (when (null (car entry)) (setf (car entry) now))
                  (when (or (null (cdr entry)) (> now (cdr entry)))
                    (setf (cdr entry) now
                          *side2-activity-dirty-p* t)))
                (setf (gethash (cons (side2-daemon-id daemon) (side2-object-id terminal))
                               *side2-activity-table*)
                      (cons (side2-terminal-created-at-ms terminal) now)
                      *side2-activity-dirty-p* t))))))))

(defun %sync-session-activity-timestamps (daemon terminal session &key snapshot event-activity-p)
  "Synchronize TERMINAL's CREATED-AT-MS and LAST-ACTIVITY-MS from cl-side2 SESSION,
falling back cleanly to the persisted local store when an older side2d omits timestamps."
  (let ((server-created (cl-side2:session-created-at-ms session))
        (server-last (cl-side2:session-last-activity-ms session)))
    (let ((has-sc (and (integerp server-created) (plusp server-created)))
          (has-sl (and (integerp server-last) (plusp server-last))))
      (cond
        ((or has-sc has-sl)
         (let ((had-server (%terminal-server-timestamps-p terminal)))
           (setf (%terminal-server-timestamps-p terminal) t)
           (when has-sc
             (setf (side2-terminal-created-at-ms terminal) server-created))
           (when has-sl
             (let ((cur (side2-terminal-last-activity-ms terminal)))
               (when (or (not had-server) (null cur) (>= server-last cur))
                 (setf (side2-terminal-last-activity-ms terminal) server-last))))
           (when (and (null (side2-terminal-last-activity-ms terminal)) has-sc)
             (setf (side2-terminal-last-activity-ms terminal) server-created))
           (when (and (null (side2-terminal-created-at-ms terminal)) has-sl)
             (setf (side2-terminal-created-at-ms terminal) server-last))))
        (t
         ;; Older side2d peer omitted timestamps: use persisted local fallback.
         (%ensure-activity-timestamps-loaded)
         (let* ((did (side2-daemon-id daemon))
                (sid (side2-object-id terminal))
                (key (cons did sid))
                (entry (gethash key *side2-activity-table*)))
           (when entry
             (when (and (null (side2-terminal-created-at-ms terminal))
                        (integerp (car entry)) (plusp (car entry)))
               (setf (side2-terminal-created-at-ms terminal) (car entry)))
             (when (and (null (side2-terminal-last-activity-ms terminal))
                        (integerp (cdr entry)) (plusp (cdr entry)))
               (setf (side2-terminal-last-activity-ms terminal) (cdr entry))))
           (cond
             ;; Live observed transition/creation -> bump monotonically to now.
             ((and event-activity-p (not snapshot))
              (side2-record-terminal-activity terminal :persist-p t))
             ;; First ever observation with no persisted fallback -> seed to now.
             ((and (null (side2-terminal-created-at-ms terminal))
                   (null (side2-terminal-last-activity-ms terminal)))
              (side2-record-terminal-activity terminal :persist-p t)))))))))

(defun side2-object-last-activity-ms (object)
  "Return the effective most-recent Unix epoch millisecond activity timestamp for OBJECT
(terminal, agent, pane, tab, space, daemon, or endpoint), or NIL if none is known.
Rolls up child terminals for tabs, spaces, and daemons with 0 B allocation."
  (typecase object
    (side2-terminal
     (or (side2-terminal-last-activity-ms object)
         (side2-terminal-created-at-ms object)))
    (side2-agent
     (let ((term (side2-agent-terminal object)))
       (when term (side2-object-last-activity-ms term))))
    (side2-pane
     (let ((term (side2-pane-terminal object)))
       (when term (side2-object-last-activity-ms term))))
    (side2-tab
     (let ((best nil))
       (dolist (pane (side2-tab-panes object) best)
         (let ((ts (side2-object-last-activity-ms pane)))
           (when (and ts (or (null best) (> ts best)))
             (setf best ts))))))
    (side2-space
     (let ((best nil))
       (dolist (tab (side2-space-tabs object) best)
         (let ((ts (side2-object-last-activity-ms tab)))
           (when (and ts (or (null best) (> ts best)))
             (setf best ts))))))
    (side2-daemon
     (let ((best nil))
       (dolist (term (side2-daemon-terminals object))
         (let ((ts (side2-object-last-activity-ms term)))
           (when (and ts (or (null best) (> ts best)))
             (setf best ts))))
       (dolist (sp (side2-daemon-spaces object) best)
         (let ((ts (side2-object-last-activity-ms sp)))
           (when (and ts (or (null best) (> ts best)))
             (setf best ts))))))
    (side2-endpoint
     (let ((d (endpoint-daemon object)))
       (when d (side2-object-last-activity-ms d))))
    (otherwise nil)))

(defun side2-tab-last-activity-ms (tab)
  "Return the effective most-recent activity timestamp (Unix epoch ms) across TAB's panes, or NIL."
  (when (typep tab 'side2-tab)
    (side2-object-last-activity-ms tab)))

(defun side2-space-last-activity-ms (space)
  "Return the effective most-recent activity timestamp (Unix epoch ms) across SPACE's tabs, or NIL."
  (when (typep space 'side2-space)
    (side2-object-last-activity-ms space)))

(defun side2-daemon-last-activity-ms (daemon)
  "Return the effective most-recent activity timestamp (Unix epoch ms) across DAEMON's terminals/spaces, or NIL."
  (when (typep daemon 'side2-daemon)
    (side2-object-last-activity-ms daemon)))

(defun side2-object-age-ms (object &optional (now-ms (side2-now-ms)))
  "Return the elapsed age in milliseconds since OBJECT's effective last activity, or NIL if unknown."
  (let ((ts (side2-object-last-activity-ms object)))
    (when (integerp ts)
      (max 0 (- now-ms ts)))))

(defun side2-object-stale-p (object &key (threshold-ms +side2-stale-threshold-ms+)
                                      (now-ms (side2-now-ms)))
  "True when OBJECT has a known activity timestamp whose age is at least THRESHOLD-MS
(defaulting to +SIDE2-STALE-THRESHOLD-MS+ = 48h = 172,800,000 ms)."
  (let ((age (side2-object-age-ms object now-ms)))
    (and (integerp age) (>= age threshold-ms))))

(defun side2-forget-remote-host (endpoint)
  "Disconnect a remote host and drop it from SIDE2-REMOTE-HOSTS."
  (let ((endpoint (if (stringp endpoint) (side2-find-endpoint endpoint) endpoint)))
    (cond ((typep endpoint 'side2-forwarded-endpoint)
           (when (member endpoint *endpoints*) (side2-disconnect endpoint))
           (%stop-tunnel endpoint)
           (setf *remote-hosts* (remove endpoint *remote-hosts*))
           (%maybe-save-remote-hosts)
           (%touch)
           endpoint)
          ((typep endpoint 'side2-fleet-endpoint)
           (side2-disconnect-remote-host endpoint)
           (setf *remote-hosts* (remove endpoint *remote-hosts*))
           (%touch)
           endpoint))))

(defun side2-connect-remote-host (host &key (name host) remote-socket local-socket
                                         (auto-reconnect-p t)
                                         (backoff-min-ms 250) (backoff-max-ms 5000))
  "Reach the side2d on HOST (a name ssh understands, with an optional user@):
start a tunnel from its REMOTE-SOCKET to LOCAL-SOCKET here and connect to
that. Returns the SIDE2-FORWARDED-ENDPOINT, whose ENDPOINT-TUNNEL-STATE and
ENDPOINT-STATE tell how far it got; NIL and the reason when the arguments are
unusable. Calling it again for a host that is configured reconnects it."
  (let* ((existing (and (stringp name) (side2-find-endpoint name)))
         (remote (or remote-socket (default-remote-socket)))
         (local (or local-socket (and (stringp name) (default-forward-socket name))))
         (problem (cond ((not (valid-ssh-host-p host)) "that is not a host name ssh accepts")
                        ((%name-problem name "the endpoint name"))
                        ((%socket-path-problem remote "remote"))
                        ((%socket-path-problem local "local"))
                        ((and existing (not (typep existing 'side2-forwarded-endpoint)))
                         (format nil "~A is already the name of a local endpoint" name))
                        ((find-if (lambda (other)
                                    (and (not (eq other existing))
                                         (string= local (endpoint-socket-path other))))
                                  (union *endpoints* *remote-hosts*))
                         "another endpoint uses that local socket"))))
    (cond (problem (values nil problem))
          (existing (side2-reconnect-remote-host existing))
          (t (let ((endpoint (make-instance 'side2-forwarded-endpoint
                                            :name name :ssh-host host :remote-socket remote
                                            :socket-path local :managed t
                                            :auto-reconnect-p auto-reconnect-p)))
               (%start-tunnel endpoint)
               (push endpoint *forwarded-endpoints*)
               (setf *remote-hosts* (append *remote-hosts* (list endpoint)))
               (side2-connect :endpoint endpoint :backoff-min-ms backoff-min-ms
                                                 :backoff-max-ms backoff-max-ms)
               (%maybe-save-remote-hosts)
               endpoint)))))

(defun side2-reconnect-remote-host (endpoint)
  "Start ENDPOINT's tunnel (or FleetMesh peer) afresh and try its socket again now.
Also brings back an endpoint that was disconnected. Returns the endpoint."
  (etypecase endpoint
    (side2-fleet-endpoint
     (let ((parent (endpoint-fleet-parent endpoint)))
       (when (and parent (side2-fleet-mesh-available-p parent))
         (side2-reconnect-fleet-peer (endpoint-fleet-peer-id endpoint) :endpoint parent)))
     (%restart-endpoint endpoint)
     endpoint)
    (side2-forwarded-endpoint
     (when (endpoint-managed-p endpoint)
       (setf (endpoint-tunnel-attempts endpoint) 0)
       (%start-tunnel endpoint)
       (pushnew endpoint *forwarded-endpoints*))
     (%restart-endpoint endpoint)
     (%maybe-save-remote-hosts)
     endpoint)))

(defun side2-disconnect-remote-host (endpoint)
  "Close the connection to a remote side2d and stop its tunnel (or remove its
FleetMesh peer on the parent daemon). ENDPOINT is the endpoint or its name.
Returns the endpoint, or NIL when there is none."
  (let ((endpoint (if (stringp endpoint) (side2-find-endpoint endpoint) endpoint)))
    (cond ((typep endpoint 'side2-forwarded-endpoint)
           (prog1 (side2-disconnect endpoint)
             (%maybe-save-remote-hosts)))
          ((typep endpoint 'side2-fleet-endpoint)
           (let ((parent (endpoint-fleet-parent endpoint))
                 (peer-id (endpoint-fleet-peer-id endpoint)))
             (when (and parent (side2-fleet-mesh-available-p parent))
               (side2-remove-fleet-peer peer-id :endpoint parent))
             (when (member endpoint *endpoints*)
               (side2-disconnect endpoint))
             (setf *remote-hosts* (remove endpoint *remote-hosts*))
             (%touch)
             endpoint)))))

;;; ---------------------------------------------------------------------------
;;; 5e. Spaces and Activities
;;; ---------------------------------------------------------------------------
;;;
;;; Off unless *SIDE2-SYNC-ACTIVITIES-P* is true. With it on, one daemon's
;;; active Space and the desktop's active Activity follow each other: selecting
;;; a Space, here or in the side2 window, switches to the Activity named after
;;; it, creating the Activity the first time; switching Activity selects the
;;; Space of that name when there is one. A Space is never created or deleted
;;; by this.
;;;
;;; Neither direction can set off the other. A switch this code makes is marked
;;; in *ACTIVITY-SYNC-ORIGIN*, recorded as the Activity already seen, and both
;;; directions do nothing when the two sides already agree. While a SpaceSelect
;;; sent from here is unanswered, the daemon's Space changes are taken for its
;;; echo, and the two sides are compared once the last answer is in.

(defvar *side2-space-activity-function* 'side2-space-activity-name
  "Function from a Space's name to the keyword naming its Activity, or NIL for
a Space that has none.")

(defun side2-space-activity-name (name)
  "The Activity for the Space called NAME: letters and digits upcased, anything
else a hyphen. \"Generix next\" gives :GENERIX-NEXT."
  (let ((out (make-string-output-stream)) (gap nil) (length 0))
    (loop for ch across name
          while (< length 48)
          do (cond ((alphanumericp ch)
                    (when (and gap (plusp length)) (write-char #\- out) (incf length))
                    (write-char (char-upcase ch) out)
                    (incf length)
                    (setf gap nil))
                   (t (setf gap t))))
    (let ((text (get-output-stream-string out)))
      (and (plusp (length text)) (intern text :keyword)))))

(defun %space-activity (space)
  (let ((name (handler-case (funcall *side2-space-activity-function* (side2-space-name space))
                (error () nil))))
    (and (keywordp name) name)))

(defun side2-sync-daemon ()
  "The daemon whose Spaces are paired with Activities: *SIDE2-SYNC-ENDPOINT*'s,
or the first connected one."
  (if *side2-sync-endpoint*
      (let ((daemon (endpoint-daemon *side2-sync-endpoint*)))
        (and daemon (side2-daemon-live-p daemon) daemon))
      (find-if #'side2-daemon-live-p (side2-daemons))))

(defun side2-activity-space (activity-name &optional (daemon (side2-sync-daemon)))
  "The Space of DAEMON that is paired with the Activity ACTIVITY-NAME, or NIL."
  (and daemon
       (find activity-name (side2-daemon-spaces daemon) :key #'%space-activity)))

(defun %session-engine ()
  "The running session's window engine, or NIL outside a session."
  (let ((session (and (boundp 'generix.session:*active-session*)
                      (symbol-value 'generix.session:*active-session*))))
    (and session (fboundp 'generix.session:session-engine)
         (funcall 'generix.session:session-engine session))))

(defun side2-sync-activity-to-space (space)
  "Switch to the Activity paired with SPACE, creating it when it is new. Does
nothing when it is active already. Returns the Activity's name when it
switched."
  (let ((engine (%session-engine)) (name (%space-activity space)))
    (when (and engine name (not (eq name (generix.tier1:engine-active-activity engine))))
      (let ((*activity-sync-origin* :side2))
        (unless (generix.tier1:engine-find-activity engine name)
          (generix.tier1:engine-create-activity engine name))
        (if (find-command 'generix.session:switch-activity)
            (invoke-command 'generix.session:switch-activity name)
            (generix.tier1:engine-set-activity engine name)))
      (setf *last-activity* (generix.tier1:engine-active-activity engine))
      (%touch)
      name)))

(defun %space-selected (daemon space)
  "DAEMON's active Space changed to SPACE while we were connected."
  (when (and *side2-sync-activities-p* (null *activity-sync-origin*)
             (zerop *pending-space-selects*) (eq daemon (side2-sync-daemon)))
    (side2-sync-activity-to-space space)))

(defun side2-on-activity-switched (activity-name)
  "Tell side2 that the Activity ACTIVITY-NAME became the active one. With
*SIDE2-SYNC-ACTIVITIES-P* on, the paired daemon is asked to select the Space
of that name, unless it is its active Space already. SIDE2-POLL calls this
when it sees the active Activity change, so calling it as well is harmless.
Returns the Space when a selection was sent."
  (when (and *side2-sync-activities-p* (null *activity-sync-origin*))
    (setf *last-activity* activity-name)
    (let* ((daemon (side2-sync-daemon))
           (space (and daemon (side2-activity-space activity-name daemon))))
      (when (and space
                 (/= (side2-object-id space) (side2-daemon-active-space-id daemon))
                 ;; Asked for already, and side2d has not answered yet.
                 (not (and (plusp *pending-space-selects*)
                           (= (side2-object-id space) *requested-space-id*))))
        (let ((*activity-sync-origin* :generix))
          (incf *pending-space-selects*)
          (setf *requested-space-id* (side2-object-id space))
          (if (side2-select-space
               space
               (lambda (result problem)
                 (declare (ignore problem))
                 (setf *pending-space-selects* (max 0 (1- *pending-space-selects*)))
                 ;; Someone moved the daemon again behind our request: follow.
                 (when (and result (zerop *pending-space-selects*))
                   (let ((active (side2-daemon-active-space daemon)))
                     (when active (%space-selected daemon active))))))
              space
              nil))))))

(defun %watch-activity ()
  "Notice a change of the desktop's active Activity. One comparison when idle."
  (let ((engine (%session-engine)))
    (when engine
      (let ((active (generix.tier1:engine-active-activity engine))
            (last *last-activity*))
        (unless (eq active last)
          (setf *last-activity* active)
          ;; The first look after pairing is turned on only takes note.
          (when last (side2-on-activity-switched active)))))))

;;; ---------------------------------------------------------------------------
;;; 5f. Transcripts (ABI 5)
;;; ---------------------------------------------------------------------------

(defun %refuse-transcript (continuation reason)
  (when continuation
    (funcall continuation (list :kind :error :message reason)))
  (values nil reason))

(defun %transcript-daemon (target)
  (typecase target
    (side2-daemon target)
    (side2-endpoint (endpoint-daemon target))
    (side2-object (side2-object-daemon target))
    (t nil)))

(defun side2-primary-fleet-endpoint ()
  "Return the first live non-proxied endpoint that negotiated WireCapFleetMesh, or NIL."
  (find-if (lambda (ep)
             (and (not (typep ep 'side2-fleet-endpoint))
                  (not (typep ep 'side2-forwarded-endpoint))
                  (side2-fleet-mesh-available-p ep)))
           *endpoints*))

(defun side2-fleet-peers (&optional (endpoint (side2-primary-fleet-endpoint)))
  "Return the current FleetMesh peer objects reported by ENDPOINT."
  (when endpoint (copy-list (endpoint-fleet-peers endpoint))))


;;; ---------------------------------------------------------------------------
;;; 6. Presentations, inspection and commands
;;; ---------------------------------------------------------------------------

(define-presentation-type side2-object (presentation-object)
  "Anything owned by a side2d daemon.")
(define-presentation-type side2-endpoint (presentation-object)
  "A configured route to a side2d daemon.")
(define-presentation-type side2-daemon (presentation-object)
  "A running side2d and its workspace.")
(define-presentation-type side2-space (side2-object) "A side2 Space: a named project workspace.")
(define-presentation-type side2-tab (side2-object) "A side2 Tab: a flat list of shells in a Space.")
(define-presentation-type side2-pane (side2-object) "A shell or editor pane in a side2 Tab.")
(define-presentation-type side2-forwarded-endpoint (side2-endpoint)
  "A side2d on another host, reached through an ssh tunnel.")
(define-presentation-type side2-fleet-endpoint (side2-endpoint)
  "A side2d on another host, reached via local side2d's daemon-owned FleetMesh.")
(define-presentation-type side2-hook (presentation-object)
  "A Lisp function the user registered for a side2 event.")
(define-presentation-type side2-terminal (side2-object) "A side2d terminal session.")
(define-presentation-type side2-buffer (side2-object) "A side2d editor buffer.")
(define-presentation-type side2-agent (side2-object) "The agent status of a side2 terminal session.")
(define-presentation-type side2-prompt (side2-object) "A question an agent is asking the user.")
(define-presentation-type side2-proposal (side2-object) "Edits an agent proposes for a side2d buffer.")
(define-presentation-type side2-hunk (side2-object) "One proposed edit, waiting to be accepted or rejected.")
(define-presentation-type side2-diagnostic (side2-object) "A language-server finding in a side2d buffer.")
(define-presentation-type side2-annotation (side2-object) "A note an agent left on a line of a side2d buffer.")

(defun display-text (text &optional (limit 96))
  "TEXT as one printable line. Line breaks and tabs become spaces and control
characters become ?; the canvas fonts draw the rest of Unicode."
  (let* ((string (if (stringp text) text (princ-to-string text)))
         (clean (map 'string (lambda (ch)
                               (cond ((member ch '(#\Newline #\Return #\Tab)) #\Space)
                                     ((or (<= 32 (char-code ch) 126) (>= (char-code ch) 160)) ch)
                                     (t #\?)))
                     string)))
    (if (> (length clean) limit)
        (concatenate 'string (subseq clean 0 (max 0 (- limit 2))) "..")
        clean)))

(defun agent-state-label (state)
  (ecase state
    (:unknown "--") (:idle "IDLE") (:working "WORKING") (:blocked "BLOCKED") (:exited "EXITED")))

(defun side2-agent-name (agent)
  "Short display name: the harness, or shell for a plain terminal."
  (let ((harness (side2-agent-harness agent)))
    (format nil "~A #~D" (if (plusp (length harness)) (display-text harness 16) "shell")
            (side2-object-id agent))))

(defun side2-pane-label (pane)
  (let ((terminal (side2-pane-terminal pane)) (buffer (side2-pane-buffer pane))
        (name (side2-pane-name pane)))
    (display-text
     (cond ((plusp (length name)) name)
           (terminal
            (let ((agent (side2-terminal-agent terminal)))
              (if agent
                  (format nil "~A  ~A" (side2-agent-name agent)
                          (agent-state-label (side2-session-display-state agent)))
                  (format nil "terminal #~D" (side2-object-id terminal)))))
           (buffer (format nil "edit ~A" (file-namestring (side2-buffer-path buffer))))
           (t (format nil "~(~A~) pane" (side2-pane-kind pane))))
     48)))

(defun side2-buffer-label (buffer)
  (let ((name (file-namestring (side2-buffer-path buffer))))
    (display-text (if (plusp (length name)) name (format nil "buffer #~D" (side2-object-id buffer)))
                  40)))

(defun side2-hunk-name (hunk)
  "Short display name: the proposal's label and the hunk's number in it."
  (let ((label (side2-proposal-label (side2-hunk-proposal hunk))))
    (format nil "~A #~D" (if (plusp (length label)) (display-text label 20) "proposal")
            (1+ (side2-hunk-index hunk)))))

(defun side2-diagnostic-severity-label (diagnostic)
  (case (side2-diagnostic-severity diagnostic)
    (1 "error") (2 "warning") (3 "info") (4 "hint") (t "note")))

(defmethod print-object ((object side2-object) stream)
  (print-unreadable-object (object stream :type t) (format stream "~A" (side2-object-id object))))
(defmethod print-object ((object side2-daemon) stream)
  (print-unreadable-object (object stream :type t) (format stream "~D" (side2-daemon-id object))))
(defmethod print-object ((object side2-hook) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~S ~S~:[~; tripped~]" (side2-hook-name object) (side2-hook-event object)
            (side2-hook-tripped-p object))))
(defmethod print-object ((object side2-endpoint) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~A ~S" (endpoint-name object) (endpoint-state object))))

(defmethod present-object ((object side2-forwarded-endpoint))
  (values 'side2-forwarded-endpoint
          (format nil "#<SIDE2-HOST ~A ~A>" (display-text (endpoint-label object) 32)
                  (endpoint-state object))))
(defmethod present-object ((object side2-fleet-endpoint))
  (values 'side2-fleet-endpoint
          (format nil "#<SIDE2-MESH ~A ~A>" (display-text (endpoint-label object) 32)
                  (endpoint-state object))))
(defmethod present-object ((object side2-endpoint))
  (values 'side2-endpoint
          (format nil "#<SIDE2-ENDPOINT ~A ~A>" (display-text (endpoint-label object) 24)
                  (endpoint-state object))))
(defmethod present-object ((object side2-daemon))
  (values 'side2-daemon (format nil "#<SIDE2-DAEMON ~D rev ~D>" (side2-daemon-id object)
                                (side2-daemon-version object))))
(defmethod present-object ((object side2-space))
  (values 'side2-space (format nil "#<SIDE2-SPACE ~A>" (display-text (side2-space-name object) 32))))
(defmethod present-object ((object side2-tab))
  (values 'side2-tab (format nil "#<SIDE2-TAB ~A>" (display-text (side2-tab-title object) 32))))
(defmethod present-object ((object side2-pane))
  (values 'side2-pane (format nil "#<SIDE2-SHELL ~A>" (side2-pane-label object))))
(defmethod present-object ((object side2-hook))
  (values 'side2-hook (format nil "#<SIDE2-HOOK ~A ~A>" (side2-hook-name object)
                              (side2-hook-event object))))
(defmethod present-object ((object side2-terminal))
  (values 'side2-terminal
          (format nil "#<SIDE2-TERMINAL ~D ~Dx~D~:[ exited~;~]>" (side2-object-id object)
                  (side2-terminal-cols object) (side2-terminal-rows object)
                  (side2-terminal-alive-p object))))
(defmethod present-object ((object side2-buffer))
  (values 'side2-buffer
          (format nil "#<SIDE2-BUFFER ~A~:[~; *~]>"
                  (display-text (file-namestring (side2-buffer-path object)) 32)
                  (side2-buffer-dirty-p object))))
(defmethod present-object ((object side2-proposal))
  (values 'side2-proposal
          (format nil "#<SIDE2-PROPOSAL ~A, ~D hunk~:P>"
                  (display-text (side2-proposal-label object) 24)
                  (length (side2-proposal-hunks object)))))
(defmethod present-object ((object side2-hunk))
  (values 'side2-hunk
          (format nil "#<SIDE2-HUNK ~A~:[ ~(~A~)~;~*~]>" (side2-hunk-name object)
                  (side2-hunk-open-p object) (side2-hunk-status object))))
(defmethod present-object ((object side2-diagnostic))
  (values 'side2-diagnostic
          (format nil "#<SIDE2-DIAGNOSTIC ~A ~D:~D ~A>" (side2-diagnostic-severity-label object)
                  (side2-diagnostic-line object) (side2-diagnostic-column object)
                  (display-text (side2-diagnostic-message object) 28))))
(defmethod present-object ((object side2-annotation))
  (values 'side2-annotation
          (format nil "#<SIDE2-ANNOTATION line ~D ~A>" (side2-annotation-line object)
                  (display-text (side2-annotation-text object) 28))))
(defmethod present-object ((object side2-agent))
  (values 'side2-agent
          (format nil "#<SIDE2-AGENT ~A ~A>" (side2-agent-name object)
                  (agent-state-label (side2-session-display-state object)))))
(defmethod present-object ((object side2-prompt))
  (values 'side2-prompt
          (format nil "#<SIDE2-PROMPT ~D ~A>" (side2-object-id object)
                  (display-text (side2-prompt-question object) 32))))

(defun %line (pane control &rest args)
  (pane-text-line pane (display-text (apply #'format nil control args) 120) :font :mono-small))
(defun %link (pane object)
  (when object
    (multiple-value-bind (ptype label) (present-object object)
      (pane-pill pane label object ptype))))

(defmethod inspect-object ((object side2-endpoint) pane)
  (pane-text-line pane (format nil "SIDE2 ENDPOINT  ~A" (display-text (endpoint-label object) 40))
                  :font :ui-bold)
  (%line pane "SOCKET:  ~A" (endpoint-socket-path object))
  (%line pane "STATE:   ~A~@[  (attempt ~D)~]" (endpoint-state object)
         (and (plusp (endpoint-attempt object)) (endpoint-attempt object)))
  (when (plusp (length (endpoint-message object)))
    (%line pane "DETAIL:  ~A" (endpoint-message object)))
  (%line pane "MODE:    ~A, resize ~A" (endpoint-mode object) (endpoint-resize-policy object))
  (%line pane "CLIENT   ~{~A ~A~^, ~}" (endpoint-counters object))
  (pane-divider pane)
  (%link pane (endpoint-daemon object))
  (pane-pill-row
   pane
   (list (list "[RECONNECT NOW]" object 'presentation-object #x7DCFFFFF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'side2-reconnect object)))
         (list "[RESNAPSHOT]" object 'presentation-object #xBB9AF7FF
               (lambda (h e) (declare (ignore h e)) (invoke-command 'side2-refresh object))))))

(defmethod inspect-object ((object side2-daemon) pane)
  (pane-text-line pane (format nil "SIDE2 DAEMON  ~D" (side2-daemon-id object)) :font :ui-bold)
  (%line pane "PROTOCOL: revision ~D   WORKSPACE: revision ~D" (side2-daemon-version object)
         (side2-daemon-workspace-rev object))
  (%line pane "LIVE:     ~:[no~;yes~]   ~D terminals, ~D buffers, ~D open prompts"
         (side2-daemon-live-p object) (length (side2-daemon-terminals object))
         (length (side2-daemon-buffers object))
         (count-if #'side2-prompt-open-p (side2-daemon-prompts object)))
  (pane-divider pane)
  (%link pane (side2-daemon-endpoint object))
  (dolist (space (side2-daemon-spaces object)) (%link pane space)))

(defmethod inspect-object ((object side2-space) pane)
  (pane-text-line pane (format nil "SIDE2 SPACE  ~A" (display-text (side2-space-name object) 48))
                  :font :ui-bold)
  (%line pane "ID:   ~D~:[~;   (active)~]" (side2-object-id object)
         (= (side2-object-id object)
            (side2-daemon-active-space-id (side2-object-daemon object))))
  (%line pane "CWD:  ~A" (side2-space-cwd object))
  (loop for (key . value) in (side2-space-labels object) do (%line pane "LABEL ~A = ~A" key value))
  (pane-divider pane)
  (dolist (tab (side2-space-tabs object)) (%link pane tab)))

(defmethod inspect-object ((object side2-tab) pane)
  (pane-text-line pane (format nil "SIDE2 TAB  ~A" (display-text (side2-tab-title object) 48))
                  :font :ui-bold)
  (%line pane "ID:   ~D~:[~;   pinned~]" (side2-object-id object) (side2-tab-pinned-p object))
  (pane-divider pane)
  (%link pane (side2-tab-space object))
  (dolist (child (side2-tab-panes object)) (%link pane child)))

(defmethod inspect-object ((object side2-pane) pane)
  (pane-text-line pane (format nil "SIDE2 PANE  ~A" (side2-pane-label object)) :font :ui-bold)
  (%line pane "KIND: ~A~:[~;   (active)~]" (side2-pane-kind object) (side2-pane-active-p object))
  (when (plusp (length (side2-pane-cwd object))) (%line pane "CWD:  ~A" (side2-pane-cwd object)))
  (pane-divider pane)
  (%link pane (side2-pane-tab object))
  (%link pane (side2-pane-terminal object))
  (%link pane (side2-pane-buffer object)))

(defun %action (label object rgba command &rest arguments)
  "A pill-row entry that runs COMMAND on OBJECT and ARGUMENTS."
  (list label object 'presentation-object rgba
        (lambda (h e) (declare (ignore h e)) (apply #'invoke-command command object arguments))))

(defmethod inspect-object :after ((object side2-fleet-endpoint) pane)
  (pane-divider pane)
  (%line pane "MESH PEER: ~A~@[   SSH: ~A~]" (endpoint-fleet-peer-id object)
         (and (plusp (length (endpoint-fleet-ssh object))) (endpoint-fleet-ssh object)))
  (%line pane "TRANSPORT: ~A   RTT: ~D ms   PEER STATE: ~A"
         (if (plusp (length (endpoint-fleet-transport object)))
             (endpoint-fleet-transport object) "mesh")
         (endpoint-rtt-ms object)
         (endpoint-fleet-peer-state object))
  (when (plusp (length (endpoint-fleet-peer-error object)))
    (%line pane "DETAIL:    ~A" (endpoint-fleet-peer-error object)))
  (pane-pill-row pane (list (%action "[RECONNECT PEER]" object #x7DCFFFFF 'reconnect-side2-host)
                            (%action "[REMOVE PEER]" object #xF7768EFF 'disconnect-side2-host))))

(defmethod inspect-object :after ((object side2-forwarded-endpoint) pane)
  (pane-divider pane)
  (%line pane "SSH HOST: ~A" (endpoint-ssh-host object))
  (%line pane "REMOTE:   ~A" (or (endpoint-remote-socket object) "(not given)"))
  (%line pane "TUNNEL:   ~A~@[  (start ~D)~]~:[~;  restarts by itself~]"
         (endpoint-tunnel-state object)
         (and (plusp (endpoint-tunnel-attempts object)) (endpoint-tunnel-attempts object))
         (and (endpoint-managed-p object) (endpoint-auto-reconnect-p object)))
  (when (plusp (length (endpoint-tunnel-message object)))
    (%line pane "          ~A" (endpoint-tunnel-message object)))
  (when (endpoint-managed-p object)
    (pane-pill-row pane (list (%action "[RECONNECT HOST]" object #x7DCFFFFF 'reconnect-side2-host)
                              (%action "[DISCONNECT HOST]" object #xF7768EFF
                                       'disconnect-side2-host)))))

(defmethod inspect-object :after ((object side2-space) pane)
  (pane-pill-row pane (list (%action "[SELECT SPACE]" object #x7DCFFFFF 'select-side2-space)
                            (%action "[+ TAB]" object #x9ECE6AFF 'create-side2-tab))))

(defmethod inspect-object :after ((object side2-tab) pane)
  (pane-divider pane)
  (%line pane "SHELLS: ~D~:[   (not editable)~;~]"
         (length (side2-tab-panes object))
         (side2-tab-editable-p object))
  (pane-pill-row pane (list (%action "[+ SHELL]" object #x9ECE6AFF 'add-side2-shell)
                            (%action "[SELECT TAB]" object #x7DCFFFFF 'select-side2-tab)
                            (%action "[CLOSE TAB]" object #xF7768EFF 'close-side2-tab))))

(defmethod inspect-object :after ((object side2-pane) pane)
  (pane-pill-row pane (list (%action "[+ SHELL]" (side2-pane-tab object) #x9ECE6AFF 'add-side2-shell)
                            (%action "[SELECT SHELL]" object #x7DCFFFFF 'select-side2-shell)
                            (%action "[CLOSE SHELL]" object #xF7768EFF 'close-side2-shell))))

(defmethod inspect-object ((object side2-hook) pane)
  (pane-text-line pane (format nil "SIDE2 HOOK  ~A" (side2-hook-name object)) :font :ui-bold)
  (%line pane "EVENT:  ~S" (side2-hook-event object))
  (when (side2-hook-documentation object)
    (%line pane "DOC:    ~A" (side2-hook-documentation object)))
  (%line pane "RUNS:   ~D   FAULTS: ~D~:[~;   (tripped: its own function is out of service)~]"
         (side2-hook-runs object) (side2-hook-fault-count object) (side2-hook-tripped-p object))
  (when (side2-hook-last-error object) (%line pane "ERROR:  ~A" (side2-hook-last-error object)))
  (pane-pill-row
   pane
   (list (list "[RESET]" object 'presentation-object #x7DCFFFFF
               (lambda (h e) (declare (ignore h e)) (reset-side2-hook (side2-hook-name object))))
         (list "[REMOVE]" object 'presentation-object #xF7768EFF
               (lambda (h e)
                 (declare (ignore h e))
                 (remove-side2-hook (side2-hook-name object)))))))

(defmethod inspect-object ((object side2-terminal) pane)
  (pane-text-line pane (format nil "SIDE2 TERMINAL  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "SIZE:   ~Dx~D   ~:[exited (~D)~;alive~*~]" (side2-terminal-cols object)
         (side2-terminal-rows object) (side2-terminal-alive-p object)
         (side2-terminal-exit-status object))
  (%line pane "FLAGS:  ~:[~;attention ~]~:[~;unread~]" (side2-terminal-attention-p object)
         (side2-terminal-unread-p object))
  (let ((info (side2-terminal-info object)))
    (if info
        (%line pane "ATTACH: observing, ~(~A~)   view ~D line~:P above the tail of ~D"
               (getf info :state) (getf info :offset) (getf info :history))
        (%line pane "ATTACH: not attached (attaching observes; it never resizes the terminal)")))
  (pane-divider pane)
  (%link pane (side2-terminal-agent object))
  (%link pane (side2-terminal-pane object)))

(defmethod inspect-object ((object side2-buffer) pane)
  (pane-text-line pane (format nil "SIDE2 BUFFER  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "PATH:     ~A" (side2-buffer-path object))
  (%line pane "REVISION: ~D   ~:[clean~;modified~]" (side2-buffer-revision object)
         (side2-buffer-dirty-p object))
  (%line pane "TEXT:     ~A"
         (case (side2-buffer-text-state object)
           (:ready (format nil "~D lines, ~D bytes" (side2-buffer-line-count object)
                           (length (side2-buffer-octets object))))
           (:loading "loading")
           (:too-large "too large to review")
           (:missing "side2d has closed this buffer")
           (t "not loaded (open it in the Reviewer)")))
  (%line pane "REVIEW:   ~D pending hunk~:P, ~D diagnostic~:P, ~D annotation~:P"
         (length (side2-buffer-hunks object)) (length (side2-buffer-diagnostics object))
         (length (side2-buffer-annotations object)))
  (pane-divider pane)
  (dolist (proposal (side2-buffer-proposals object)) (%link pane proposal))
  (dolist (diagnostic (side2-buffer-diagnostics object)) (%link pane diagnostic))
  (dolist (annotation (side2-buffer-annotations object)) (%link pane annotation)))

(defmethod inspect-object ((object side2-proposal) pane)
  (pane-text-line pane (format nil "SIDE2 PROPOSAL  #~D" (side2-object-id object)) :font :ui-bold)
  (%line pane "LABEL:  ~A" (side2-proposal-label object))
  (%line pane "HUNKS:  ~D pending" (length (side2-proposal-hunks object)))
  (pane-divider pane)
  (%link pane (side2-proposal-buffer object))
  (dolist (hunk (side2-proposal-hunks object)) (%link pane hunk)))

(defmethod inspect-object ((object side2-hunk) pane)
  (pane-text-line pane (format nil "SIDE2 HUNK  ~A" (side2-hunk-name object)) :font :ui-bold)
  (%line pane "BYTES:   ~D to ~D, replaced by ~D" (side2-hunk-start object)
         (side2-hunk-end object) (length (side2-hunk-replacement object)))
  (%line pane "STATUS:  ~(~A~)~@[   ~A~]" (side2-hunk-status object)
         (and (plusp (length (side2-hunk-note object))) (side2-hunk-note object)))
  (let ((preview (side2-hunk-preview object)))
    (cond (preview
           (%line pane "LINES:   from ~D" (1+ (getf preview :first-line)))
           (pane-divider pane)
           (loop for (text) in (getf preview :old) repeat 12 do (%line pane "- ~A" text))
           (loop for (text) in (getf preview :new) repeat 12 do (%line pane "+ ~A" text)))
          (t (%line pane "LINES:   open the buffer in the Reviewer to see the change"))))
  (pane-divider pane)
  (%link pane (side2-hunk-proposal object))
  (%link pane (side2-hunk-buffer object))
  (when (side2-hunk-open-p object)
    (pane-pill-row
     pane
     (list (list "[ACCEPT HUNK]" object 'presentation-object #x7EE29FFF
                 (lambda (h e) (declare (ignore h e)) (invoke-command 'accept-hunk object)))
           (list "[REJECT HUNK]" object 'presentation-object #xF7768EFF
                 (lambda (h e) (declare (ignore h e)) (invoke-command 'reject-hunk object)))))))

(defmethod inspect-object ((object side2-diagnostic) pane)
  (pane-text-line pane (format nil "SIDE2 DIAGNOSTIC  ~A"
                               (side2-diagnostic-severity-label object))
                  :font :ui-bold)
  (%line pane "AT:  line ~D column ~D to line ~D column ~D" (side2-diagnostic-line object)
         (side2-diagnostic-column object) (side2-diagnostic-end-line object)
         (side2-diagnostic-end-column object))
  (pane-text-line pane (display-text (side2-diagnostic-message object) 200))
  (pane-divider pane)
  (%link pane (side2-diagnostic-buffer object)))

(defmethod inspect-object ((object side2-annotation) pane)
  (pane-text-line pane (format nil "SIDE2 ANNOTATION  line ~D" (side2-annotation-line object))
                  :font :ui-bold)
  (pane-text-line pane (display-text (side2-annotation-text object) 200))
  (pane-divider pane)
  (%link pane (side2-annotation-buffer object)))

(defmethod inspect-object ((object side2-agent) pane)
  (pane-text-line pane (format nil "SIDE2 AGENT  ~A" (side2-agent-name object)) :font :ui-bold)
  (%line pane "STATE:   ~A" (agent-state-label (side2-session-display-state object)))
  (%line pane "DETAIL:  ~A" (side2-agent-detail object))
  (%line pane "SOURCE:  ~A   SEQ: ~D" (side2-agent-source object) (side2-agent-seq object))
  (when (plusp (length (side2-agent-external-session-id object)))
    (%line pane "SESSION: ~A" (side2-agent-external-session-id object)))
  (pane-divider pane)
  (%link pane (side2-agent-terminal object))
  (dolist (prompt (side2-daemon-prompts (side2-object-daemon object)))
    (when (and (side2-prompt-open-p prompt)
               (= (side2-prompt-session-id prompt) (side2-object-id object)))
      (%link pane prompt))))

(defmethod inspect-object ((object side2-prompt) pane)
  (pane-text-line pane (format nil "SIDE2 PROMPT  #~D~@[  ~A~]"
                               (side2-object-id object)
                               (and (plusp (length (side2-prompt-title object)))
                                    (display-text (side2-prompt-title object) 48)))
                  :font :ui-bold)
  (pane-text-line pane (display-text (side2-prompt-question object) 160))
  (when (> (side2-prompt-schema-version object) 1)
    (%line pane "SCHEMA: v~D   QUESTIONS: ~D~:[~;   MULTI-SELECT~]~:[~;   CUSTOM~]"
           (side2-prompt-schema-version object)
           (length (side2-prompt-effective-questions object))
           (side2-prompt-multi-select-p object)
           (side2-prompt-allow-custom-p object)))
  (%line pane "STATUS: ~A~@[   chose ~A~]" (side2-prompt-status object)
         (let ((choice (side2-prompt-choice object)))
           (and choice (<= 0 choice) (nth choice (side2-prompt-options object)))))
  (pane-divider pane)
  (when (eq (side2-prompt-status object) :open)
    (loop for option in (side2-prompt-options object) for index from 0 do
      (let ((choice index))
        (pane-pill pane (format nil "[~D] ~A" (1+ index) (display-text option 60))
                   object 'presentation-object
                   :action-fn (lambda (h e) (declare (ignore h e))
                                (invoke-command 'side2-answer-prompt object choice))))))
  (%link pane (side2-prompt-agent object)))

(define-command side2-answer-prompt ((prompt side2-prompt) (option presentation-object)) ()
  "Answer an agent's question with the option at index OPTION."
  (side2-send-prompt-answer prompt option))

(define-command side2-cancel-prompt ((prompt side2-prompt)) ()
  "Dismiss an agent's question without choosing an option."
  (side2-send-prompt-answer prompt -1))

(define-command side2-reconnect ((endpoint side2-endpoint)) ()
  "Skip the reconnect backoff and try the side2d socket again now. A tunnel
Generix runs for the endpoint is started again first if it is down."
  (when (and (typep endpoint 'side2-forwarded-endpoint) (endpoint-managed-p endpoint)
             (not (%tunnel-alive-p endpoint)))
    (%start-tunnel endpoint))
  (%restart-endpoint endpoint))

(define-command side2-refresh ((endpoint side2-endpoint)) ()
  "Ask side2d for a fresh read-only snapshot of its workspace and agents."
  (%refresh-endpoint endpoint))

(define-command accept-hunk ((hunk side2-hunk)) ()
  "Apply a proposed hunk to its side2d buffer. The buffer is left modified, not saved."
  (side2-resolve-hunk hunk t))

(define-command reject-hunk ((hunk side2-hunk)) ()
  "Discard a proposed hunk without changing the buffer."
  (side2-resolve-hunk hunk nil))

(define-command send-to-side2-agent ((agent side2-agent) (text presentation-object)) ()
  "Paste TEXT into the agent's terminal input. The agent's user presses Enter."
  (side2-send-to-agent agent text))

(define-command open-side2-buffer ((endpoint side2-endpoint) (path presentation-object)) ()
  "Ask side2d to open the file at PATH as a buffer."
  (side2-open-buffer endpoint path))

(define-command attach-side2-terminal ((terminal side2-terminal)) ()
  "Watch a side2d terminal's screen as an observer. It keeps its size."
  (side2-attach-terminal terminal))

(define-command detach-side2-terminal ((terminal side2-terminal)) ()
  "Stop watching a side2d terminal's screen."
  (side2-detach-terminal terminal))

(define-command create-side2-space ((endpoint side2-endpoint) (name presentation-object)) ()
  "Add a Space called NAME to the endpoint's side2d."
  (side2-create-space endpoint name))

(define-command rename-side2-space ((space side2-space) (name presentation-object)) ()
  "Rename a side2 Space."
  (side2-rename-space space name))

(define-command select-side2-space ((space side2-space)) ()
  "Make this the active Space of its side2d. Every side2 window follows."
  (side2-select-space space))

(define-command delete-side2-space ((space side2-space)) ()
  "Delete a side2 Space and its tabs via side2d SpaceDelete."
  (side2-delete-space space))

(define-command close-side2-terminal ((terminal side2-terminal)) ()
  "Kill/close a side2 terminal via side2d TerminalClose."
  (side2-delete-terminal terminal))

(define-command create-side2-tab ((space side2-space)) ()
  "Add a tab with a new shell to a side2 Space."
  (side2-create-tab space))

(define-command select-side2-tab ((tab side2-tab)) ()
  "Make this the active tab of its side2 Space."
  (side2-select-tab tab))

(define-command close-side2-tab ((tab side2-tab)) ()
  "Close a side2 tab. Its terminals keep running."
  (side2-close-tab tab))

(define-command add-side2-shell ((tab side2-tab)) ()
  "Append a new shell to a side2 tab and make it active."
  (side2-add-shell tab))

(define-command select-side2-shell ((pane side2-pane)) ()
  "Select this shell's tab and make this shell the active shell."
  (side2-select-shell pane :select-tab t))

(define-command close-side2-shell ((pane side2-pane)) ()
  "Remove a shell from its side2 tab (or close the tab if it is the sole shell)."
  (side2-close-shell pane))

(define-command focus-side2-pane ((pane side2-pane)) ()
  "Make this the active shell of its side2 tab."
  (side2-focus-pane pane))

(define-command close-side2-pane ((pane side2-pane)) ()
  "Remove a shell from its side2 tab. Its terminal keeps running."
  (side2-close-pane pane))

(define-command reconnect-side2-host ((endpoint side2-endpoint)) ()
  "Start a remote side2d's ssh tunnel or FleetMesh peer afresh and connect to it again."
  (side2-reconnect-remote-host endpoint))

(define-command disconnect-side2-host ((endpoint side2-endpoint)) ()
  "Close the connection to a remote side2d and stop its ssh tunnel or remove its FleetMesh peer."
  (side2-disconnect-remote-host endpoint))
