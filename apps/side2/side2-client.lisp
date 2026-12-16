(in-package #:generix.side2)

;;; side2d companion client.
;;;
;;; build/libgenerix_side2.so owns the socket on a plain pthread and publishes
;;; decoded control-plane events into an off-heap ring. Nothing here runs off
;;; the compositor thread: SIDE2-POLL reads one process-wide pending counter
;;; (no foreign call, no allocation while it is zero) and drains events into
;;; interned CLOS objects. The screens of attached terminals never reach the
;;; Lisp heap: the shim keeps their cells and paints them (section 5b).
;;;
;;; The companion attaches to a terminal only as an observer, which never
;;; resizes it, and never publishes EditorContext. The requests that change
;;; daemon state are each sent once for one user action: PromptAnswer,
;;; BufferResolveHunk, TerminalPaste, BufferOpen, a key or text typed into an
;;; attached terminal, TerminalResize from SIDE2-CLAIM-TERMINAL-SIZE, and the
;;; workspace edits of section 5c (a new Space, tab or pane, a changed layout,
;;; a selected Space or tab). Everything else it sends is a read.
;;;
;;; Section 5d reaches a side2d on another host through an ssh tunnel that
;;; Generix starts and watches. Section 2c is the hook registry that stands in
;;; for side2's Lua hooks, and section 5e pairs side2 Spaces with Generix
;;; Activities when the user turns that on.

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
          side2-terminals-available-p side2-terminal-serial side2-set-wake-callback
          side2-terminal-attached-p side2-attach-terminal side2-detach-terminal
          side2-send-terminal-key side2-send-terminal-text side2-paste-to-terminal
          side2-claim-terminal-size side2-scroll-terminal
          side2-terminal-info side2-terminal-row-text side2-terminal-cell side2-terminal-error
          side2-terminal-geometry side2-terminal-frames side2-paint-terminal
          ghostty-key ghostty-mods keysym-text
          ;; Commands
          accept-hunk reject-hunk send-to-side2-agent open-side2-buffer
          attach-side2-terminal detach-side2-terminal))

;; Spaces, tabs and layouts; remote hosts; hooks; Activity pairing.
(export '(side2-layout-available-p
          side2-split side2-split-tab side2-split-index side2-split-vertical-p
          side2-split-ratio side2-split-first side2-split-second side2-split-label
          side2-tab-nodes side2-tab-node side2-tab-active-leaf side2-tab-active-pane
          side2-tab-editable-p side2-find-space side2-find-tab side2-daemon-active-space
          side2-space-active-tab
          side2-tab-layout side2-layout-split side2-layout-close side2-layout-leaves
          side2-layout-valid-p
          side2-create-space side2-rename-space side2-select-space
          side2-create-tab side2-close-tab side2-select-tab side2-create-terminal
          side2-update-tab-layout side2-split-pane side2-close-pane side2-focus-pane
          side2-set-split
          create-side2-space rename-side2-space select-side2-space
          create-side2-tab close-side2-tab select-side2-tab
          split-side2-pane-right split-side2-pane-down close-side2-pane focus-side2-pane
          flip-side2-split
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
          side2-transcript-available-p
          side2-transcript-find side2-transcript-tail
          side2-transcript-watch side2-transcript-unwatch
          *side2-transcript-listener*
          side2-register-transcript-listener side2-unregister-transcript-listener
          ;; Protocol Rev 7 TerminalRename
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
          side2-upsert-fleet-peer side2-remove-fleet-peer side2-reconnect-fleet-peer))

;;; ---------------------------------------------------------------------------
;;; 1. Foreign interface
;;; ---------------------------------------------------------------------------

(defparameter *shim-abi* 5
  "The shim ABI this file speaks. ABI 2 added buffers, proposals and paste;
ABI 3 added terminal grids, their painter and the wake callback; ABI 4 added
workspace edits; ABI 5 added transcript discovery, tailing and live watching.
An ABI 4 shim still loads cleanly with transcript features gated off.")
(defvar *loaded-abi-version* 0
  "ABI version reported by the currently loaded side2 shim.")
(defconstant +open-minimal+ 1
  "Hydrate with WorkspaceGet + AgentStatusList only (wire probes).")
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

(sb-alien:define-alien-routine ("gx_side2_abi_version" %abi-version) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("gx_side2_built_revision" %built-revision) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("gx_side2_opcode_count" %opcode-count) sb-alien:unsigned-int)
(sb-alien:define-alien-routine ("gx_side2_pending_ptr" %pending-ptr) sb-sys:system-area-pointer)
(sb-alien:define-alien-routine ("gx_side2_open" %open) sb-sys:system-area-pointer
  (socket-path sb-alien:c-string) (client-name sb-alien:c-string)
  (backoff-min-ms sb-alien:int) (backoff-max-ms sb-alien:int) (flags sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_open_fleet_peer" %open-fleet-peer) sb-sys:system-area-pointer
  (socket-path sb-alien:c-string) (peer-id (sb-alien:c-string :external-format :utf-8))
  (client-name sb-alien:c-string)
  (backoff-min-ms sb-alien:int) (backoff-max-ms sb-alien:int) (flags sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_capabilities" %capabilities) (sb-alien:unsigned 64)
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_rtt_ms" %rtt-ms) sb-alien:unsigned-int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_close" %close) sb-alien:void
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_state" %state) sb-alien:int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_next_event" %next-event) sb-alien:int
  (handle sb-sys:system-area-pointer)
  (data sb-sys:system-area-pointer :out) (len sb-alien:unsigned-int :out))
(sb-alien:define-alien-routine ("gx_side2_pop_event" %pop-event) sb-alien:void
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_refresh" %refresh) sb-alien:int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_reconnect_now" %reconnect-now) sb-alien:int
  (handle sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_answer_prompt" %answer-prompt) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (prompt-id (sb-alien:unsigned 64)) (prompt-epoch (sb-alien:unsigned 64))
  (idempotency-key sb-alien:c-string) (option-index sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_resolve_hunk" %resolve-hunk) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (buffer-id (sb-alien:unsigned 64)) (proposal-id (sb-alien:unsigned 64))
  (hunk-index sb-alien:unsigned-int) (accept sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_terminal_paste" %terminal-paste) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64)) (utf8 (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_open_buffer" %open-buffer) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (path (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_space_create" %space-create) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (name (sb-alien:c-string :external-format :utf-8))
  (cwd (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_space_rename" %space-rename) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (space-id (sb-alien:unsigned 64)) (name (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_space_select" %space-select) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (space-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_space_delete" %space-delete) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (space-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_tab_create" %tab-create) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (space-id (sb-alien:unsigned 64)) (title (sb-alien:c-string :external-format :utf-8))
  (nodes sb-sys:system-area-pointer) (count sb-alien:unsigned-int)
  (cwd (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_tab_create_tpl" %tab-create-tpl) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (space-id (sb-alien:unsigned 64)) (title (sb-alien:c-string :external-format :utf-8))
  (nodes sb-sys:system-area-pointer) (count sb-alien:unsigned-int)
  (cwd (sb-alien:c-string :external-format :utf-8))
  (template-name (sb-alien:c-string :external-format :utf-8)))
;; A NIL title is a null pointer: keep the tab's title.
(sb-alien:define-alien-routine ("gx_side2_tab_update" %tab-update) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (tab-id (sb-alien:unsigned 64)) (workspace-rev (sb-alien:unsigned 64))
  (title (sb-alien:c-string :external-format :utf-8)) (pinned sb-alien:int)
  (active-leaf sb-alien:unsigned-int)
  (nodes sb-sys:system-area-pointer) (count sb-alien:unsigned-int)
  (cwd (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_tab_update_tpl" %tab-update-tpl) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (tab-id (sb-alien:unsigned 64)) (workspace-rev (sb-alien:unsigned 64))
  (title (sb-alien:c-string :external-format :utf-8)) (pinned sb-alien:int)
  (active-leaf sb-alien:unsigned-int)
  (nodes sb-sys:system-area-pointer) (count sb-alien:unsigned-int)
  (cwd (sb-alien:c-string :external-format :utf-8))
  (template-name (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_tab_close" %tab-close) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (tab-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_tab_select" %tab-select) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (space-id (sb-alien:unsigned 64)) (tab-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_terminal_create" %terminal-create) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (cols sb-alien:unsigned-int) (rows sb-alien:unsigned-int)
  (cwd (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_terminal_create_argv" %terminal-create-argv) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (cols sb-alien:unsigned-int) (rows sb-alien:unsigned-int)
  (cwd (sb-alien:c-string :external-format :utf-8))
  (argv sb-sys:system-area-pointer) (argc sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_terminal_close" %terminal-close) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64)) (signal sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_terminal_clear_flags" %terminal-clear-flags) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_terminal_rename" %terminal-rename) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64))
  (name (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_image_fetch" %image-fetch) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (path (sb-alien:c-string :external-format :utf-8))
  (cwd (sb-alien:c-string :external-format :utf-8))
  (max-bytes sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_fleet_peers_list" %fleet-peers-list) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_fleet_peer_upsert" %fleet-peer-upsert) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (id (sb-alien:c-string :external-format :utf-8))
  (label (sb-alien:c-string :external-format :utf-8))
  (ssh (sb-alien:c-string :external-format :utf-8))
  (auto-connect sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_fleet_peer_remove" %fleet-peer-remove) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (id (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_fleet_peer_reconnect" %fleet-peer-reconnect) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (id (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_watch_buffer" %watch-buffer) sb-alien:int
  (handle sb-sys:system-area-pointer) (buffer-id (sb-alien:unsigned 64)) (on sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_transcript_find" %transcript-find) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64))
  (harness (sb-alien:c-string :external-format :utf-8))
  (cwd (sb-alien:c-string :external-format :utf-8))
  (external-session-id (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_transcript_tail" %transcript-tail) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (path (sb-alien:c-string :external-format :utf-8))
  (offset (sb-alien:unsigned 64)) (max-bytes sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_transcript_watch" %transcript-watch) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (path (sb-alien:c-string :external-format :utf-8))
  (offset (sb-alien:unsigned 64)) (max-bytes sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_transcript_unwatch" %transcript-unwatch) sb-alien:int
  (handle sb-sys:system-area-pointer) (request-id (sb-alien:unsigned 64))
  (path (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_term_serial_ptr" %term-serial-ptr)
    sb-sys:system-area-pointer)
(sb-alien:define-alien-routine ("generix_side2_set_wake_callback" %set-wake-callback)
    sb-alien:void
  (handle sb-sys:system-area-pointer) (callback sb-sys:system-area-pointer)
  (user sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_terminal_attach" %terminal-attach) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64)) (on sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_terminal_key" %terminal-key) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (key sb-alien:unsigned-int) (action sb-alien:unsigned-int) (mods sb-alien:unsigned-int)
  (utf8 (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_side2_terminal_input" %terminal-input) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (bytes sb-sys:system-area-pointer) (len sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_terminal_resize" %terminal-resize) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (cols sb-alien:unsigned-int) (rows sb-alien:unsigned-int)
  (cell-w sb-alien:unsigned-int) (cell-h sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_terminal_resize_request" %terminal-resize-request) sb-alien:int
  (handle sb-sys:system-area-pointer) (request (sb-alien:unsigned 64))
  (session-id (sb-alien:unsigned 64))
  (cols sb-alien:unsigned-int) (rows sb-alien:unsigned-int)
  (cell-w sb-alien:unsigned-int) (cell-h sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_term_scroll" %term-scroll) (sb-alien:signed 64)
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (mode sb-alien:int) (amount (sb-alien:signed 64)))
(sb-alien:define-alien-routine ("gx_side2_term_info" %term-info) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (out sb-sys:system-area-pointer))
(sb-alien:define-alien-routine ("gx_side2_term_error" %term-error) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_term_row_text" %term-row-text) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (row sb-alien:unsigned-int) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_term_cell" %term-cell) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (row sb-alien:unsigned-int) (column sb-alien:unsigned-int)
  (out sb-sys:system-area-pointer))
;; The canvas, view and rectangle are passed as addresses: a fixnum argument
;; allocates nothing, where a fresh pointer object would on every frame.
(sb-alien:define-alien-routine ("generix_side2_paint_terminal" %paint-terminal) sb-alien:int
  (handle sb-sys:system-area-pointer) (session-id (sb-alien:unsigned 64))
  (bgra (sb-alien:unsigned 64)) (canvas-w sb-alien:int) (canvas-h sb-alien:int)
  (view (sb-alien:unsigned 64)) (full sb-alien:int) (out-rect (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_side2_counter" %counter) (sb-alien:unsigned 64)
  (handle sb-sys:system-area-pointer) (which sb-alien:int))
(sb-alien:define-alien-routine ("gx_side2_fixture" %fixture) sb-alien:int
  (name sb-alien:c-string) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_side2_frame_to_event" %frame-to-event) sb-alien:int
  (frame sb-sys:system-area-pointer) (len sb-alien:unsigned-int)
  (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))

(declaim (type (or null sb-sys:system-area-pointer) *pending-sap* *term-serial-sap* *grid-serial-sap*))
(defvar *pending-sap* nil
  "Address of the shim's atomic count of unread events, or NIL without the shim.")
(defvar *term-serial-sap* nil
  "Address of the shim's terminal change counter, or NIL without a terminal-capable shim.")
(defvar *grid-serial-sap* nil
  "Address of the standalone C ABI grid adapter's change counter, or NIL when not loaded.")
(defvar *cl-side2-endpoints* nil
  "Active SIDE2-CL-ENDPOINT instances polled on the compositor thread.")

(declaim (ftype (function (t) boolean) side2-cl-endpoint-p side2-cl-terminal-p)
         (ftype (function () t) %poll-cl-side2-endpoints)
         (ftype (function (&key (:socket-path t) (:name t) (:endpoint t) (:transport t)
                                (:protocol t) (:binary-frames-p t)) t)
                %connect-cl-side2-endpoint)
         (ftype (function (t) t) %disconnect-cl-side2-endpoint %cl-attach-terminal %cl-detach-terminal
                %cl-terminal-grid %cl-terminal-frames side2-grid-info)
         (ftype (function (t) (values fixnum fixnum fixnum fixnum fixnum)) %cl-terminal-geometry)
         (ftype (function (t t t t t t t t) t) %cl-paint-terminal)
         (ftype (function (t t) t) side2-grid-read-text %cl-send-terminal-text %cl-clear-terminal-flags)
         (ftype (function (t t &optional t) t) side2-grid-scroll)
         (ftype (function (t t t) t) side2-grid-read-cell %cl-paste-to-terminal %cl-send-prompt-answer)
         (ftype (function (t t t t) t) %cl-send-terminal-key %cl-claim-terminal-size))
(defvar *library-loaded* nil)
(defvar *library-problem* "side2 client library not loaded"
  "Why the shim is unavailable, for display.")

(defvar *library-lock* (sb-thread:make-mutex :name "Side2 library and wake callback"))
(defvar *wake-function-address* 0)
(defvar *wake-user-address* 0)
(defun %install-global-wake ()
  (when (sb-sys:find-foreign-symbol-address "generix_side2_set_wake_callback")
    (%set-wake-callback (sb-sys:int-sap 0) (sb-sys:int-sap *wake-function-address*)
                        (sb-sys:int-sap *wake-user-address*))
    t))

(defun %library-candidates ()
  (remove nil
          (list (sb-posix:getenv "GENERIX_SIDE2_LIBRARY")
                "build/libgenerix_side2.so"
                (ignore-errors
                 (namestring (asdf:system-relative-pathname :generix "build/libgenerix_side2.so"))))))

(defun load-side2-library (&optional path)
  "Load the optional side2 shim once. Returns T when it is usable; a host
without a side2 checkout simply has no shim and Generix runs without it."
  (sb-thread:with-mutex (*library-lock*)
    (or *library-loaded*
        (dolist (candidate (if path (list path) (%library-candidates))
                           (progn (setf *library-problem*
                                        "libgenerix_side2.so is not built (make side2 needs a side2 checkout)")
                                  nil))
          (let ((file (probe-file candidate)))
            (when file
              (return
                (handler-case
                    (progn
                      (sb-alien:load-shared-object (namestring file) :dont-save t)
                      (let ((abi (%abi-version)))
                        (unless (<= 4 abi *shim-abi*)
                          (error "shim ABI ~D, expected 4..~D; rebuild with make side2"
                                 abi *shim-abi*))
                        (%install-global-wake)
                        (setf *loaded-abi-version* abi
                              *library-problem* nil
                              *pending-sap* (%pending-ptr)
                              *library-loaded* t)))
                  (error (c)
                    (setf *library-problem* (format nil "~A" c))
                    nil)))))))))

(defun side2-available-p () (and *library-loaded* t))

(defun side2-reviewer-available-p ()
  "True when the loaded shim can read buffers and proposals. An image that
loaded the first shim keeps it until Generix restarts."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_watch_buffer")))))

(defun side2-layout-available-p ()
  "True when the loaded shim can edit Spaces, tabs and layouts. An image that
loaded an older shim keeps it until Generix restarts."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_tab_update")))))

(defun side2-transcript-available-p ()
  "True when the loaded shim speaks ABI 5+ transcript requests (TranscriptFind,
TranscriptTail, TranscriptWatch, TranscriptUnwatch)."
  (and *library-loaded*
       (>= *loaded-abi-version* 5)
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_transcript_watch")))))

(defun side2-terminal-rename-available-p (&optional daemon)
  "True when the loaded shim exports gx_side2_terminal_rename, and (when DAEMON
is supplied) DAEMON is live and speaks protocol revision >= 7."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_terminal_rename")))
       (or (null daemon)
           (and (side2-daemon-live-p daemon)
                (>= (side2-daemon-version daemon) +terminal-rename-revision+)))))

(defun side2-delete-available-p ()
  "True when the loaded shim exports gx_side2_space_delete and gx_side2_terminal_close."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_space_delete")))
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_terminal_close")))))

(defun side2-clear-flags-available-p ()
  "True when the loaded shim exports gx_side2_terminal_clear_flags."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_terminal_clear_flags")))))

(defun side2-image-fetch-available-p (&optional daemon)
  "True when the loaded shim exports gx_side2_image_fetch, and (when DAEMON is
supplied) DAEMON is live and speaks protocol revision >= 6."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_image_fetch")))
       (or (null daemon)
           (and (side2-daemon-live-p daemon)
                (>= (side2-daemon-version daemon) +image-fetch-revision+)))))

(defun side2-fleet-mesh-available-p (&optional endpoint)
  "True when the loaded shim supports daemon-owned FleetMesh, and (when ENDPOINT
is supplied) ENDPOINT is connected and negotiated WireCapFleetMesh."
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_open_fleet_peer")))
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_fleet_peer_upsert")))
       (or (null endpoint)
           (and (eq (endpoint-state endpoint) :connected)
                (endpoint-has-capability-p endpoint +wire-cap-fleet-mesh+)))))

(defvar *side2-terminal-unread-cleared-hook* nil
  "Optional callback (lambda (terminal)) invoked when a live TerminalStatusUpdate
clears a terminal's unread/attention flags (e.g. read remotely in cadrlet).")

(defun %terminal-argv-available-p ()
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_terminal_create_argv")))))

(defun %tab-tpl-available-p ()
  (and *library-loaded*
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_tab_create_tpl")))
       (not (null (sb-sys:find-foreign-symbol-address "gx_side2_tab_update_tpl")))))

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

(defun %call-with-c-argv (argv fn)
  "Marshal a list of UTF-8 strings ARGV into a temporary C char** array and invoke FN with (SAP COUNT)."
  (let ((n (length argv)))
    (if (zerop n)
        (funcall fn (sb-sys:int-sap 0) 0)
        (let ((ptrs (sb-alien:make-alien sb-sys:system-area-pointer n))
              (bufs nil))
          (unwind-protect
               (progn
                 (loop for s in argv
                       for i from 0
                       do (let* ((octets (sb-ext:string-to-octets s :external-format :utf-8 :null-terminate t))
                                 (len (length octets))
                                 (buf (sb-alien:make-alien (sb-alien:unsigned 8) len))
                                 (sap (sb-alien:alien-sap buf)))
                            (push buf bufs)
                            (dotimes (j len)
                              (setf (sb-sys:sap-ref-8 sap j) (aref octets j)))
                            (setf (sb-alien:deref ptrs i) sap)))
                 (funcall fn (sb-alien:alien-sap ptrs) n))
            (dolist (b bufs) (sb-alien:free-alien b))
            (sb-alien:free-alien ptrs))))))

(defun side2-protocol-info ()
  "Describe the side2 protocol the shim was compiled against."
  (if (load-side2-library)
      (list :available t :abi (%abi-version) :revision (%built-revision)
            :opcode-count (%opcode-count))
      (list :available nil :problem *library-problem*)))

(defun default-socket-path ()
  "The socket side2d listens on, resolved the way side2 itself resolves it."
  (let ((explicit (sb-posix:getenv "SIDE2_SOCKET"))
        (runtime (sb-posix:getenv "XDG_RUNTIME_DIR")))
    (cond ((and explicit (plusp (length explicit))) explicit)
          ((and runtime (plusp (length runtime))) (format nil "~A/side2/side2d.sock" runtime))
          (t "/tmp/side2/side2d.sock"))))

;;; ---------------------------------------------------------------------------
;;; 2. Object model
;;; ---------------------------------------------------------------------------

(defclass side2-endpoint ()
  ((name :initarg :name :initform "local" :reader endpoint-name)
   (socket-path :initarg :socket-path :reader endpoint-socket-path)
   (client-name :initarg :client-name :initform "generix" :reader endpoint-client-name)
   ;; :companion never publishes EditorContext; side2d keeps one slot for it.
   (mode :initarg :mode :initform :companion :reader endpoint-mode)
   ;; Policy for a future terminal attach. :observer never sends TerminalResize.
   (resize-policy :initarg :resize-policy :initform :observer :reader endpoint-resize-policy)
   (handle :initform nil :accessor endpoint-handle)
   (state :initform :closed :accessor endpoint-state)
   (message :initform "" :accessor endpoint-message)
   (attempt :initform 0 :accessor endpoint-attempt)
   (retry-ms :initform 0 :accessor endpoint-retry-ms)
   (synced :initform nil :accessor endpoint-synced-p)
   (daemon :initform nil :accessor endpoint-daemon)
   (next-request :initform 0 :accessor endpoint-next-request)
   (continuations :initform (make-hash-table) :reader endpoint-continuations)
   (decode-faults :initform 0 :accessor endpoint-decode-faults)
   (capabilities :initform 0 :accessor endpoint-capabilities)
   (fleet-peers :initform nil :accessor endpoint-fleet-peers))
  (:documentation "One way to reach a side2d. The base class is a Unix socket on this host."))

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

(defclass side2-fleet-endpoint (side2-endpoint)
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
  "Latest measured heartbeat RTT in ms for ENDPOINT (0 if not yet measured). Allocates nothing."
  (let* ((handle (and endpoint (endpoint-handle endpoint)))
         (live (if (and handle *library-loaded*
                        (sb-sys:find-foreign-symbol-address "gx_side2_rtt_ms"))
                   (%rtt-ms handle)
                   0)))
    (if (and (zerop live) (typep endpoint 'side2-fleet-endpoint))
        (endpoint-fleet-peer-rtt-ms endpoint)
        live)))

(defclass side2-forwarded-endpoint (side2-endpoint)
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
   (next-retry :initform 0 :accessor endpoint-next-retry)
   (liveness-countdown :initform 0 :accessor endpoint-liveness-countdown))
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
   (tabs :initform nil :accessor side2-space-tabs)
   (labels :initform nil :accessor side2-space-labels)))

(defclass side2-tab (side2-object)
  ((space :initform nil :accessor side2-tab-space)
   (title :initform "" :accessor side2-tab-title)
   (pinned :initform nil :accessor side2-tab-pinned-p)
   (panes :initform nil :accessor side2-tab-panes)
   (labels :initform nil :accessor side2-tab-labels)
   ;; The split tree as side2d holds it: a vector indexed by node number whose
   ;; elements are SIDE2-SPLIT or SIDE2-PANE objects (NIL for a node the root
   ;; does not reach). Node 0 is the root.
   (nodes :initform #() :accessor side2-tab-nodes)
   (active-leaf :initform 0 :accessor side2-tab-active-leaf)
   (tree-p :initform nil :accessor side2-tab-tree-p)))

(defclass side2-split (side2-object)
  ((tab :initform nil :accessor side2-split-tab)
   (index :initform 0 :accessor side2-split-index)
   ;; True for a vertical divider: the two children sit side by side.
   (vertical :initform nil :accessor side2-split-vertical-p)
   ;; The first child's share of the split, in thousandths (50 to 950).
   (ratio :initform 500 :accessor side2-split-ratio)
   (first :initform 0 :accessor side2-split-first)
   (second :initform 0 :accessor side2-split-second))
  (:documentation "A split node of a tab's layout. Its id is (tab-id . node index)."))

(defclass side2-pane (side2-object)
  ((tab :initform nil :accessor side2-pane-tab)
   (index :initform 0 :accessor side2-pane-index)
   (kind :initform :terminal :accessor side2-pane-kind)
   (terminal :initform nil :accessor side2-pane-terminal)
   (buffer :initform nil :accessor side2-pane-buffer)
   (name :initform "" :accessor side2-pane-name)
   (harness :initform "" :accessor side2-pane-harness)
   (cwd :initform "" :accessor side2-pane-cwd)
   (active :initform nil :accessor side2-pane-active-p)))

(defclass side2-terminal (side2-object)
  ((cols :initform 0 :accessor side2-terminal-cols)
   (rows :initform 0 :accessor side2-terminal-rows)
   (alive :initform t :accessor side2-terminal-alive-p)
   (exit-status :initform -1 :accessor side2-terminal-exit-status)
   (attention :initform nil :accessor side2-terminal-attention-p)
   (unread :initform nil :accessor side2-terminal-unread-p)
   ;; True while the shim or C ABI grid adapter keeps this terminal's screen (section 5b).
   (attached :initform nil :accessor side2-terminal-attached-p)
   ;; side2.v2 lifecycle state: :active, :exited, :detached, or :removed.
   (lifecycle :initform :active :accessor side2-terminal-lifecycle)
   ;; Last protocol pane_name observed for this terminal across WorkspaceState updates.
   (last-pane-name :initform "" :accessor %terminal-last-pane-name)))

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
   ;; :open, :answering, or the daemon's final status string.
   (status :initform :open :accessor side2-prompt-status)
   (choice :initform nil :accessor side2-prompt-choice)))

(defvar *endpoints* nil "Endpoints with a live shim connection, oldest first.")
(defvar *daemons* (make-hash-table) "Daemon id -> SIDE2-DAEMON, kept across reconnects.")
(declaim (type fixnum *model-generation*))
(defvar *model-generation* 0 "Bumped whenever the object model changes.")
(defvar *side2-event-hook* nil
  "Function designator called on the compositor thread as (KIND OBJECT) for
:agent-blocked, :prompt-opened, :prompt-resolved and :link.")
(defvar *side2-pane-name-hook* nil
  "Optional function designator called on the compositor thread as
(TERMINAL OLD-NAME NEW-NAME) when a workspace snapshot changes a terminal's
protocol pane_name.")

(defun side2-endpoints () (copy-list *endpoints*))
(defun side2-model-generation () *model-generation*)
(defun side2-daemons ()
  "Daemons of the configured endpoints, in endpoint order."
  (loop for endpoint in *endpoints*
        when (endpoint-daemon endpoint) collect (endpoint-daemon endpoint)))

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
(defun %lookup (daemon class id) (gethash (cons class id) (%daemon-tables daemon)))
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
(defun side2-prompt-agent (prompt)
  (side2-find-agent (side2-object-daemon prompt) (side2-prompt-session-id prompt)))
(defun side2-prompt-open-p (prompt) (member (side2-prompt-status prompt) '(:open :answering)))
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

(defun side2-agent-summary ()
  "Values: blocked, working, idle agents, open prompts, and the link state of the
first endpoint (:none without one). Unknown and exited sessions are not counted."
  (let ((blocked 0) (working 0) (idle 0))
    (dolist (agent (side2-all-agents))
      (case (side2-agent-state agent)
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

;;; ---------------------------------------------------------------------------
;;; 3. Event records
;;; ---------------------------------------------------------------------------

(define-condition side2-decode-error (error)
  ((detail :initarg :detail :reader decode-error-detail))
  (:report (lambda (c s) (format s "Malformed side2 event: ~A" (decode-error-detail c)))))

(defstruct (reader (:constructor make-reader (octets)))
  (octets nil :type (simple-array (unsigned-byte 8) (*)))
  (pos 0 :type fixnum))

(defun rd-bytes (r n)
  (let ((start (reader-pos r)))
    (when (> (+ start n) (length (reader-octets r)))
      (error 'side2-decode-error :detail "truncated record"))
    (setf (reader-pos r) (+ start n))
    start))
(defun rd-u8 (r) (aref (reader-octets r) (rd-bytes r 1)))
(defun rd-flag (r) (/= 0 (rd-u8 r)))
(defun rd-uint (r n)
  (let ((start (rd-bytes r n)) (octets (reader-octets r)) (value 0))
    (dotimes (i n value)
      (setf value (logior value (ash (aref octets (+ start i)) (* 8 i)))))))
(defun rd-u32 (r) (rd-uint r 4))
(defun rd-u64 (r) (rd-uint r 8))
(defun rd-i32 (r) (let ((v (rd-u32 r))) (if (logbitp 31 v) (- v (ash 1 32)) v)))
(defun rd-string (r)
  (let* ((n (rd-u32 r)) (start (rd-bytes r n)))
    (sb-ext:octets-to-string (reader-octets r) :start start :end (+ start n)
                             :external-format '(:utf-8 :replacement #\?))))
(defun rd-octets (r)
  (let* ((n (rd-u32 r)) (start (rd-bytes r n)))
    (subseq (reader-octets r) start (+ start n))))
(defun rd-count (r)
  (let ((n (rd-u32 r)))
    (when (> n (length (reader-octets r))) (error 'side2-decode-error :detail "implausible count"))
    n))
(defun rd-list (r item) (loop repeat (rd-count r) collect (funcall item r)))
(defun rd-labels (r) (rd-list r (lambda (r) (let ((key (rd-string r))) (cons key (rd-string r))))))

(defparameter *event-kinds*
  #(nil :state :terminals :buffers :workspace :agents :prompts :prompt-result
    :terminal-status :buffer :error :ack :synced :reply
    :buffer-text :buffer-delta :highlights :proposals :diagnostics :annotations :object :overflow
    :transcript-path :transcript-chunk :transcript-update
    :fleet-peers :image-data :capabilities))
(defparameter *fleet-peer-states* #(:disconnected :connecting :connected :reconnecting))
(defparameter *object-kinds* #(nil :space :tab :terminal))
(defparameter *highlight-kinds*
  #(:keyword :type :function :string :comment :number :operator :property :constant))
(defparameter *link-states* #(:disconnected :connecting :connected :version-mismatch :closed))
(defparameter *agent-states* #(:unknown :idle :working :blocked :exited))
(defparameter *pane-kinds* #(:terminal :editor :custom))
(defun %enum (table index) (if (< index (length table)) (aref table index) :unknown))

(defun decode-event (octets)
  "Turn one shim event record into a plist. Pure: it touches no model state."
  (let* ((r (make-reader octets))
         (kind (%enum *event-kinds* (rd-u32 r)))
         (flags (rd-u32 r))
         (request (rd-u64 r)))
    (flet ((agent (r)
             (list :session-id (rd-u64 r) :state (%enum *agent-states* (rd-u32 r))
                   :seq (rd-u64 r) :harness (rd-string r) :detail (rd-string r)
                   :source (rd-string r) :external-session-id (rd-string r)))
           (prompt (r)
             (list :daemon-id (rd-u64 r) :session-id (rd-u64 r) :prompt-id (rd-u64 r)
                   :epoch (rd-u64 r) :question (rd-string r)
                   :options (rd-list r #'rd-string))))
      (list* :kind kind :full (logbitp 0 flags) :request request
             (ecase kind
               (:overflow nil)
               (:state (list :state (%enum *link-states* (rd-u32 r)) :attempt (rd-u32 r)
                             :retry-ms (rd-u32 r) :version (rd-u32 r)
                             :daemon-id (rd-u64 r) :message (rd-string r)))
               (:terminals
                (list :items (rd-list r (lambda (r)
                                          (list :id (rd-u64 r) :cols (rd-u32 r) :rows (rd-u32 r)
                                                :alive (rd-flag r) :exit-status (rd-i32 r))))))
               (:buffers
                (list :items (rd-list r (lambda (r)
                                          (list :id (rd-u64 r) :revision (rd-u64 r)
                                                :dirty (rd-flag r) :path (rd-string r))))))
               (:workspace
                (list :revision (rd-u64 r) :active-space-id (rd-u64 r)
                      :spaces
                      (rd-list r (lambda (r)
                                   (list :id (rd-u64 r) :active-tab-id (rd-u64 r)
                                         :name (rd-string r) :cwd (rd-string r)
                                         :tab-order (rd-list r #'rd-u64) :labels (rd-labels r))))
                      :tabs
                      (rd-list r (lambda (r)
                                   (list :id (rd-u64 r) :space-id (rd-u64 r) :title (rd-string r)
                                         :pinned (rd-flag r) :active-leaf (rd-u32 r)
                                         :labels (rd-labels r)
                                         :nodes
                                         (rd-list r (lambda (r)
                                                      (list :split (rd-flag r) :vertical (rd-flag r)
                                                            :ratio (rd-u32 r) :first (rd-u32 r)
                                                            :second (rd-u32 r)
                                                            :pane-kind (%enum *pane-kinds* (rd-u8 r))
                                                            :session-id (rd-u64 r)
                                                            :buffer-id (rd-u64 r)
                                                            :name (rd-string r)
                                                            :harness (rd-string r)
                                                            :external-session-id (rd-string r)
                                                            :cwd (rd-string r)))))))))
               (:agents (list :items (rd-list r #'agent)))
               (:prompts (list :items (rd-list r #'prompt)))
               (:prompt-result (list :prompt-id (rd-u64 r) :epoch (rd-u64 r)
                                     :option (rd-i32 r) :status (rd-string r)))
               (:terminal-status (list :session-id (rd-u64 r) :attention (rd-flag r)
                                       :unread (rd-flag r) :alive (rd-flag r)
                                       :exit-status (rd-i32 r)))
               (:buffer (list :id (rd-u64 r) :revision (rd-u64 r) :dirty (rd-flag r)))
               (:error (list :code (rd-u32 r) :message (rd-string r)))
               ((:ack :synced) nil)
               (:reply (list :opcode (rd-u32 r)))
               ;; What a create or update request made: a Space, a tab or a terminal.
               (:object (list :what (%enum *object-kinds* (rd-u32 r)) :id (rd-u64 r)))
               (:buffer-text
                (list :id (rd-u64 r) :revision (rd-u64 r) :dirty (rd-flag r) :cursor (rd-u64 r)
                      :path (rd-string r) :text (rd-octets r)
                      :truncated (logbitp 1 flags) :missing (logbitp 2 flags)))
               (:buffer-delta
                (list :id (rd-u64 r) :revision (rd-u64 r) :dirty (rd-flag r)
                      :start (rd-u64 r) :end (rd-u64 r) :replacement (rd-octets r)))
               (:highlights
                (list :id (rd-u64 r) :revision (rd-u64 r)
                      ;; Flat (start end kind) triples: a large file has many.
                      :spans (let* ((n (rd-count r)) (spans (make-array (* 3 n))))
                               (dotimes (i n spans)
                                 (setf (svref spans (* 3 i)) (rd-u32 r)
                                       (svref spans (+ 1 (* 3 i))) (rd-u32 r)
                                       (svref spans (+ 2 (* 3 i)))
                                       (%enum *highlight-kinds* (rd-u8 r)))))))
               (:proposals
                (list :id (rd-u64 r)
                      :items
                      (rd-list r (lambda (r)
                                   (list :proposal-id (rd-u64 r) :label (rd-string r)
                                         :hunks
                                         (rd-list r (lambda (r)
                                                      (list :start (rd-u64 r) :end (rd-u64 r)
                                                            :index (rd-u32 r)
                                                            :replacement (rd-octets r)))))))))
               (:diagnostics
                (list :id (rd-u64 r)
                      :items (rd-list r (lambda (r)
                                          (list :line (rd-u32 r) :column (rd-u32 r)
                                                :end-line (rd-u32 r) :end-column (rd-u32 r)
                                                :severity (rd-u32 r) :message (rd-string r))))))
               (:annotations
                (list :id (rd-u64 r)
                      :items (rd-list r (lambda (r) (list :line (rd-u32 r) :text (rd-string r))))))
               (:transcript-path
                (list :path (rd-string r) :harness (rd-string r)
                      :external-session-id (rd-string r)))
               (:transcript-chunk
                (list :next-offset (rd-u64 r) :file-size (rd-u64 r) :data (rd-string r)
                      :truncated (logbitp 1 flags)))
               (:transcript-update
                (list :next-offset (rd-u64 r) :file-size (rd-u64 r) :path (rd-string r)
                      :data (rd-string r) :truncated (logbitp 1 flags)))
               (:fleet-peers
                (list :peers
                      (rd-list r (lambda (r)
                                   (list :id (rd-string r) :label (rd-string r) :ssh (rd-string r)
                                         :state (%enum *fleet-peer-states* (rd-u32 r))
                                         :error (rd-string r) :active-target (rd-string r)
                                         :transport (rd-string r) :rtt-ms (rd-u32 r)
                                         :daemon-id (rd-u64 r) :protocol-version (rd-u32 r)
                                         :capabilities (rd-u64 r))))))
               (:image-data
                (list :path (rd-string r) :mime-type (rd-string r)
                      :octets (rd-octets r) :mtime-ms (rd-u64 r)))
               (:capabilities
                (list :capabilities (rd-u64 r) :current-event-seq (rd-u64 r)
                      :oldest-event-seq (rd-u64 r) :replay-gap (rd-flag r))))))))

(defun %copy-foreign (sap length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))))
    (when (plusp length)
      (sb-kernel:copy-ub8-from-system-area sap 0 octets 0 length))
    octets))

(defun side2-wire-fixture (name)
  "Bytes of the named sample message, produced by side2's own encoder, or NIL."
  (when (load-side2-library)
    (let* ((cap 4096) (buffer (sb-alien:make-alien (sb-alien:unsigned 8) cap)))
      (unwind-protect
           (let ((n (%fixture name (sb-alien:alien-sap buffer) cap)))
             (when (plusp n) (%copy-foreign (sb-alien:alien-sap buffer) n)))
        (sb-alien:free-alien buffer)))))

(defun side2-decode-frame (frame)
  "Decode one complete wire frame (length prefix included) with side2's decoder
and return the event plist, :IGNORED for traffic the companion skips, or
:MALFORMED."
  (when (load-side2-library)
    (let* ((cap 65536) (n (length frame))
           (in (sb-alien:make-alien (sb-alien:unsigned 8) (max 1 n)))
           (out (sb-alien:make-alien (sb-alien:unsigned 8) cap)))
      (unwind-protect
           (progn
             (dotimes (i n) (setf (sb-sys:sap-ref-8 (sb-alien:alien-sap in) i) (aref frame i)))
             (let ((got (%frame-to-event (sb-alien:alien-sap in) n (sb-alien:alien-sap out) cap)))
               (cond ((plusp got) (decode-event (%copy-foreign (sb-alien:alien-sap out) got)))
                     ((zerop got) :ignored)
                     (t :malformed))))
        (sb-alien:free-alien in)
        (sb-alien:free-alien out)))))

;;; ---------------------------------------------------------------------------
;;; 4. Applying events (compositor thread)
;;; ---------------------------------------------------------------------------

(defun %fail-continuations (endpoint reason)
  (let ((pending nil))
    (maphash (lambda (id fn) (push (cons id fn) pending)) (endpoint-continuations endpoint))
    (clrhash (endpoint-continuations endpoint))
    (dolist (entry pending)
      (handler-case (funcall (cdr entry) (list :kind :disconnected :message reason))
        (error (c) (format *error-output* "~&[generix.side2] continuation: ~A~%" c))))))

(defun %apply-state (endpoint event)
  (let ((state (getf event :state)) (previous (endpoint-state endpoint)))
    (setf (endpoint-state endpoint) state
          (endpoint-message endpoint) (getf event :message)
          (endpoint-attempt endpoint) (getf event :attempt)
          (endpoint-retry-ms endpoint) (getf event :retry-ms))
    (if (eq state :connected)
        (let* ((id (getf event :daemon-id))
               (daemon (or (gethash id *daemons*)
                           (setf (gethash id *daemons*)
                                 (make-instance 'side2-daemon :id id :endpoint endpoint)))))
          (setf (side2-daemon-endpoint daemon) endpoint
                (side2-daemon-version daemon) (getf event :version)
                (endpoint-daemon endpoint) daemon
                (endpoint-synced-p endpoint) nil))
        (progn
          (setf (endpoint-synced-p endpoint) nil
                (endpoint-capabilities endpoint) 0)
          (%fail-continuations endpoint (getf event :message))
          ;; An unanswered request can no longer complete; let the user retry.
          (let ((daemon (endpoint-daemon endpoint)))
            (when daemon
              (dolist (terminal (side2-daemon-terminals daemon))
                (setf (side2-terminal-attention-p terminal) nil
                      (side2-terminal-unread-p terminal) nil))
              (dolist (prompt (side2-daemon-prompts daemon))
                (when (eq (side2-prompt-status prompt) :answering)
                  (setf (side2-prompt-status prompt) :open)))
              (dolist (buffer (side2-daemon-buffers daemon))
                (dolist (hunk (side2-buffer-hunks buffer))
                  (when (member (side2-hunk-status hunk) '(:accepting :rejecting))
                    (setf (side2-hunk-status hunk) :open)
                    (%bump buffer))))))))
    (unless (eq state previous)
      ;; A link that changed is the moment to look at its tunnel.
      (when (typep endpoint 'side2-forwarded-endpoint)
        (setf (endpoint-liveness-countdown endpoint) 0))
      (%signal :link endpoint)
      (%fire :on-endpoint-state endpoint previous))))

(defun %apply-terminals (daemon event)
  (setf (side2-daemon-terminals daemon)
        (loop for item in (getf event :items)
              for terminal = (%intern daemon 'side2-terminal (getf item :id))
              do (setf (side2-terminal-cols terminal) (getf item :cols)
                       (side2-terminal-rows terminal) (getf item :rows)
                       (side2-terminal-alive-p terminal) (getf item :alive)
                       (side2-terminal-exit-status terminal) (getf item :exit-status))
              collect terminal))
  (%retain daemon 'side2-terminal (side2-daemon-terminals daemon)))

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
  "The buffer ID names. One side2d has not listed to us yet is interned bare and
a fresh listing is requested to fill it in."
  (multiple-value-bind (buffer new) (%intern daemon 'side2-buffer id)
    (when new
      (setf (side2-daemon-buffers daemon) (append (side2-daemon-buffers daemon) (list buffer)))
      (let* ((endpoint (side2-daemon-endpoint daemon))
             (handle (and endpoint (endpoint-handle endpoint))))
        (when handle (%refresh handle))))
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

(defun %shift-hunks (buffer start end inserted)
  "What side2d's store does to pending hunks on an edit: drop the ones the edit
overlaps and move the ones behind it. Doing the same here keeps every hunk
aligned with the text until side2d's own listing arrives."
  (let ((delta (- inserted (- end start))))
    (dolist (proposal (side2-buffer-proposals buffer))
      (setf (side2-proposal-hunks proposal)
            (remove-if (lambda (hunk)
                         (let ((from (side2-hunk-start hunk)) (to (side2-hunk-end hunk)))
                           (cond ((and (= from start) (or (= from to) (= start end))) t)
                                 ((<= to start) nil)
                                 ((< from end) t)
                                 (t (setf (side2-hunk-start hunk) (+ from delta)
                                          (side2-hunk-end hunk) (+ to delta))
                                    nil))))
                       (side2-proposal-hunks proposal))))
    (setf (side2-buffer-proposals buffer)
          (remove-if-not #'side2-proposal-hunks (side2-buffer-proposals buffer)))))

(defun %apply-buffer-delta (endpoint daemon event)
  (let ((buffer (%lookup daemon 'side2-buffer (getf event :id)))
        (handle (endpoint-handle endpoint)))
    (if (null buffer)
        (when handle (%refresh handle))
        (let ((octets (side2-buffer-octets buffer)) (previous (side2-buffer-revision buffer))
              (revision (getf event :revision)) (start (getf event :start))
              (end (getf event :end)) (replacement (getf event :replacement)))
          (cond ((null octets)
                 ;; No text held: only the summary moves.
                 (setf (side2-buffer-revision buffer) revision
                       (side2-buffer-dirty-p buffer) (getf event :dirty)))
                ((<= revision previous))        ; already in our snapshot
                ((and (= revision (1+ previous)) (<= 0 start end (length octets))
                      (utf8-boundary-p octets start) (utf8-boundary-p octets end))
                 (%set-buffer-text buffer (concatenate 'octet-vector (subseq octets 0 start)
                                                       replacement (subseq octets end)))
                 (%shift-hunks buffer start end (length replacement))
                 (setf (side2-buffer-revision buffer) revision
                       (side2-buffer-dirty-p buffer) (getf event :dirty)
                       (side2-buffer-highlights buffer) nil))
                (t
                 ;; An edit went missing. Read the buffer again rather than guess.
                 (%set-buffer-text buffer nil)
                 (setf (side2-buffer-revision buffer) revision
                       (side2-buffer-dirty-p buffer) (getf event :dirty)
                       (side2-buffer-text-state buffer) :loading
                       (side2-buffer-highlights buffer) nil)
                 (when (and handle (side2-reviewer-available-p))
                   (%watch-buffer handle (side2-object-id buffer) 1))))
          (%bump buffer)))))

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

(defun %tab-leaves (nodes)
  "Leaf node indices in visual order. Malformed trees degrade to index order."
  (let ((count (length nodes)) (seen nil) (leaves nil))
    (labels ((walk (index)
               (when (and (< index count) (not (member index seen)))
                 (push index seen)
                 (let ((node (nth index nodes)))
                   (if (getf node :split)
                       (progn (walk (getf node :first)) (walk (getf node :second)))
                       (push index leaves))))))
      (when (plusp count) (walk 0)))
    (nreverse leaves)))

(defun side2-find-space (daemon space-id) (%lookup daemon 'side2-space space-id))
(defun side2-find-tab (daemon tab-id) (%lookup daemon 'side2-tab tab-id))
(defun side2-daemon-active-space (daemon)
  (side2-find-space daemon (side2-daemon-active-space-id daemon)))
(defun side2-space-active-tab (space)
  (find (side2-space-active-tab-id space) (side2-space-tabs space) :key #'side2-object-id))
(defun side2-tab-node (tab index)
  "The SIDE2-SPLIT or SIDE2-PANE at node INDEX of TAB, or NIL."
  (let ((nodes (side2-tab-nodes tab)))
    (and (< -1 index (length nodes)) (svref nodes index))))
(defun side2-tab-active-pane (tab)
  (let ((node (side2-tab-node tab (side2-tab-active-leaf tab))))
    (if (typep node 'side2-pane) node (first (side2-tab-panes tab)))))
(defun side2-tab-editable-p (tab)
  "True when TAB's nodes form one tree, which is what a layout edit needs."
  (and (side2-tab-tree-p tab) (plusp (length (side2-tab-nodes tab)))))

(defun %apply-tab-nodes (daemon tab item)
  "Intern TAB's split tree. Values: its panes in visual order, its splits,
and a list of (TERMINAL OLD-NAME NEW-NAME) for terminal panes whose protocol
pane_name changed."
  (let* ((tab-id (getf item :id)) (nodes (coerce (getf item :nodes) 'simple-vector))
         (count (length nodes)) (objects (make-array count :initial-element nil))
         (tree t) (panes nil) (splits nil) (renamed nil))
    (labels ((walk (index)
               (if (or (>= index count) (svref objects index))
                   (setf tree nil)
                   (let ((node (svref nodes index)))
                     (if (getf node :split)
                         (let ((split (%intern daemon 'side2-split (cons tab-id index))))
                           (setf (side2-split-tab split) tab
                                 (side2-split-index split) index
                                 (side2-split-vertical-p split) (getf node :vertical)
                                 (side2-split-ratio split) (getf node :ratio)
                                 (side2-split-first split) (getf node :first)
                                 (side2-split-second split) (getf node :second)
                                 (svref objects index) split)
                           (push split splits)
                           (walk (getf node :first))
                           (walk (getf node :second)))
                         (let* ((pane (%intern daemon 'side2-pane (cons tab-id index)))
                                (new-name (or (getf node :name) ""))
                                (term (when (and (eq (getf node :pane-kind) :terminal)
                                                 (plusp (getf node :session-id)))
                                        (%ensure-terminal daemon (getf node :session-id)))))
                           (setf (side2-pane-tab pane) tab
                                 (side2-pane-index pane) index
                                 (side2-pane-kind pane) (getf node :pane-kind)
                                 (side2-pane-name pane) new-name
                                 (side2-pane-harness pane) (getf node :harness)
                                 (side2-pane-cwd pane) (getf node :cwd)
                                 (side2-pane-active-p pane) (= index (getf item :active-leaf))
                                 (side2-pane-terminal pane) term
                                 (side2-pane-buffer pane)
                                 (when (plusp (getf node :buffer-id))
                                   (%lookup daemon 'side2-buffer (getf node :buffer-id)))
                                 (svref objects index) pane)
                           (when term
                             (let ((old-name (%terminal-last-pane-name term)))
                               (unless (string= old-name new-name)
                                 (setf (%terminal-last-pane-name term) new-name)
                                 (push (list term old-name new-name) renamed))))
                           (push pane panes)))))))
      (when (plusp count) (walk 0)))
    (setf (side2-tab-nodes tab) objects
          (side2-tab-active-leaf tab) (getf item :active-leaf)
          (side2-tab-tree-p tab) (and tree (plusp count) (null (position nil objects))))
    (values (nreverse panes) splits (nreverse renamed))))

(defun %apply-workspace (daemon event)
  (let* ((tabs nil) (panes nil) (splits nil) (spaces nil) (renamed nil)
         (previous-id (side2-daemon-active-space-id daemon))
         (previous (side2-find-space daemon previous-id)))
    (dolist (item (getf event :tabs))
      (let ((tab (%intern daemon 'side2-tab (getf item :id))))
        (setf (side2-tab-title tab) (getf item :title)
              (side2-tab-pinned-p tab) (getf item :pinned)
              (side2-tab-labels tab) (getf item :labels)
              (side2-tab-space tab) nil)
        (multiple-value-bind (leaves branches changes) (%apply-tab-nodes daemon tab item)
          (setf (side2-tab-panes tab) leaves
                panes (append leaves panes)
                splits (append branches splits))
          (when changes (setf renamed (nconc renamed changes))))
        (push tab tabs)))
    (dolist (item (getf event :spaces))
      (let ((space (%intern daemon 'side2-space (getf item :id))))
        (setf (side2-space-name space) (getf item :name)
              (side2-space-cwd space) (getf item :cwd)
              (side2-space-active-tab-id space) (getf item :active-tab-id)
              (side2-space-labels space) (getf item :labels)
              (side2-space-tabs space)
              (loop for tab-id in (getf item :tab-order)
                    for tab = (%lookup daemon 'side2-tab tab-id)
                    when (and tab (member tab tabs))
                      do (setf (side2-tab-space tab) space) and collect tab))
        (push space spaces)))
    (setf (side2-daemon-spaces daemon) (nreverse spaces)
          (side2-daemon-workspace-rev daemon) (getf event :revision)
          (side2-daemon-active-space-id daemon) (getf event :active-space-id))
    (%retain daemon 'side2-space (side2-daemon-spaces daemon))
    (%retain daemon 'side2-tab tabs)
    (%retain daemon 'side2-pane panes)
    (%retain daemon 'side2-split splits)
    (when (and renamed *side2-pane-name-hook*)
      (dolist (entry renamed)
        (handler-case (funcall *side2-pane-name-hook* (first entry) (second entry) (third entry))
          (error (c) (format *error-output* "~&[generix.side2] pane name hook: ~A~%" c)))))
    (let ((space (side2-daemon-active-space daemon)))
      (when (and space (/= (side2-object-id space) previous-id))
        (%fire :on-space-change space previous)
        ;; The first snapshot of a daemon says where it already was: only a
        ;; change seen while connected moves the desktop.
        (when (plusp previous-id) (%space-selected daemon space))))))

(defun %apply-agents (daemon event)
  (let ((seen nil))
    (dolist (item (getf event :items))
      (multiple-value-bind (agent new) (%intern daemon 'side2-agent (getf item :session-id))
        (let ((previous (side2-agent-state agent)) (state (getf item :state)))
          (setf (side2-agent-state agent) state
                (side2-agent-harness agent) (getf item :harness)
                (side2-agent-detail agent) (getf item :detail)
                (side2-agent-source agent) (getf item :source)
                (side2-agent-external-session-id agent) (getf item :external-session-id)
                (side2-agent-seq agent) (getf item :seq))
          (when new
            (setf (side2-daemon-agents daemon) (append (side2-daemon-agents daemon) (list agent))))
          (push agent seen)
          (when (and (eq state :blocked) (not (eq previous :blocked)))
            (%signal :agent-blocked agent))
          (unless (eq state previous) (%fire :on-agent-state-change agent previous)))))
    (when (getf event :full)
      (setf (side2-daemon-agents daemon)
            (remove-if-not (lambda (agent) (member agent seen)) (side2-daemon-agents daemon)))
      (%retain daemon 'side2-agent seen))))

(defun %apply-prompts (daemon event)
  (let ((seen nil))
    (dolist (item (getf event :items))
      (let* ((id (getf item :prompt-id)) (epoch (getf item :epoch))
             (prompt (%lookup daemon 'side2-prompt id)))
        (unless (and prompt (= (side2-prompt-epoch prompt) epoch))
          (when prompt
            (setf (side2-daemon-prompts daemon) (remove prompt (side2-daemon-prompts daemon)))
            (remhash (cons 'side2-prompt id) (%daemon-tables daemon)))
          (setf prompt (%intern daemon 'side2-prompt id :epoch epoch)
                (side2-prompt-session-id prompt) (getf item :session-id)
                (side2-prompt-question prompt) (getf item :question)
                (side2-prompt-options prompt) (getf item :options)
                (side2-daemon-prompts daemon) (append (side2-daemon-prompts daemon) (list prompt)))
          (%signal :prompt-opened prompt)
          (%fire :on-prompt-open prompt (side2-prompt-agent prompt)))
        (push prompt seen)))
    (when (getf event :full)
      ;; A prompt missing from a full listing was resolved while we were away.
      (dolist (prompt (side2-daemon-prompts daemon))
        (unless (member prompt seen)
          (when (side2-prompt-open-p prompt)
            (setf (side2-prompt-status prompt) "resolved")
            (%fire :on-prompt-close prompt "resolved"))))
      (setf (side2-daemon-prompts daemon) (reverse seen))
      (%retain daemon 'side2-prompt seen))))

(defun %apply-prompt-result (daemon event)
  (let ((prompt (%lookup daemon 'side2-prompt (getf event :prompt-id))))
    (when (and prompt (= (side2-prompt-epoch prompt) (getf event :epoch))
               (side2-prompt-open-p prompt))
      (setf (side2-prompt-status prompt) (getf event :status)
            (side2-prompt-choice prompt) (getf event :option)
            (side2-daemon-prompts daemon) (remove prompt (side2-daemon-prompts daemon)))
      (remhash (cons 'side2-prompt (side2-object-id prompt)) (%daemon-tables daemon))
      (%signal :prompt-resolved prompt)
      (%fire :on-prompt-close prompt (side2-prompt-status prompt)))))

(defvar *side2-transcript-listener* nil
  "Optional function of (ENDPOINT EVENT) invoked on the compositor thread for
pushed TranscriptUpdate events (request id 0).")
(defvar *transcript-listeners* nil
  "Registered (KEY . FN) listeners for pushed TranscriptUpdate events.")

(defun side2-register-transcript-listener (key fn)
  "Register FN of (ENDPOINT EVENT) under KEY for pushed TranscriptUpdate events."
  (setf *transcript-listeners*
        (cons (cons key fn) (remove key *transcript-listeners* :key #'car :test #'eq)))
  key)

(defun side2-unregister-transcript-listener (key)
  "Remove any TranscriptUpdate listener registered under KEY."
  (setf *transcript-listeners* (remove key *transcript-listeners* :key #'car :test #'eq))
  nil)

(defun %dispatch-transcript-update (endpoint event)
  (when *side2-transcript-listener*
    (handler-case (funcall *side2-transcript-listener* endpoint event)
      (error (c) (format *error-output* "~&[generix.side2] transcript listener: ~A~%" c))))
  (dolist (entry *transcript-listeners*)
    (handler-case (funcall (cdr entry) endpoint event)
      (error (c) (format *error-output* "~&[generix.side2] transcript listener: ~A~%" c)))))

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
via FleetBind (no client-side ssh -L tunnel)."
  (let* ((peer-id (if (typep peer 'side2-fleet-peer) (fleet-peer-id peer) (string peer)))
         (label (if (and (typep peer 'side2-fleet-peer) (plusp (length (fleet-peer-label peer))))
                    (fleet-peer-label peer)
                    peer-id))
         (existing (%find-fleet-endpoint parent peer-id)))
    (when (typep peer 'side2-fleet-peer)
      (%retire-shadowed-ssh-tunnel peer))
    (if existing
        (progn
          (when (typep peer 'side2-fleet-peer)
            (setf (endpoint-fleet-ssh existing) (fleet-peer-ssh peer)
                  (endpoint-fleet-peer-state existing) (fleet-peer-state peer)
                  (endpoint-fleet-peer-error existing) (fleet-peer-error peer)
                  (endpoint-fleet-transport existing) (fleet-peer-transport peer)
                  (endpoint-fleet-peer-rtt-ms existing) (fleet-peer-rtt-ms peer)))
          (unless (endpoint-handle existing)
            (side2-connect :endpoint existing :backoff-min-ms backoff-min-ms
                                              :backoff-max-ms backoff-max-ms))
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

(defun %sync-fleet-peer-endpoints (endpoint)
  "Keep SIDE2-FLEET-ENDPOINT children synchronized with ENDPOINT-FLEET-PEERS."
  (when (and *side2-auto-bind-fleet-peers-p*
             (not (typep endpoint 'side2-fleet-endpoint))
             (side2-fleet-mesh-available-p))
    (let ((peers (endpoint-fleet-peers endpoint)))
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

(defun %apply-fleet-peers (endpoint event)
  (let* ((items (getf event :peers))
         (full (getf event :full))
         (existing (endpoint-fleet-peers endpoint)))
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
    (%sync-fleet-peer-endpoints endpoint)))

(defun %apply-event (endpoint event)
  (let ((kind (getf event :kind)) (daemon (endpoint-daemon endpoint)))
    (case kind
      (:overflow (%fail-continuations endpoint "Side2 event overflow; outcome unknown"))
      (:state (%apply-state endpoint event))
      (:synced (setf (endpoint-synced-p endpoint) t))
      (:capabilities
       (setf (endpoint-capabilities endpoint) (getf event :capabilities)))
      (:fleet-peers
       (%apply-fleet-peers endpoint event))
      (t
       (when daemon
         (case kind
           (:terminals (%apply-terminals daemon event))
           (:buffers (%apply-buffers daemon event))
           (:workspace (%apply-workspace daemon event))
           (:agents (%apply-agents daemon event))
           (:prompts (%apply-prompts daemon event))
           (:prompt-result (%apply-prompt-result daemon event))
           (:terminal-status
            (let* ((terminal (%ensure-terminal daemon (getf event :session-id)))
                   (was-unread (side2-terminal-unread-p terminal))
                   (was-attention (side2-terminal-attention-p terminal))
                   (now-unread (getf event :unread))
                   (now-attention (getf event :attention)))
              (setf (side2-terminal-attention-p terminal) now-attention
                    (side2-terminal-unread-p terminal) now-unread
                    (side2-terminal-alive-p terminal) (getf event :alive)
                    (side2-terminal-exit-status terminal) (getf event :exit-status))
              (when (and *side2-terminal-unread-cleared-hook*
                         (or (and was-unread (not now-unread))
                             (and was-attention (not now-attention) (not now-unread))))
                (ignore-errors (funcall *side2-terminal-unread-cleared-hook* terminal)))))
           (:buffer
            (let ((buffer (%lookup daemon 'side2-buffer (getf event :id))))
              (if buffer
                  (setf (side2-buffer-revision buffer) (getf event :revision)
                        (side2-buffer-dirty-p buffer) (getf event :dirty))
                  ;; A buffer opened after our snapshot: fetch its path.
                  (when (endpoint-handle endpoint) (%refresh (endpoint-handle endpoint))))))
           (:buffer-text (%apply-buffer-text daemon event))
           (:buffer-delta (%apply-buffer-delta endpoint daemon event))
           (:highlights (%apply-highlights daemon event))
           (:proposals (%apply-proposals daemon event))
           (:diagnostics (%apply-diagnostics daemon event))
           (:annotations (%apply-annotations daemon event))
           (:transcript-update
            (when (zerop (getf event :request))
              (%dispatch-transcript-update endpoint event)))))))
    (let* ((request (getf event :request))
           (continuation (and (plusp request) (gethash request (endpoint-continuations endpoint)))))
      (when continuation
        (remhash request (endpoint-continuations endpoint))
        (funcall continuation event)))
    (%touch)))

(defconstant +drain-limit+ 256 "Events applied per endpoint per compositor step.")

(defun %drain-endpoint (endpoint)
  (let ((handle (endpoint-handle endpoint)) (count 0))
    (when handle
      ;; A hook or continuation may disconnect this endpoint mid-drain.
      (loop while (and (< count +drain-limit+) (eq handle (endpoint-handle endpoint))) do
        (multiple-value-bind (more data length) (%next-event handle)
          (when (zerop more) (return))
          (let ((octets (%copy-foreign data length)))
            (%pop-event handle)
            (incf count)
            (handler-case (%apply-event endpoint (decode-event octets))
              (error (c)
                (incf (endpoint-decode-faults endpoint))
                (format *error-output* "~&[generix.side2] dropped event: ~A~%" c)))))))
    count))

(defun side2-poll ()
  "Compositor thread only. Apply pending daemon events and return true when the
model changed. While nothing is pending this is one memory read: no foreign
call and no allocation. A managed tunnel adds a countdown per poll, and
Activity pairing one comparison."
  (let ((sap *pending-sap*) (changed nil))
    (when (and sap (/= 0 (sb-sys:sap-ref-32 sap 0)))
      (let ((count 0))
        (dolist (endpoint *endpoints*) (incf count (%drain-endpoint endpoint)))
        (setf changed (plusp count))))
    (when *cl-side2-endpoints*
      (when (%poll-cl-side2-endpoints) (setf changed t)))
    (when *forwarded-endpoints*
      (when (%tunnel-upkeep) (setf changed t)))
    (if *side2-sync-activities-p*
        (%watch-activity)
        (setf *last-activity* nil *pending-space-selects* 0))
    changed))

;;; ---------------------------------------------------------------------------
;;; 5. Connections and requests
;;; ---------------------------------------------------------------------------

(defun side2-connect (&key (socket-path (default-socket-path) socket-path-p) (name "local") endpoint
                        (backoff-min-ms 250) (backoff-max-ms 5000) probe
                        backend transport (protocol :v2) (binary-frames-p t))
  "Start (or return) the connection to the side2d at SOCKET-PATH. The shim
connects, validates the protocol revision, snapshots, and reconnects with
bounded backoff on its own thread; watch ENDPOINT-STATE for progress.
PROBE limits hydration to WorkspaceGet + AgentStatusList.
Pass :BACKEND :CL-SIDE2 (or set *SIDE2-BACKEND* / GENERIX_SIDE2_BACKEND=cl-side2)
to use the opt-in pure-CL cl-side2 transport + thin C ABI grid/painter adapter."
  (when (or (eq backend :cl-side2)
            transport
            (side2-cl-endpoint-p endpoint)
            (and (null backend)
                 (null endpoint)
                 (fboundp 'side2-active-backend)
                 (eq (side2-active-backend) :cl-side2)))
    (return-from side2-connect
      (%connect-cl-side2-endpoint :socket-path (when socket-path-p socket-path)
                                  :name name :endpoint endpoint :transport transport
                                  :protocol protocol :binary-frames-p binary-frames-p)))
  (let ((endpoint (or endpoint
                      (find-if (lambda (ep)
                                 (and (not (typep ep 'side2-fleet-endpoint))
                                      (string= socket-path (endpoint-socket-path ep))))
                               *endpoints*)
                      (make-instance 'side2-endpoint :name name :socket-path socket-path))))
    (unless (endpoint-handle endpoint)
      (if (load-side2-library)
          (let ((handle (if (typep endpoint 'side2-fleet-endpoint)
                            (if (sb-sys:find-foreign-symbol-address "gx_side2_open_fleet_peer")
                                (%open-fleet-peer (endpoint-socket-path endpoint)
                                                  (endpoint-fleet-peer-id endpoint)
                                                  (endpoint-client-name endpoint)
                                                  backoff-min-ms backoff-max-ms
                                                  (if probe +open-minimal+ 0))
                                (sb-sys:int-sap 0))
                            (%open (endpoint-socket-path endpoint) (endpoint-client-name endpoint)
                                   backoff-min-ms backoff-max-ms (if probe +open-minimal+ 0)))))
            (if (zerop (sb-sys:sap-int handle))
                (setf (endpoint-state endpoint) :unavailable
                      (endpoint-message endpoint) "could not start the side2 client thread")
                (setf (endpoint-handle endpoint) handle
                      (endpoint-state endpoint) :connecting
                      (endpoint-message endpoint) "")))
          (setf (endpoint-state endpoint) :unavailable
                (endpoint-message endpoint) *library-problem*))
      (unless (member endpoint *endpoints*)
        (setf *endpoints* (append *endpoints* (list endpoint))))
      (%touch))
    endpoint))

(defun side2-disconnect (endpoint)
  "Close ENDPOINT's connection and forget it. Its objects stay inspectable. A
tunnel Generix runs for it is stopped. Any FleetMesh child endpoints bound
through ENDPOINT are also closed."
  (when (side2-cl-endpoint-p endpoint)
    (return-from side2-disconnect (%disconnect-cl-side2-endpoint endpoint)))
  (when (typep endpoint 'side2-forwarded-endpoint) (%stop-tunnel endpoint))
  (unless (typep endpoint 'side2-fleet-endpoint)
    (dolist (child (copy-list (union *endpoints* *remote-hosts*)))
      (when (and (typep child 'side2-fleet-endpoint)
                 (eq (endpoint-fleet-parent child) endpoint))
        (when (member child *endpoints*) (side2-disconnect child))
        (setf *remote-hosts* (remove child *remote-hosts*)))))
  (let ((handle (shiftf (endpoint-handle endpoint) nil)))
    (when handle (%close handle)))
  ;; The watches and the terminal grids went with the connection.
  (let ((daemon (endpoint-daemon endpoint)))
    (when daemon
      (mapc #'side2-unwatch-buffer (side2-daemon-buffers daemon))
      (dolist (terminal (side2-daemon-terminals daemon))
        (setf (side2-terminal-attached-p terminal) nil))))
  (%fail-continuations endpoint "closed")
  (setf (endpoint-state endpoint) :closed
        (endpoint-synced-p endpoint) nil
        (endpoint-capabilities endpoint) 0
        (endpoint-fleet-peers endpoint) nil
        *endpoints* (remove endpoint *endpoints*))
  (%touch)
  endpoint)

(defun side2-disconnect-all () (mapc #'side2-disconnect (side2-endpoints)) nil)

(defun endpoint-counters (endpoint)
  "Shim counters: events dropped on overflow, frames ignored, unknown opcodes,
and connection attempts."
  (let ((handle (endpoint-handle endpoint)))
    (if handle
        (list :dropped-events (%counter handle 0) :ignored-frames (%counter handle 1)
              :unknown-frames (%counter handle 2) :connect-attempts (%counter handle 3)
              :wakes (%counter handle 4))
        (list :dropped-events 0 :ignored-frames 0 :unknown-frames 0 :connect-attempts 0
              :wakes 0))))

(defvar *idempotency-counter* 0)

(defun %next-request-id (endpoint continuation)
  (let ((id (incf (endpoint-next-request endpoint))))
    (when continuation (setf (gethash id (endpoint-continuations endpoint)) continuation))
    id))

(defun side2-send-prompt-answer (prompt option-index &optional continuation)
  "Answer PROMPT with OPTION-INDEX (-1 cancels it). CONTINUATION, if given,
receives the reply event plist on the compositor thread. Returns true when the
request was queued."
  (let* ((daemon (side2-object-daemon prompt))
         (endpoint (side2-daemon-endpoint daemon))
         (handle (and endpoint (endpoint-handle endpoint))))
    (when (side2-cl-endpoint-p endpoint)
      (return-from side2-send-prompt-answer
        (%cl-send-prompt-answer prompt option-index continuation)))
    (cond
      ((not (and handle (side2-daemon-live-p daemon))) (values nil "side2d is not connected"))
      ((not (eq (side2-prompt-status prompt) :open)) (values nil "prompt is no longer open"))
      ((not (and (integerp option-index)
                 (< -2 option-index (length (side2-prompt-options prompt)))))
       (values nil "no such option"))
      (t
       (let* ((request
                (%next-request-id
                 endpoint
                 (lambda (event)
                   ;; The daemon's broadcast PromptResult normally lands first.
                   (when (eq (side2-prompt-status prompt) :answering)
                     (if (eq (getf event :kind) :prompt-result)
                         (setf (side2-prompt-status prompt) (getf event :status)
                               (side2-prompt-choice prompt) (getf event :option))
                         (setf (side2-prompt-status prompt) :open)))
                   (when continuation (funcall continuation event)))))
              (key (format nil "generix-~D-~D" (sb-posix:getpid) (incf *idempotency-counter*)))
              (rc (%answer-prompt handle request (side2-object-id prompt)
                                  (side2-prompt-epoch prompt) key option-index)))
         (cond ((zerop rc)
                (setf (side2-prompt-status prompt) :answering)
                (%touch)
                t)
               (t (remhash request (endpoint-continuations endpoint))
                  (values nil "side2d is not connected"))))))))

;;; Requests made for one user action each.

(defun %live-handle (daemon)
  (let ((endpoint (side2-daemon-endpoint daemon)))
    (and endpoint (side2-daemon-live-p daemon) (endpoint-handle endpoint))))

(defun %send (daemon continuation send)
  "Queue one request to DAEMON. SEND receives the shim handle and a fresh
request id and returns the shim's result code. CONTINUATION, if given, later
receives the reply event on the compositor thread. Returns true when queued,
else NIL and the reason."
  (let ((handle (%live-handle daemon)) (endpoint (side2-daemon-endpoint daemon)))
    (cond ((null handle) (values nil "side2d is not connected"))
          ((not (side2-reviewer-available-p))
           (values nil "restart Generix to load the rebuilt side2 client library"))
          (t (let* ((request (%next-request-id endpoint continuation))
                    (rc (funcall send handle request)))
               (cond ((zerop rc) (%touch) t)
                     (t (remhash request (endpoint-continuations endpoint))
                        (values nil (case rc
                                      (-2 "side2d is not connected")
                                      (-3 "the text is empty, too long or not valid UTF-8")
                                      (-4 "the side2 workspace changed; try again")
                                      (-5 "side2d does not support that request on its protocol revision")
                                      (t "the request was refused"))))))))))

(defun side2-watch-buffer (buffer)
  "Keep BUFFER's text, highlights, diagnostics and annotations current until
SIDE2-UNWATCH-BUFFER. Read-only. Watching a watched buffer reads it again.
Returns true when the watch was placed, else NIL and the reason."
  (let* ((endpoint (side2-daemon-endpoint (side2-object-daemon buffer)))
         (handle (and endpoint (endpoint-handle endpoint))))
    (cond ((not (side2-reviewer-available-p))
           (values nil "restart Generix to load the rebuilt side2 client library"))
          ((null handle) (values nil "side2d is not connected"))
          (t (setf (side2-buffer-watched-p buffer) t)
             (unless (side2-buffer-octets buffer)
               (setf (side2-buffer-text-state buffer) :loading))
             (%watch-buffer handle (side2-object-id buffer) 1)
             (%bump buffer)
             (%touch)
             t))))

(defun side2-unwatch-buffer (buffer)
  "Stop following BUFFER and drop what was held for it. Its proposals stay."
  (when (side2-buffer-watched-p buffer)
    (let* ((endpoint (side2-daemon-endpoint (side2-object-daemon buffer)))
           (handle (and endpoint (endpoint-handle endpoint))))
      (when (and handle (side2-reviewer-available-p))
        (%watch-buffer handle (side2-object-id buffer) 0)))
    (%set-buffer-text buffer nil)
    (setf (side2-buffer-watched-p buffer) nil
          (side2-buffer-text-state buffer) nil
          (side2-buffer-highlights buffer) nil
          (side2-buffer-diagnostics buffer) nil
          (side2-buffer-annotations buffer) nil)
    (%bump buffer)
    (%touch))
  buffer)

(defun side2-resolve-hunk (hunk accept &optional continuation)
  "Accept (apply) or reject (discard) HUNK in side2d. Accepting edits the
daemon's buffer and leaves it modified; it does not save the file.
CONTINUATION, if given, receives the reply event. Returns true when the request
was queued, else NIL and the reason."
  (let ((buffer (side2-hunk-buffer hunk)))
    (if (not (side2-hunk-open-p hunk))
        (values nil "that hunk is no longer pending")
        (multiple-value-bind (sent problem)
            (%send (side2-object-daemon hunk)
                   (lambda (event)
                     (when (member (side2-hunk-status hunk) '(:accepting :rejecting))
                       (if (eq (getf event :kind) :ack)
                           (setf (side2-hunk-status hunk) (if accept :accepted :rejected))
                           (setf (side2-hunk-status hunk) :open
                                 (side2-hunk-note hunk)
                                 (or (getf event :message) "side2d did not answer"))))
                     (%bump buffer)
                     (when continuation (funcall continuation event)))
                   (lambda (handle request)
                     (%resolve-hunk handle request (side2-object-id buffer)
                                    (side2-object-id (side2-hunk-proposal hunk))
                                    (side2-hunk-index hunk) (if accept 1 0))))
          (when sent
            (setf (side2-hunk-status hunk) (if accept :accepting :rejecting)
                  (side2-hunk-note hunk) "")
            (%bump buffer))
          (values sent problem)))))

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
          ((and terminal (side2-cl-terminal-p terminal))
           (%cl-paste-to-terminal terminal text continuation))
          (t (%send (side2-object-daemon agent) continuation
                    (lambda (handle request)
                      (%terminal-paste handle request (side2-object-id agent) text)))))))

(defun side2-open-buffer (endpoint path &optional continuation)
  "Ask side2d to open the file at PATH as a buffer, or find the buffer it
already has for it. This can add a buffer to the daemon, so it is for a user
action only; a review of an existing buffer never needs it. CONTINUATION, if
given, receives the SIDE2-BUFFER, or NIL and the reason."
  (let ((daemon (endpoint-daemon endpoint)))
    (cond ((null daemon) (values nil "side2d is not connected"))
          ((not (and (stringp path) (plusp (length path)) (char= #\/ (char path 0))))
           (values nil "an absolute path is required"))
          (t (%send daemon
                    (lambda (event)
                      (when continuation
                        (if (eq (getf event :kind) :buffer-text)
                            (funcall continuation (side2-find-buffer daemon (getf event :id)) nil)
                            (funcall continuation nil
                                     (or (getf event :message) "side2d did not answer")))))
                    (lambda (handle request) (%open-buffer handle request path)))))))

;;; ---------------------------------------------------------------------------
;;; 5b. Terminals
;;; ---------------------------------------------------------------------------
;;;
;;; An attached terminal's cells stay in the shim. Lisp holds the SIDE2-TERMINAL
;;; object, asks the shim to paint, and sends the user's keys. Attaching is
;;; read-only and never resizes: side2's own windows decide a terminal's size
;;; unless the user claims it with SIDE2-CLAIM-TERMINAL-SIZE.

(defun side2-terminals-available-p ()
  "True when either the loaded shim or the standalone C ABI grid adapter has terminal grids."
  (or (and *library-loaded*
           (or *term-serial-sap*
               (and (sb-sys:find-foreign-symbol-address "generix_side2_paint_terminal")
                    (setf *term-serial-sap* (%term-serial-ptr))))
           t)
      (and (fboundp 'side2-grid-cabi-available-p)
           (side2-grid-cabi-available-p))))

(declaim (inline side2-terminal-serial))
(defun side2-terminal-serial ()
  "A counter that moves whenever any attached terminal has something new to
paint or report. Reads atomic counters directly: no foreign call and no allocation."
  (let ((s1 (let ((sap *term-serial-sap*)) (if sap (sb-sys:sap-ref-32 sap 0) 0)))
        (s2 (let ((sap *grid-serial-sap*)) (if sap (sb-sys:sap-ref-32 sap 0) 0))))
    (logand (+ s1 s2) #xffffffff)))

(defun side2-set-wake-callback (function-address user-address &optional endpoint)
  "Have the shim call the C function at FUNCTION-ADDRESS with USER-ADDRESS
each time an I/O thread has queued events or terminal frames, for ENDPOINT or
by default for every endpoint. It runs on that thread, so it must be
async-safe C such as the HAL's wake function, never a Lisp callback. A zero
FUNCTION-ADDRESS clears it. Returns true when the shim took it."
  (if endpoint
      (when (and (endpoint-handle endpoint) (side2-terminals-available-p))
        (%set-wake-callback (endpoint-handle endpoint) (sb-sys:int-sap function-address)
                            (sb-sys:int-sap user-address))
        t)
      (sb-thread:with-mutex (*library-lock*)
        (setf *wake-function-address* function-address *wake-user-address* user-address)
        (and *library-loaded* (%install-global-wake)))))

(defun %terminal-handle (terminal)
  "The shim handle for an attached TERMINAL, connected or not."
  (and (side2-terminal-attached-p terminal)
       (let ((endpoint (side2-daemon-endpoint (side2-object-daemon terminal))))
         (and endpoint (endpoint-handle endpoint)))))

(defun side2-attach-terminal (terminal)
  "Start receiving TERMINAL's screen as an observer. Read-only: the terminal
keeps its size and nothing is typed. The shim attaches again after every
reconnect. Returns true when attached, else NIL and the reason."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-attach-terminal (%cl-attach-terminal terminal)))
  (let* ((endpoint (side2-daemon-endpoint (side2-object-daemon terminal)))
         (handle (and endpoint (endpoint-handle endpoint))))
    (cond ((not (side2-terminals-available-p))
           (values nil "restart Generix to load the rebuilt side2 client library"))
          ((null handle) (values nil "side2d is not connected"))
          ((side2-terminal-attached-p terminal) t)
          ((zerop (%terminal-attach handle (side2-object-id terminal) 1))
           (setf (side2-terminal-attached-p terminal) t)
           (%touch)
           t)
          (t (values nil "the terminal could not be attached")))))

(defun side2-detach-terminal (terminal)
  "Stop receiving TERMINAL's screen and free its grid."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-detach-terminal (%cl-detach-terminal terminal)))
  (let ((handle (%terminal-handle terminal)))
    (when (side2-terminal-attached-p terminal)
      (setf (side2-terminal-attached-p terminal) nil)
      (when handle (%terminal-attach handle (side2-object-id terminal) 0))
      (%touch)
      t)))

(defun %terminal-result (rc)
  (case rc
    (0 t)
    (-2 (values nil "side2d is not connected"))
    (-3 (values nil "side2d would refuse that input"))
    (t (values nil "the terminal is not attached"))))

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
  (cond ((or (<= #x20 keysym #x7e) (<= #xa0 keysym #xff)) (string (code-char keysym)))
        ((and (<= #x01000100 keysym #x0110ffff)
              (not (<= #xd800 (- keysym #x01000000) #xdfff)))
         (string (code-char (- keysym #x01000000))))
        (t "")))

(defun ghostty-mods (mods)
  "Generix modifier bits (1 shift, 4 ctrl, 8 alt, #x40 super) as Ghostty's."
  (logior (if (logbitp 0 mods) 1 0) (if (logbitp 2 mods) 2 0)
          (if (logbitp 3 mods) 4 0) (if (logbitp 6 mods) 8 0)))

(defun side2-send-terminal-key (terminal keysym mods &key repeat)
  "Type one key into TERMINAL: printable text, Enter, Backspace, Tab, Escape,
the arrow and paging keys, function keys, and any of them with Ctrl, Alt or
Shift. KEYSYM and MODS are what a key event carries. A key held down sends
REPEAT. Returns true when the key was queued; NIL for a key that sends
nothing (a bare modifier, say) or with the reason it could not be sent."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-send-terminal-key
      (%cl-send-terminal-key terminal keysym mods repeat)))
  (let* ((handle (%terminal-handle terminal))
         (key (ghostty-key keysym))
         (text (keysym-text keysym)))
    (cond ((null handle) (values nil "the terminal is not attached"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          ((and (zerop key) (zerop (length text))) nil)
          (t (%terminal-result
              (%terminal-key handle (side2-object-id terminal) key (if repeat 2 1)
                             (ghostty-mods mods) text))))))

(defun side2-send-terminal-text (terminal text)
  "Send TEXT to TERMINAL's input as raw bytes, exactly as given: nothing is
added and no key encoding applies. Returns true when it was queued."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-send-terminal-text (%cl-send-terminal-text terminal text)))
  (let ((handle (%terminal-handle terminal))
        (octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (cond ((null handle) (values nil "the terminal is not attached"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          ((zerop (length octets)) (values nil "there is nothing to send"))
          (t (sb-sys:with-pinned-objects (octets)
               (%terminal-result
                (%terminal-input handle (side2-object-id terminal) (sb-sys:vector-sap octets)
                                 (length octets))))))))

(defun side2-paste-to-terminal (terminal text &optional continuation)
  "Paste TEXT into TERMINAL the way the side2 window pastes: bracketed when the
program asked for it, and without pressing Enter."
  (let ((text (remove (code-char 0) text)))
    (when (side2-cl-terminal-p terminal)
      (return-from side2-paste-to-terminal (%cl-paste-to-terminal terminal text continuation)))
    (cond ((zerop (length text)) (values nil "there is nothing to paste"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          (t (%send (side2-object-daemon terminal) continuation
                    (lambda (handle request)
                      (%terminal-paste handle request (side2-object-id terminal) text)))))))

(defun side2-claim-terminal-size (terminal columns rows &key (cell-width 0) (cell-height 0) continuation)
  "Resize TERMINAL to COLUMNS by ROWS. Every side2 window showing it follows,
so this is only for the user's explicit request; attaching never does it.
Returns true when the request was queued, else NIL and the reason."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-claim-terminal-size
      (%cl-claim-terminal-size terminal columns rows continuation)))
  (let ((handle (%terminal-handle terminal)))
    (cond ((not (and (typep columns '(integer 2 512)) (typep rows '(integer 1 512))
                     (<= (* columns rows) 32768)))
           (values nil "terminal dimensions exceed the Side2 grid limit"))
          ((null handle) (values nil "the terminal is not attached"))
          ((not (side2-terminal-alive-p terminal)) (values nil "that terminal has exited"))
          ((not (eq (endpoint-resize-policy (side2-daemon-endpoint (side2-object-daemon terminal)))
                    :observer))
           (values nil "this endpoint does not allow resizing"))
          (continuation
           (if (sb-sys:find-foreign-symbol-address "gx_side2_terminal_resize_request")
               (%send (side2-object-daemon terminal) continuation
                      (lambda (h id)
                        (%terminal-resize-request h id (side2-object-id terminal) columns rows
                                                  (min 255 cell-width) (min 255 cell-height))))
               (values nil "rebuild and restart Generix to confirm terminal size claims")))
          (t (%terminal-result
              (%terminal-resize handle (side2-object-id terminal) columns rows
                                (min 255 cell-width) (min 255 cell-height)))))))

(defun side2-scroll-terminal (terminal how &optional (amount 1))
  "Move TERMINAL's view through its scrollback. HOW is :LINES or :PAGES
(positive AMOUNT goes back in time), :TAIL to follow live output again, or
:TOP for the oldest line. Returns the view's distance from the tail in lines
as far as the history known so far allows; history the view needs, and a newer
line count, are read from side2d in the background and the view follows."
  (when (side2-cl-terminal-p terminal)
    (let ((grid (%cl-terminal-grid terminal)))
      (return-from side2-scroll-terminal (and grid (side2-grid-scroll grid how amount)))))
  (let ((handle (%terminal-handle terminal)))
    (when handle
      (let ((offset (%term-scroll handle (side2-object-id terminal)
                                  (ecase how (:lines 0) (:tail 1) (:pages 2) (:top 3))
                                  amount)))
        (and (>= offset 0) offset)))))

(defvar *terminal-scratch* nil "Foreign scratch for terminal queries. Compositor thread only.")
(defconstant +terminal-scratch-size+ 4096)
(defun %terminal-scratch ()
  (or *terminal-scratch*
      (setf *terminal-scratch*
            (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8)
                                                     +terminal-scratch-size+)))))

(defparameter *terminal-states* #(nil :attaching :live :missing :stale))

(defun side2-terminal-info (terminal)
  "The attached TERMINAL's grid as a plist: :STATE (:ATTACHING, :LIVE, :MISSING
or :STALE after the link dropped), :COLUMNS, :ROWS, the :CURSOR as (column row
visible style), :GENERATION, :HISTORY lines side2d reported, :OFFSET of the
view above the tail, whether the history count is :HISTORY-KNOWN and a read
is :HISTORY-WAITING, and the shim's :FRAMES, :FULL-FRAMES, :ROWS-UPDATED,
:DIRTY-ROWS, :HISTORY-READS and :INPUT-ERRORS counters. NIL when not attached."
  (when (side2-cl-terminal-p terminal)
    (let ((grid (%cl-terminal-grid terminal)))
      (return-from side2-terminal-info (and grid (side2-grid-info grid)))))
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (when (and handle (zerop (%term-info handle (side2-object-id terminal) sap)))
      (flet ((u32 (offset) (sb-sys:sap-ref-32 sap offset))
             (u64 (offset) (sb-sys:sap-ref-64 sap offset)))
        (list :state (svref *terminal-states* (min 4 (u32 0)))
              :columns (u32 4) :rows (u32 8)
              :cursor (list (u32 12) (u32 16) (plusp (u32 20)) (u32 24))
              :dirty-rows (u32 32) :history-known (plusp (u32 36))
              :history-waiting (plusp (u32 40))
              :generation (u64 48) :history (u64 56) :offset (u64 64)
              :frames (u64 72) :full-frames (u64 80) :rows-updated (u64 88)
              :input-errors (u64 96) :history-reads (u64 104))))))

(defun side2-terminal-geometry (terminal)
  "The attached TERMINAL's grid as five fixnums: columns, rows, a state code
(0 not attached, 1 attaching, 2 live, 3 missing, 4 stale), the view's offset
above the tail and the history total. Allocates nothing, so a view may call
it for every frame."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-terminal-geometry (%cl-terminal-geometry terminal)))
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (if (and handle (zerop (%term-info handle (side2-object-id terminal) sap)))
        (values (sb-sys:sap-ref-32 sap 4) (sb-sys:sap-ref-32 sap 8) (sb-sys:sap-ref-32 sap 0)
                (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 64))
                (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 56)))
        (values 0 0 0 0 0))))

(defun side2-terminal-frames (terminal)
  "How many frames the shim has applied to the attached TERMINAL's grid, as a
fixnum and without allocating."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-terminal-frames (%cl-terminal-frames terminal)))
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (if (and handle (zerop (%term-info handle (side2-object-id terminal) sap)))
        (ldb (byte 48 0) (sb-sys:sap-ref-64 sap 72))
        0)))

(defvar *side2-hidpi-view-scratch* nil
  "Pre-allocated 160-byte off-heap gx_term_view scratch for HiDPI side2 terminal painting (0 B/frame).")

(defun %side2-hidpi-view-sap ()
  (or *side2-hidpi-view-scratch*
      (setf *side2-hidpi-view-scratch*
            (sb-alien:alien-sap (sb-alien:make-alien (sb-alien:unsigned 8) 160)))))

(defun side2-paint-terminal (terminal pixels width height view full rectangle &optional (view-id 0))
  "Have the shim or C ABI grid adapter paint the attached TERMINAL into a premultiplied BGRA canvas.
PIXELS, VIEW and RECTANGLE are addresses as integers: the canvas of WIDTH by
HEIGHT pixels, a filled gx_term_view (see c/side2_shim.cpp) and four int32 that
receive the painted x, y, width and height. With FULL every row is painted,
otherwise only the rows that changed since VIEW-ID last painted. Returns the
number of rows painted, or -1. Allocates nothing."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-paint-terminal
      (%cl-paint-terminal terminal pixels width height view full rectangle view-id)))
  (let ((handle (%terminal-handle terminal)))
    (unless handle
      (return-from side2-paint-terminal -1))
    (let ((meta (generix.canvas::%lookup-hidpi-meta-by-sap pixels)))
      (if (and meta
               (= width (generix.canvas::chm-logical-w meta))
               (= height (generix.canvas::chm-logical-h meta)))
          (let* ((sfp (generix.canvas::chm-scale-fp meta))
                 (pw (generix.canvas::chm-pixel-width meta))
                 (ph (generix.canvas::chm-pixel-height meta))
                 (src (sb-sys:int-sap view))
                 (dst (%side2-hidpi-view-sap)))
            ;; Copy 160-byte gx_term_view (20 x 8-byte words) into scratch without mutating caller's buffer.
            (dotimes (i 20)
              (let ((off (* i 8)))
                (setf (sb-sys:sap-ref-64 dst off) (sb-sys:sap-ref-64 src off))))
            ;; Scale font and font_bold handles to physical pixel size.
            (setf (sb-sys:sap-ref-64 dst 0)
                  (generix.canvas::%scale-font-sap-int (sb-sys:sap-ref-64 src 0) sfp)
                  (sb-sys:sap-ref-64 dst 8)
                  (generix.canvas::%scale-font-sap-int (sb-sys:sap-ref-64 src 8) sfp))
            ;; Scale 13 int32 geometry/metric fields at offsets 24..72:
            ;; x, y, view_x0, view_y0, view_x1, view_y1, clip_x0, clip_y0, clip_x1, clip_y1, cell_w, cell_h, ascent.
            (loop for off from 24 to 72 by 4 do
              (let* ((v (sb-sys:signed-sap-ref-32 src off))
                     (sv (generix.canvas:canvas-scale-px v sfp)))
                (setf (sb-sys:signed-sap-ref-32 dst off)
                      (if (>= off 64) (max 1 sv) sv))))
            (let ((painted (%paint-terminal handle (side2-object-id terminal) pixels pw ph
                                            (sb-sys:sap-int dst) (if full 1 0) rectangle)))
              ;; When painting incrementally for a logical-coordinate caller, map out_rect back to logical coords.
              (when (and (plusp painted) (not full) (not (zerop rectangle)))
                (let* ((rsap (sb-sys:int-sap rectangle))
                       (rx (sb-sys:signed-sap-ref-32 rsap 0))
                       (ry (sb-sys:signed-sap-ref-32 rsap 4))
                       (rw (sb-sys:signed-sap-ref-32 rsap 8))
                       (rh (sb-sys:signed-sap-ref-32 rsap 12))
                       (lx0 (max 0 (floor (* rx generix.canvas:+canvas-scale-fp-one+) sfp)))
                       (ly0 (max 0 (floor (* ry generix.canvas:+canvas-scale-fp-one+) sfp)))
                       (lx1 (min width (ceiling (* (+ rx rw) generix.canvas:+canvas-scale-fp-one+) sfp)))
                       (ly1 (min height (ceiling (* (+ ry rh) generix.canvas:+canvas-scale-fp-one+) sfp))))
                  (setf (sb-sys:signed-sap-ref-32 rsap 0) lx0
                        (sb-sys:signed-sap-ref-32 rsap 4) ly0
                        (sb-sys:signed-sap-ref-32 rsap 8) (max 0 (- lx1 lx0))
                        (sb-sys:signed-sap-ref-32 rsap 12) (max 0 (- ly1 ly0)))))
              painted))
          (%paint-terminal handle (side2-object-id terminal) pixels width height view
                           (if full 1 0) rectangle)))))

(defun %scratch-string (length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))) (sap (%terminal-scratch)))
    (dotimes (i length) (setf (aref octets i) (sb-sys:sap-ref-8 sap i)))
    (utf8-string octets)))

(defun side2-terminal-row-text (terminal row)
  "The text of view row ROW of the attached TERMINAL, without trailing blanks,
or NIL when there is no such row."
  (when (side2-cl-terminal-p terminal)
    (let ((grid (%cl-terminal-grid terminal)))
      (return-from side2-terminal-row-text (and grid (side2-grid-read-text grid row)))))
  (let ((handle (%terminal-handle terminal)))
    (when handle
      (let ((length (%term-row-text handle (side2-object-id terminal) row (%terminal-scratch)
                                    +terminal-scratch-size+)))
        (and (>= length 0) (%scratch-string length))))))

(defun side2-terminal-cell (terminal row column)
  "One view cell of the attached TERMINAL: its code point, foreground and
background (each (tag . value): :DEFAULT, :PALETTE with an index or :RGB with
#xRRGGBB) and a list of attributes. NIL when there is no such cell."
  (when (side2-cl-terminal-p terminal)
    (let ((grid (%cl-terminal-grid terminal)))
      (return-from side2-terminal-cell (and grid (side2-grid-read-cell grid row column)))))
  (let ((handle (%terminal-handle terminal)) (sap (%terminal-scratch)))
    (when (and handle (zerop (%term-cell handle (side2-object-id terminal) row column sap)))
      (flet ((color (word)
               (cons (svref #(:default :palette :rgb) (min 2 (ash word -24)))
                     (logand word #xffffff))))
        (let ((flags (sb-sys:sap-ref-32 sap 12)))
          (values (sb-sys:sap-ref-32 sap 0)
                  (color (sb-sys:sap-ref-32 sap 4))
                  (color (sb-sys:sap-ref-32 sap 8))
                  (append (loop for (bit name) in '((0 :bold) (1 :italic) (2 :inverse)
                                                    (3 :strike) (4 :faint))
                                when (logbitp bit flags) collect name)
                          (let ((underline (ldb (byte 3 5) flags)))
                            (and (plusp underline)
                                 (list (svref #(:underline :underline :double-underline
                                                :curly-underline :dotted-underline
                                                :dashed-underline :underline :underline)
                                              underline))))
                          (and (= 1 (ldb (byte 2 8) flags)) '(:wide)))))))))

(defun side2-terminal-error (terminal)
  "Why side2d last refused TERMINAL's attach or input; empty when it has not."
  (let ((handle (%terminal-handle terminal)))
    (if handle
        (let ((length (%term-error handle (side2-object-id terminal) (%terminal-scratch)
                                   +terminal-scratch-size+)))
          (if (plusp length) (%scratch-string length) ""))
        "")))

;;; ---------------------------------------------------------------------------
;;; 5c. Spaces, tabs and layouts
;;; ---------------------------------------------------------------------------
;;;
;;; side2d owns the workspace. Each function here sends one edit, and the model
;;; changes when side2d's WorkspaceStateUpdated broadcast comes back, the same
;;; way it does for an edit made in the side2 window. A continuation receives
;;; the object the edit made or changed (or T), or NIL and the reason.
;;;
;;; A layout is a vector of nodes numbered the way side2d numbers them: node 0
;;; is the root and a split names its two children by index. A leaf taken from
;;; the tab is named by its index there, and the shim sends side2d's own copy of
;;; it back, with the keep spec this model never holds. The tab's labels and
;;; metadata are sent back the same way. The shim refuses an edit computed from
;;; a workspace revision it has since seen replaced.

(defstruct (layout-node (:conc-name layout-node-))
  (split-p nil) (vertical-p nil) (ratio 500 :type fixnum)
  (first 0 :type fixnum) (second 0 :type fixnum)
  ;; A leaf's index in the tab as side2d has it, or -1 for a leaf to add.
  (origin -1 :type fixnum)
  (kind :terminal) (session-id 0) (buffer-id 0)
  ;; A terminal made for this pane: side2 restarts it as a shell.
  (fresh-p nil))

(defconstant +layout-max-nodes+ 64)
(defconstant +layout-node-octets+ 40 "sizeof(gx_layout_node) in the shim.")

(defun side2-tab-layout (tab)
  "A fresh layout holding TAB's nodes as they are now, or NIL when they are not
one tree."
  (when (side2-tab-editable-p tab)
    (map 'vector
         (lambda (node)
           (etypecase node
             (side2-split (make-layout-node :split-p t
                                            :vertical-p (side2-split-vertical-p node)
                                            :ratio (side2-split-ratio node)
                                            :first (side2-split-first node)
                                            :second (side2-split-second node)))
             (side2-pane (make-layout-node :origin (side2-pane-index node)
                                           :kind (side2-pane-kind node)))))
         (side2-tab-nodes tab))))

(defun side2-layout-valid-p (layout)
  "True when LAYOUT is what side2d accepts: 1 to 64 nodes, split ratios from 50
to 950, and every node reached from the root exactly once."
  (let* ((count (length layout)) (seen (make-array count :initial-element nil)))
    (labels ((walk (index)
               (and (< -1 index count)
                    (not (svref seen index))
                    (let ((node (aref layout index)))
                      (setf (svref seen index) t)
                      (or (not (layout-node-split-p node))
                          (and (<= 50 (layout-node-ratio node) 950)
                               (/= (layout-node-first node) (layout-node-second node))
                               (walk (layout-node-first node))
                               (walk (layout-node-second node))))))))
      (and (<= 1 count +layout-max-nodes+) (walk 0) (every #'identity seen)))))

(defun side2-layout-leaves (layout)
  "LAYOUT's leaf indices in visual order: left to right, top to bottom."
  (let ((leaves nil))
    (labels ((walk (index)
               (let ((node (aref layout index)))
                 (cond ((layout-node-split-p node)
                        (walk (layout-node-first node))
                        (walk (layout-node-second node)))
                       (t (push index leaves))))))
      (when (side2-layout-valid-p layout) (walk 0)))
    (nreverse leaves)))

(defun %layout-leaf-p (layout index)
  (and (< -1 index (length layout)) (not (layout-node-split-p (aref layout index)))))

(defun side2-layout-split (layout leaf vertical new-leaf &key (ratio 500))
  "Split the leaf at index LEAF the way the side2 window does: the node becomes
a split whose first child is the old leaf and whose second is NEW-LEAF, both
appended. VERTICAL puts them side by side, otherwise one above the other.
Values: the new layout and NEW-LEAF's index; NIL when LEAF is not a leaf or
the tab is full."
  (let ((count (length layout)))
    (when (and (%layout-leaf-p layout leaf) (<= (+ count 2) +layout-max-nodes+)
               (<= 50 ratio 950))
      (let ((new (make-array (+ count 2))))
        (dotimes (i count) (setf (aref new i) (copy-layout-node (aref layout i))))
        (setf (aref new count) (copy-layout-node (aref layout leaf))
              (aref new (1+ count)) new-leaf
              (aref new leaf) (make-layout-node :split-p t :vertical-p (and vertical t)
                                                :ratio ratio :first count :second (1+ count)))
        (values new (1+ count))))))

(defun side2-layout-close (layout leaf &optional (active leaf))
  "Remove the leaf at index LEAF: its sibling takes the place of their split,
and the nodes are renumbered from the root. ACTIVE is the tab's active leaf
before the edit. Values: the new layout and the leaf to make active; NIL when
LEAF is the tab's only pane (close the tab instead)."
  (let* ((count (length layout))
         (parent (and (%layout-leaf-p layout leaf) (side2-layout-valid-p layout)
                      (position-if (lambda (node)
                                     (and (layout-node-split-p node)
                                          (or (= leaf (layout-node-first node))
                                              (= leaf (layout-node-second node)))))
                                   layout))))
    (when parent
      (let* ((split (aref layout parent))
             (sibling (if (= leaf (layout-node-first split))
                          (layout-node-second split)
                          (layout-node-first split)))
             (map (make-array count :initial-element nil))
             (out (make-array (- count 2)))
             (next 0))
        (labels ((source (index) (if (= index parent) sibling index))
                 (walk (index)
                   (let* ((from (source index)) (node (copy-layout-node (aref layout from)))
                          (to next))
                     (incf next)
                     (setf (svref map from) to (aref out to) node)
                     (when (layout-node-split-p node)
                       (setf (layout-node-first node) (walk (layout-node-first node))
                             (layout-node-second node) (walk (layout-node-second node))))
                     to)))
          (walk 0))
        (let ((target (and (/= active leaf) (< -1 active count) (svref map active))))
          (unless (and target (not (layout-node-split-p (aref out target))))
            (setf target (svref map sibling))
            (loop while (layout-node-split-p (aref out target))
                  do (setf target (layout-node-first (aref out target)))))
          (values out target))))))

(defun %pack-layout (layout)
  "LAYOUT as an array of the shim's gx_layout_node records."
  (let ((octets (make-array (* +layout-node-octets+ (length layout))
                            :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for node across layout
          for base from 0 by +layout-node-octets+
          do (flet ((put (offset width value)
                      (dotimes (i width)
                        (setf (aref octets (+ base offset i)) (ldb (byte 8 (* 8 i)) value)))))
               (put 0 1 (if (layout-node-split-p node) 1 0))
               (put 1 1 (if (layout-node-vertical-p node) 1 0))
               (put 2 1 (or (position (layout-node-kind node) #(:terminal :editor :custom)) 2))
               (put 3 1 (if (layout-node-fresh-p node) 1 0))
               (put 4 4 (layout-node-ratio node))
               (put 8 4 (layout-node-first node))
               (put 12 4 (layout-node-second node))
               (put 16 4 (ldb (byte 32 0) (layout-node-origin node)))
               (put 24 8 (layout-node-session-id node))
               (put 32 8 (layout-node-buffer-id node))))
    octets))

(defun %edit-reply (daemon continuation)
  "A reply handler that gives CONTINUATION what an edit made or changed, or NIL
and the reason."
  (and continuation
       (lambda (event)
         (case (getf event :kind)
           (:object
            (funcall continuation
                     (or (case (getf event :what)
                           (:space (side2-find-space daemon (getf event :id)))
                           (:tab (side2-find-tab daemon (getf event :id)))
                           (:terminal (%ensure-terminal daemon (getf event :id))))
                         t)
                     nil))
           ((:workspace :ack) (funcall continuation t nil))
           (t (funcall continuation nil (or (getf event :message) "side2d did not answer")))))))

(defun %refuse (continuation reason)
  "Report an edit that was not sent. Returns NIL and REASON."
  (when continuation (funcall continuation nil reason))
  (values nil reason))

(defun %send-edit (daemon continuation send)
  "%SEND for a workspace edit: a refusal also reaches CONTINUATION."
  (cond ((not (side2-layout-available-p))
         (%refuse continuation "restart Generix to load the rebuilt side2 client library"))
        (t (multiple-value-bind (sent problem) (%send daemon (%edit-reply daemon continuation) send)
             (if sent t (%refuse continuation problem))))))

(defun %name-problem (name what)
  (cond ((not (stringp name)) (format nil "~A must be text" what))
        ((zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) name)))
         (format nil "~A is empty" what))
        ((> (length name) 256) (format nil "~A is too long" what))
        ((find (code-char 0) name) (format nil "~A has a NUL in it" what))))

(defun side2-create-space (endpoint name &key (cwd "") continuation)
  "Ask the side2d of ENDPOINT for a new Space called NAME working in CWD.
side2d adds it without selecting it. Returns true when the request was queued,
else NIL and the reason."
  (let ((daemon (endpoint-daemon endpoint)) (problem (%name-problem name "the Space name")))
    (cond ((null daemon) (%refuse continuation "side2d is not connected"))
          (problem (%refuse continuation problem))
          ((not (and (stringp cwd) (or (zerop (length cwd)) (char= #\/ (char cwd 0)))))
           (%refuse continuation "the working directory must be an absolute path"))
          (t (%send-edit daemon continuation
                         (lambda (handle request) (%space-create handle request name cwd)))))))

(defun side2-rename-space (space name &optional continuation)
  "Rename SPACE. Its directory, labels, metadata and active tab are kept."
  (let ((problem (%name-problem name "the Space name")))
    (if problem
        (%refuse continuation problem)
        (%send-edit (side2-object-daemon space) continuation
                    (lambda (handle request)
                      (%space-rename handle request (side2-object-id space) name))))))

(defun side2-select-space (space &optional continuation)
  "Make SPACE the daemon's active Space, as the side2 window's switcher does.
Every side2 client follows."
  (%send-edit (side2-object-daemon space) continuation
              (lambda (handle request) (%space-select handle request (side2-object-id space)))))

(defun side2-delete-space (space &optional continuation)
  "Permanently delete SPACE and its tabs via side2d's SpaceDelete RPC.
CONTINUATION receives T and NIL on Ack, or NIL and a reason string on failure."
  (cond ((not (typep space 'side2-space))
         (%refuse continuation "not a side2 Space"))
        ((not (side2-delete-available-p))
         (%refuse continuation "restart Generix to load the rebuilt side2 client library"))
        (t (%send-edit (side2-object-daemon space) continuation
                       (lambda (handle request)
                         (%space-delete handle request (side2-object-id space)))))))

(defun side2-create-terminal (daemon &key (cwd "") (cols 80) (rows 24) template argv continuation)
  "Start a shell or agent (via TEMPLATE or explicit ARGV) on DAEMON in CWD.
CONTINUATION receives the SIDE2-TERMINAL. A terminal is not in any tab until a
layout names it; one that never gets a pane keeps running and stays in the
daemon's terminal list."
  (let ((cmd-argv (or argv (and template (side2-template-argv template)))))
    (%send-edit daemon continuation
                (lambda (handle request)
                  (if (and cmd-argv (%terminal-argv-available-p))
                      (%call-with-c-argv
                       cmd-argv
                       (lambda (ptr argc)
                         (%terminal-create-argv handle request cols rows cwd ptr argc)))
                      (%terminal-create handle request cols rows cwd))))))

(defun side2-close-terminal (terminal &key (signal 0) continuation)
  "Send TerminalClose for TERMINAL (SIGNAL 0 defaults to SIGHUP on side2d).
CONTINUATION receives T and NIL on Ack, or NIL and a reason string on failure."
  (cond ((not (typep terminal 'side2-terminal))
         (%refuse continuation "not a side2 terminal"))
        ((not (and (integerp signal) (<= 0 signal 63)))
         (%refuse continuation "invalid signal number"))
        ((not (side2-delete-available-p))
         (%refuse continuation "restart Generix to load the rebuilt side2 client library"))
        (t (%send-edit (side2-object-daemon terminal) continuation
                       (lambda (handle request)
                         (%terminal-close handle request (side2-object-id terminal) signal))))))

(defun side2-clear-terminal-flags (terminal &optional continuation)
  "Send TerminalClearFlags for TERMINAL so side2d clears its attention/unread
flags and broadcasts TerminalStatusUpdate{false, false} to all connected clients
(including ws_bridge / cadrlet). Returns T when queued, else NIL and reason."
  (when (side2-cl-terminal-p terminal)
    (return-from side2-clear-terminal-flags
      (%cl-clear-terminal-flags terminal continuation)))
  (let ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal))))
    (cond ((null daemon)
           (%refuse continuation "not a side2 terminal"))
          ((not (side2-clear-flags-available-p))
           (%refuse continuation "restart Generix to load the rebuilt side2 client library"))
          ((not (side2-daemon-live-p daemon))
           (%refuse continuation "side2d is not connected"))
          (t (multiple-value-bind (sent problem)
                 (%send daemon (%edit-reply daemon continuation)
                        (lambda (handle request)
                          (%terminal-clear-flags handle request (side2-object-id terminal))))
               (if sent t (%refuse continuation problem)))))))

(defun side2-delete-terminal (terminal &key (signal 0) (remove-pane t) continuation)
  "Kill/close TERMINAL via side2d's TerminalClose RPC and (when REMOVE-PANE is
true and TERMINAL is mounted in a tab pane) remove its pane from its tab so the
sidebar updates immediately."
  (let ((pane (and remove-pane (typep terminal 'side2-terminal) (side2-terminal-pane terminal))))
    (side2-close-terminal
     terminal :signal signal
     :continuation
     (lambda (ok problem)
       (cond ((not ok)
              (when continuation (funcall continuation nil problem)))
             ((and pane (%pane-current-p pane))
              (side2-close-pane pane
                                (lambda (pane-ok pane-problem)
                                  (declare (ignore pane-ok pane-problem))
                                  (when continuation (funcall continuation t nil)))))
             (t
              (when continuation (funcall continuation t nil))))))))

(defun side2-rename-terminal-protocol (terminal name &optional continuation)
  "Rename TERMINAL via protocol Rev 7 TerminalRename (empty string \"\" clears
the custom name). CONTINUATION, if given, receives T and NIL on Ack, or NIL
and a reason string on failure. Returns true when the request was queued,
else NIL and the reason."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (name-str (cond ((null name) "")
                         ((stringp name) name)
                         (t nil))))
    (cond ((null daemon)
           (%refuse continuation "not a side2 terminal"))
          ((null name-str)
           (%refuse continuation "the terminal name must be text"))
          ((find (code-char 0) name-str)
           (%refuse continuation "the terminal name has a NUL in it"))
          ((> (length (sb-ext:string-to-octets name-str :external-format :utf-8)) 256)
           (%refuse continuation "the terminal name is too long"))
          ((not (side2-terminal-rename-available-p))
           (%refuse continuation "restart Generix to load the rebuilt side2 client library"))
          ((not (side2-daemon-live-p daemon))
           (%refuse continuation "side2d is not connected"))
          ((< (side2-daemon-version daemon) +terminal-rename-revision+)
           (%refuse continuation "side2d does not support TerminalRename (requires protocol revision 7+)"))
          (t
           (multiple-value-bind (sent problem)
               (%send daemon (%edit-reply daemon continuation)
                      (lambda (handle request)
                        (%terminal-rename handle request (side2-object-id terminal) name-str)))
             (if sent t (%refuse continuation problem)))))))

(defun %new-leaf (terminal buffer fresh)
  (cond (terminal (make-layout-node :kind :terminal :session-id (side2-object-id terminal)
                                    :fresh-p fresh))
        (buffer (make-layout-node :kind :editor :buffer-id (side2-object-id buffer)))))

(defun %with-new-leaf (daemon cwd terminal buffer continuation then &key template argv)
  "Call THEN with the layout node of a new pane showing TERMINAL or BUFFER, or
of a shell/agent started in CWD when neither is given."
  (cond ((and terminal buffer) (%refuse continuation "a pane shows a terminal or a buffer"))
        ((or terminal buffer) (funcall then (%new-leaf terminal buffer nil)))
        (t (side2-create-terminal
            daemon :cwd cwd :template template :argv argv
            :continuation (lambda (created problem)
                            (if (typep created 'side2-terminal)
                                (funcall then (%new-leaf created nil t))
                                (%refuse continuation (or problem "side2d made no terminal"))))))))

(defun side2-create-tab (space &key (title "shell") (cwd (side2-space-cwd space))
                                 terminal buffer template argv continuation)
  "Add a tab to SPACE with one pane: TERMINAL or BUFFER when given, else a new
shell or starter agent (TEMPLATE / ARGV) started in CWD. side2d makes the new
tab the Space's active one. CONTINUATION receives the SIDE2-TAB."
  (let ((daemon (side2-object-daemon space))
        (problem (%name-problem title "the tab title"))
        (tpl (%normalize-template-name template)))
    (cond (problem (%refuse continuation problem))
          ((not (side2-daemon-live-p daemon)) (%refuse continuation "side2d is not connected"))
          (t (%with-new-leaf
              daemon cwd terminal buffer continuation
              (lambda (leaf)
                (let ((octets (%pack-layout (vector leaf))))
                  (sb-sys:with-pinned-objects (octets)
                    (%send-edit daemon continuation
                                (lambda (handle request)
                                  (if (and tpl (%tab-tpl-available-p))
                                      (%tab-create-tpl handle request (side2-object-id space) title
                                                       (sb-sys:vector-sap octets) 1 cwd tpl)
                                      (%tab-create handle request (side2-object-id space) title
                                                   (sb-sys:vector-sap octets) 1 cwd)))))))
              :template tpl :argv argv)))))

(defun side2-close-tab (tab &optional continuation)
  "Close TAB. Its terminals keep running, as they do when the side2 window
closes a tab."
  (%send-edit (side2-object-daemon tab) continuation
              (lambda (handle request) (%tab-close handle request (side2-object-id tab)))))

(defun side2-select-tab (tab &optional continuation)
  "Make TAB the active tab of its Space."
  (let ((space (side2-tab-space tab)))
    (if space
        (%send-edit (side2-object-daemon tab) continuation
                    (lambda (handle request)
                      (%tab-select handle request (side2-object-id space) (side2-object-id tab))))
        (%refuse continuation "that tab is in no Space"))))

(defun %tab-current-p (tab)
  (eq tab (side2-find-tab (side2-object-daemon tab) (side2-object-id tab))))

(defun side2-update-tab-layout (tab layout &key active-leaf title (pinned :keep) (cwd "")
                                             template continuation)
  "Replace TAB's split tree with LAYOUT, a vector made by SIDE2-TAB-LAYOUT,
SIDE2-LAYOUT-SPLIT or SIDE2-LAYOUT-CLOSE from TAB as it is now. ACTIVE-LEAF
defaults to the tab's active pane where LAYOUT still has it. TITLE and PINNED
change those too. CWD is where a new shell pane restarts. CONTINUATION
receives the SIDE2-TAB."
  (let* ((daemon (side2-object-daemon tab))
         (leaves (and (vectorp layout) (side2-layout-leaves layout)))
         (active (or active-leaf
                     (let ((origin (side2-tab-active-leaf tab)))
                       (find origin leaves
                             :key (lambda (index) (layout-node-origin (aref layout index)))))
                     (first leaves)))
         (problem (and title (%name-problem title "the tab title")))
         (tpl (%normalize-template-name template)))
    (cond ((not (%tab-current-p tab)) (%refuse continuation "that tab is gone"))
          ((null leaves) (%refuse continuation "that is not a layout side2d accepts"))
          ((not (member active leaves)) (%refuse continuation "the active pane must be a leaf"))
          (problem (%refuse continuation problem))
          (t (let ((octets (%pack-layout layout)) (revision (side2-daemon-workspace-rev daemon)))
               (sb-sys:with-pinned-objects (octets)
                 (%send-edit daemon continuation
                             (lambda (handle request)
                               (if (and tpl (%tab-tpl-available-p))
                                   (%tab-update-tpl handle request (side2-object-id tab) revision title
                                                    (case pinned (:keep -1) ((nil) 0) (t 1))
                                                    active (sb-sys:vector-sap octets) (length layout)
                                                    cwd tpl)
                                   (%tab-update handle request (side2-object-id tab) revision title
                                                (case pinned (:keep -1) ((nil) 0) (t 1))
                                                active (sb-sys:vector-sap octets) (length layout)
                                                cwd))))))))))

(defun %pane-current-p (pane)
  (let ((tab (side2-pane-tab pane)))
    (and tab (%tab-current-p tab) (eq pane (side2-tab-node tab (side2-pane-index pane))))))

(defgeneric side2-object-current-p (object)
  (:documentation "True while OBJECT is still part of its daemon's workspace. A
layout edit renumbers a tab's nodes, so a pane or split held from before one
may no longer be.")
  (:method ((object t)) nil)
  (:method ((object side2-space))
    (eq object (side2-find-space (side2-object-daemon object) (side2-object-id object))))
  (:method ((object side2-tab)) (%tab-current-p object))
  (:method ((object side2-pane)) (%pane-current-p object))
  (:method ((object side2-split))
    (let ((tab (side2-split-tab object)))
      (and tab (%tab-current-p tab)
           (eq object (side2-tab-node tab (side2-split-index object)))))))

(defun %pane-cwd (pane)
  (let ((space (side2-tab-space (side2-pane-tab pane))))
    (cond ((plusp (length (side2-pane-cwd pane))) (side2-pane-cwd pane))
          (space (side2-space-cwd space))
          (t ""))))

(defun side2-split-pane (pane &key vertical terminal buffer (ratio 500) cwd template argv continuation)
  "Split PANE in two and make the new half the active pane. VERTICAL puts the
new pane to the right of PANE, otherwise below it. The new pane shows TERMINAL
or BUFFER when given, else a new shell or starter agent (TEMPLATE / ARGV)
started in CWD (defaulting to PANE's directory). CONTINUATION receives the
SIDE2-TAB."
  (let ((daemon (side2-object-daemon pane))
        (tab (side2-pane-tab pane))
        (tpl (%normalize-template-name template))
        (use-cwd nil))
    (cond ((not (%pane-current-p pane)) (%refuse continuation "that pane is gone"))
          ((not (side2-tab-editable-p tab)) (%refuse continuation "that tab's layout is damaged"))
          ((> (+ 2 (length (side2-tab-nodes tab))) +layout-max-nodes+)
           (%refuse continuation "that tab is full"))
          ((not (side2-daemon-live-p daemon)) (%refuse continuation "side2d is not connected"))
          (t (setf use-cwd (if (and (stringp cwd) (plusp (length cwd))) cwd (%pane-cwd pane)))
             (%with-new-leaf
              daemon use-cwd terminal buffer continuation
              (lambda (leaf)
                ;; A new shell took a round trip: the tab may have changed.
                (if (%pane-current-p pane)
                    (multiple-value-bind (layout active)
                        (side2-layout-split (side2-tab-layout tab) (side2-pane-index pane)
                                            vertical leaf :ratio ratio)
                      (if layout
                          (side2-update-tab-layout tab layout :active-leaf active :cwd use-cwd
                                                              :template tpl :continuation continuation)
                          (%refuse continuation "that split is not possible")))
                    (%refuse continuation "the layout changed; try again")))
              :template tpl :argv argv)))))

(defun side2-close-pane (pane &optional continuation)
  "Remove PANE from its tab; its sibling takes the room. Closing a tab's only
pane closes the tab. The pane's terminal keeps running."
  (let ((tab (side2-pane-tab pane)))
    (cond ((not (%pane-current-p pane)) (%refuse continuation "that pane is gone"))
          ((not (side2-tab-editable-p tab)) (%refuse continuation "that tab's layout is damaged"))
          ((= 1 (length (side2-tab-nodes tab))) (side2-close-tab tab continuation))
          (t (multiple-value-bind (layout active)
                 (side2-layout-close (side2-tab-layout tab) (side2-pane-index pane)
                                     (side2-tab-active-leaf tab))
               (if layout
                   (side2-update-tab-layout tab layout :active-leaf active
                                                       :continuation continuation)
                   (%refuse continuation "that pane cannot be closed")))))))

(defun side2-focus-pane (pane &optional continuation)
  "Make PANE its tab's active pane."
  (let ((tab (side2-pane-tab pane)))
    (cond ((not (%pane-current-p pane)) (%refuse continuation "that pane is gone"))
          ((not (side2-tab-editable-p tab)) (%refuse continuation "that tab's layout is damaged"))
          (t (side2-update-tab-layout tab (side2-tab-layout tab)
                                      :active-leaf (side2-pane-index pane)
                                      :continuation continuation)))))

(defun side2-set-split (split &key (vertical nil vertical-given) ratio continuation)
  "Change SPLIT's direction, its RATIO (the first child's share in thousandths,
50 to 950), or both."
  (let* ((tab (side2-split-tab split))
         (layout (and tab (%tab-current-p tab)
                      (eq split (side2-tab-node tab (side2-split-index split)))
                      (side2-tab-layout tab))))
    (cond ((null layout) (%refuse continuation "that split is gone"))
          ((and ratio (not (and (integerp ratio) (<= 50 ratio 950))))
           (%refuse continuation "a split ratio is from 50 to 950"))
          (t (let ((node (aref layout (side2-split-index split))))
               (when vertical-given (setf (layout-node-vertical-p node) (and vertical t)))
               (when ratio (setf (layout-node-ratio node) ratio))
               (side2-update-tab-layout tab layout :continuation continuation))))))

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

(defconstant +tunnel-probe-polls+ 32 "SIDE2-POLL calls between looks at a tunnel.")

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
        (format nil "~A/side2/side2d.sock" runtime)
        (format nil "/run/user/~D/side2/side2d.sock" (sb-posix:getuid)))))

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
        (endpoint-next-retry endpoint)
        (+ (get-internal-real-time)
           (* internal-time-units-per-second
              (%tunnel-retry-delay (endpoint-tunnel-attempts endpoint)))))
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
  (setf (endpoint-liveness-countdown endpoint) +tunnel-probe-polls+)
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

(defun %tunnel-upkeep ()
  "Look after the managed tunnels. Returns true when one changed state."
  (let ((changed nil))
    (dolist (endpoint *forwarded-endpoints*)
      (case (endpoint-tunnel-state endpoint)
        ((:starting :up)
         (when (and (eq (endpoint-tunnel-state endpoint) :starting)
                    (eq (endpoint-state endpoint) :connected))
           (setf (endpoint-tunnel-state endpoint) :up
                 (endpoint-tunnel-attempts endpoint) 0
                 changed t)
           (%touch))
         (when (minusp (decf (endpoint-liveness-countdown endpoint)))
           (setf (endpoint-liveness-countdown endpoint) +tunnel-probe-polls+)
           (unless (%tunnel-alive-p endpoint)
             (%kill-tunnel endpoint)
             (%tunnel-failed endpoint "the ssh tunnel exited")
             (setf changed t))))
        (:failed
         (when (and (endpoint-auto-reconnect-p endpoint)
                    (>= (get-internal-real-time) (endpoint-next-retry endpoint)))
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
                    (remote-sock (getf entry :remote-socket))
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
     (let ((handle (endpoint-handle endpoint)))
       (if handle
           (%reconnect-now handle)
           (side2-connect :endpoint endpoint)))
     (%touch)
     endpoint)
    (side2-forwarded-endpoint
     (when (endpoint-managed-p endpoint)
       (setf (endpoint-tunnel-attempts endpoint) 0)
       (%start-tunnel endpoint)
       (pushnew endpoint *forwarded-endpoints*))
     (let ((handle (endpoint-handle endpoint)))
       (if handle
           (%reconnect-now handle)
           (side2-connect :endpoint endpoint)))
     (%maybe-save-remote-hosts)
     (%touch)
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

(defun side2-transcript-find (target &key session-id harness cwd external-session-id continuation)
  "Locate the agent JSONL transcript for TARGET (a SIDE2-TERMINAL, SIDE2-AGENT,
SIDE2-DAEMON or SIDE2-ENDPOINT). CONTINUATION receives the :TRANSCRIPT-PATH (or
error) event plist on the compositor thread. Returns true when queued."
  (let* ((daemon (%transcript-daemon target))
         (terminal (typecase target
                     (side2-terminal target)
                     (side2-agent (side2-agent-terminal target))
                     (t nil)))
         (agent (typecase target
                  (side2-agent target)
                  (side2-terminal (side2-terminal-agent target))
                  (t nil)))
         (pane (and terminal (side2-terminal-pane terminal)))
         (sid (or session-id
                  (and terminal (side2-object-id terminal))
                  (and agent (side2-object-id agent))
                  0))
         (h (or harness
                (and agent (side2-agent-harness agent))
                (and pane (side2-pane-harness pane))
                ""))
         (d (or cwd (and pane (%pane-cwd pane)) ""))
         (ext (or external-session-id
                  (and agent (side2-agent-external-session-id agent))
                  "")))
    (cond ((not (side2-transcript-available-p))
           (%refuse-transcript continuation "restart Generix to load the ABI 5 side2 client library"))
          ((null daemon)
           (%refuse-transcript continuation "side2d is not connected"))
          (t (multiple-value-bind (sent problem)
                 (%send daemon continuation
                        (lambda (handle request)
                          (%transcript-find handle request sid h d ext)))
               (if sent t (%refuse-transcript continuation problem)))))))

(defun side2-transcript-tail (target path &key (offset 0) (max-bytes 262144) continuation)
  "Read up to MAX-BYTES of the transcript at PATH starting at byte OFFSET.
CONTINUATION receives the :TRANSCRIPT-CHUNK event plist."
  (let ((daemon (%transcript-daemon target)))
    (cond ((not (side2-transcript-available-p))
           (%refuse-transcript continuation "restart Generix to load the ABI 5 side2 client library"))
          ((null daemon)
           (%refuse-transcript continuation "side2d is not connected"))
          ((not (and (stringp path) (plusp (length path))))
           (%refuse-transcript continuation "a transcript path is required"))
          (t (multiple-value-bind (sent problem)
                 (%send daemon continuation
                        (lambda (handle request)
                          (%transcript-tail handle request path (max 0 offset) (max 1 max-bytes))))
               (if sent t (%refuse-transcript continuation problem)))))))

(defun side2-transcript-watch (target path &key (offset 0) (max-bytes 262144) continuation)
  "Subscribe to live incremental updates for the transcript at PATH starting at
OFFSET. CONTINUATION receives the initial :TRANSCRIPT-UPDATE reply; subsequent
pushes arrive via *SIDE2-TRANSCRIPT-LISTENER* and SIDE2-REGISTER-TRANSCRIPT-LISTENER."
  (let ((daemon (%transcript-daemon target)))
    (cond ((not (side2-transcript-available-p))
           (%refuse-transcript continuation "restart Generix to load the ABI 5 side2 client library"))
          ((null daemon)
           (%refuse-transcript continuation "side2d is not connected"))
          ((not (and (stringp path) (plusp (length path))))
           (%refuse-transcript continuation "a transcript path is required"))
          (t (multiple-value-bind (sent problem)
                 (%send daemon continuation
                        (lambda (handle request)
                          (%transcript-watch handle request path (max 0 offset) (max 1 max-bytes))))
               (if sent t (%refuse-transcript continuation problem)))))))

(defun side2-transcript-unwatch (target path &optional continuation)
  "Stop receiving live updates for the transcript at PATH."
  (let ((daemon (%transcript-daemon target)))
    (cond ((not (side2-transcript-available-p))
           (%refuse-transcript continuation "restart Generix to load the ABI 5 side2 client library"))
          ((null daemon)
           (%refuse-transcript continuation "side2d is not connected"))
          ((not (and (stringp path) (plusp (length path))))
           (%refuse-transcript continuation "a transcript path is required"))
          (t (multiple-value-bind (sent problem)
                 (%send daemon continuation
                        (lambda (handle request)
                          (%transcript-unwatch handle request path)))
               (if sent t (%refuse-transcript continuation problem)))))))

;;; ---------------------------------------------------------------------------
;;; 5g. Protocol Rev 6 ImageFetch & Daemon-Owned FleetMesh
;;; ---------------------------------------------------------------------------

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

(defun side2-fetch-image (target path &key (cwd "") (max-bytes (* 2 1024 1024)) continuation)
  "Fetch image bytes at PATH from TARGET's side2d over Protocol Rev 6 ImageFetch.
CONTINUATION receives the :IMAGE-DATA event plist (:PATH, :MIME-TYPE, :OCTETS,
:MTIME-MS) or an :ERROR/:DISCONNECTED event on the compositor thread."
  (let ((daemon (%transcript-daemon target)))
    (cond ((null daemon)
           (%refuse-transcript continuation "side2d is not connected"))
          ((not (side2-image-fetch-available-p daemon))
           (%refuse-transcript continuation
                               "side2d does not support ImageFetch (requires protocol revision 6+)"))
          ((not (and (stringp path) (plusp (length path))))
           (%refuse-transcript continuation "an image path is required"))
          (t (multiple-value-bind (sent problem)
                 (%send daemon continuation
                        (lambda (handle request)
                          (%image-fetch handle request path (or cwd "")
                                        (max 1 (min max-bytes (* 8 1024 1024))))))
               (if sent t (%refuse-transcript continuation problem)))))))

(defun %fleet-send (endpoint continuation fn)
  (let* ((ep (or endpoint (side2-primary-fleet-endpoint)))
         (daemon (and ep (endpoint-daemon ep))))
    (cond ((null ep)
           (%refuse-transcript continuation "no FleetMesh-capable side2d is connected"))
          ((not (side2-fleet-mesh-available-p ep))
           (%refuse-transcript continuation "side2d does not advertise FleetMesh"))
          ((null daemon)
           (%refuse-transcript continuation "side2d is not connected"))
          (t (multiple-value-bind (sent problem) (%send daemon continuation fn)
               (if sent t (%refuse-transcript continuation problem)))))))

(defun side2-list-fleet-peers (&optional (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Request a fresh FleetPeersListing from ENDPOINT."
  (%fleet-send endpoint continuation
               (lambda (handle request) (%fleet-peers-list handle request))))

(defun side2-upsert-fleet-peer (id ssh &key label (auto-connect t)
                                         (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Register or update a FleetMesh peer on ENDPOINT's side2d via FleetPeerUpsert."
  (cond ((not (and (stringp id) (plusp (length id))))
         (%refuse-transcript continuation "a peer id is required"))
        ((not (valid-ssh-host-p ssh))
         (%refuse-transcript continuation "that is not a host name ssh accepts"))
        (t (%fleet-send endpoint continuation
                        (lambda (handle request)
                          (%fleet-peer-upsert handle request id (or label id) ssh
                                              (if auto-connect 1 0)))))))

(defun side2-remove-fleet-peer (id &key (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Remove FleetMesh peer ID from ENDPOINT's side2d via FleetPeerRemove."
  (if (not (and (stringp id) (plusp (length id))))
      (%refuse-transcript continuation "a peer id is required")
      (%fleet-send endpoint
                   (lambda (event)
                     (when (eq (getf event :kind) :ack)
                       (let ((ep (or endpoint (side2-primary-fleet-endpoint))))
                         (when ep
                           (setf (endpoint-fleet-peers ep)
                                 (remove id (endpoint-fleet-peers ep)
                                         :key #'fleet-peer-id :test #'string=))
                           (%sync-fleet-peer-endpoints ep))))
                     (when continuation (funcall continuation event)))
                   (lambda (handle request) (%fleet-peer-remove handle request id)))))

(defun side2-reconnect-fleet-peer (id &key (endpoint (side2-primary-fleet-endpoint)) continuation)
  "Ask ENDPOINT's side2d to reconnect FleetMesh peer ID via FleetPeerReconnect."
  (if (not (and (stringp id) (plusp (length id))))
      (%refuse-transcript continuation "a peer id is required")
      (%fleet-send endpoint continuation
                   (lambda (handle request) (%fleet-peer-reconnect handle request id)))))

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
(define-presentation-type side2-tab (side2-object) "A side2 Tab: one pane layout in a Space.")
(define-presentation-type side2-pane (side2-object) "A terminal or editor pane in a side2 Tab.")
(define-presentation-type side2-split (side2-object)
  "A split in a side2 Tab's layout: two panes or splits side by side, or one above the other.")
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
                          (agent-state-label (side2-agent-state agent)))
                  (format nil "terminal #~D" (side2-object-id terminal)))))
           (buffer (format nil "edit ~A" (file-namestring (side2-buffer-path buffer))))
           (t (format nil "~(~A~) pane" (side2-pane-kind pane))))
     48)))

(defun side2-split-label (split)
  "The split's direction and the share each side has, in percent."
  (let ((share (round (side2-split-ratio split) 10)))
    (format nil "~:[top / bottom~;left | right~]  ~D:~D" (side2-split-vertical-p split)
            share (- 100 share))))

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
  (values 'side2-pane (format nil "#<SIDE2-PANE ~A>" (side2-pane-label object))))
(defmethod present-object ((object side2-split))
  (values 'side2-split (format nil "#<SIDE2-SPLIT ~A>" (side2-split-label object))))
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
                  (agent-state-label (side2-agent-state object)))))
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
  (%line pane "SHIM:    ~{~A ~A~^, ~}" (endpoint-counters object))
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
  (%line pane "LAYOUT: ~D panes, ~D splits~:[   (damaged: not editable)~;~]"
         (length (side2-tab-panes object))
         (count-if (lambda (node) (typep node 'side2-split)) (side2-tab-nodes object))
         (side2-tab-editable-p object))
  (loop for node across (side2-tab-nodes object)
        when (typep node 'side2-split) do (%link pane node))
  (pane-pill-row pane (list (%action "[SELECT TAB]" object #x7DCFFFFF 'select-side2-tab)
                            (%action "[CLOSE TAB]" object #xF7768EFF 'close-side2-tab))))

(defmethod inspect-object :after ((object side2-pane) pane)
  (pane-pill-row pane (list (%action "[SPLIT V]" object #x9ECE6AFF 'split-side2-pane-right)
                            (%action "[SPLIT H]" object #x9ECE6AFF 'split-side2-pane-down)
                            (%action "[FOCUS]" object #x7DCFFFFF 'focus-side2-pane)
                            (%action "[CLOSE PANE]" object #xF7768EFF 'close-side2-pane))))

(defmethod inspect-object ((object side2-split) pane)
  (pane-text-line pane (format nil "SIDE2 SPLIT  ~A" (side2-split-label object)) :font :ui-bold)
  (%line pane "NODE: ~D   RATIO: ~D / 1000" (side2-split-index object) (side2-split-ratio object))
  (pane-divider pane)
  (let ((tab (side2-split-tab object)))
    (%link pane tab)
    (when tab
      (%link pane (side2-tab-node tab (side2-split-first object)))
      (%link pane (side2-tab-node tab (side2-split-second object)))))
  (pane-pill-row pane (list (%action "[FLIP]" object #xBB9AF7FF 'flip-side2-split))))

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
  (%line pane "STATE:   ~A" (agent-state-label (side2-agent-state object)))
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
  (pane-text-line pane (format nil "SIDE2 PROMPT  #~D" (side2-object-id object)) :font :ui-bold)
  (pane-text-line pane (display-text (side2-prompt-question object) 160))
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
  (let ((handle (endpoint-handle endpoint)))
    (if handle
        (zerop (%reconnect-now handle))
        (and (side2-connect :endpoint endpoint) t))))

(define-command side2-refresh ((endpoint side2-endpoint)) ()
  "Ask side2d for a fresh read-only snapshot of its workspace and agents."
  (let ((handle (endpoint-handle endpoint)))
    (and handle (zerop (%refresh handle)))))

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

(define-command split-side2-pane-right ((pane side2-pane)) ()
  "Split a side2 pane with a vertical divider: a new shell opens to its right."
  (side2-split-pane pane :vertical t))

(define-command split-side2-pane-down ((pane side2-pane)) ()
  "Split a side2 pane with a horizontal divider: a new shell opens below it."
  (side2-split-pane pane :vertical nil))

(define-command focus-side2-pane ((pane side2-pane)) ()
  "Make this the active pane of its side2 tab."
  (side2-focus-pane pane))

(define-command close-side2-pane ((pane side2-pane)) ()
  "Remove a pane from its side2 tab. Its terminal keeps running."
  (side2-close-pane pane))

(define-command flip-side2-split ((split side2-split)) ()
  "Turn a side2 split from side by side to one above the other, or back."
  (side2-set-split split :vertical (not (side2-split-vertical-p split))))

(define-command reconnect-side2-host ((endpoint side2-endpoint)) ()
  "Start a remote side2d's ssh tunnel or FleetMesh peer afresh and connect to it again."
  (side2-reconnect-remote-host endpoint))

(define-command disconnect-side2-host ((endpoint side2-endpoint)) ()
  "Close the connection to a remote side2d and stop its ssh tunnel or remove its FleetMesh peer."
  (side2-disconnect-remote-host endpoint))
