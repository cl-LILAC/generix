;;;; Package definition for CHROMA Studio (Game Boy Color Emulator & Dev IDE).
;;;; Owned by the shared contract commit so all parallel tracks share stable exports.

(defpackage #:generix.gbc-studio
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:json #:generix.json)
                    (#:win #:generix.windows))
  (:export
   ;; Constants
   #:+gbc-screen-width+ #:+gbc-screen-height+
   #:+gbc-tileset-width+ #:+gbc-tileset-height+
   #:+gbc-tilemap-width+ #:+gbc-tilemap-height+
   #:+gbc-oam-count+
   #:+gbc-key-right+ #:+gbc-key-left+ #:+gbc-key-up+ #:+gbc-key-down+
   #:+gbc-key-a+ #:+gbc-key-b+ #:+gbc-key-select+ #:+gbc-key-start+
   #:*gbc-key-names*

   ;; Formal protocol & machine classes
   #:gbc-machine-protocol
   #:gbc-machine #:mock-gbc-machine #:sameboy-machine
   #:make-gbc-machine #:make-mock-gbc-machine #:make-sameboy-machine
   #:sameboy-available-p #:*default-boot-rom-dir* #:*gbc-shim-library-path*

   ;; Machine lifecycle & state accessors
   #:gbc-close #:gbc-open-p #:gbc-backend #:gbc-model #:gbc-rom-path #:gbc-rom-title #:gbc-rom-crc32
   #:gbc-sym-path #:gbc-symbol-table #:gbc-running-p #:gbc-last-stop
   #:gbc-load-rom #:gbc-load-rom-octets #:gbc-reload-rom #:gbc-reset
   #:gbc-load-boot-rom #:gbc-switch-model

   ;; Execution & input
   #:gbc-step-instruction #:gbc-step-frame #:gbc-step-frames
   #:gbc-step-scanline #:gbc-run-until-break
   #:gbc-key-mask #:gbc-set-button

   ;; CPU, Memory, Graphics inspection
   #:gbc-cpu-state #:make-gbc-cpu-state
   #:cpu-af #:cpu-bc #:cpu-de #:cpu-hl #:cpu-sp #:cpu-pc
   #:cpu-a #:cpu-f #:cpu-b #:cpu-c #:cpu-d #:cpu-e #:cpu-h #:cpu-l
   #:cpu-flag-z-p #:cpu-flag-n-p #:cpu-flag-h-p #:cpu-flag-c-p
   #:cpu-ime-p #:cpu-halted-p #:cpu-cgb-mode-p #:cpu-double-speed-p
   #:cpu-rom-bank #:cpu-rom0-bank #:cpu-vram-bank #:cpu-wram-bank #:cpu-sram-bank
   #:cpu-ly #:cpu-lcdc #:cpu-stat #:cpu-scx #:cpu-scy #:cpu-wx #:cpu-wy
   #:cpu-if #:cpu-ie #:cpu-total-cycles #:cpu-frame-count
   #:cpu-frame-usage #:cpu-second-usage
   #:gbc-snapshot-cpu

   #:gbc-read-u8 #:gbc-write-u8 #:gbc-read-u16 #:gbc-read-region #:gbc-write-region
   #:gbc-region-size

   #:gbc-framebuffer-octets #:gbc-blit-screen
   #:gbc-render-tileset #:gbc-render-tilemap
   #:gbc-oam-entries #:gbc-palettes

   ;; Inspection domain objects (Genera presentations)
   #:gbc-oam-sprite #:sprite-index #:sprite-x #:sprite-y #:sprite-tile
   #:sprite-flags #:sprite-height #:sprite-obscured-p #:sprite-oam-addr
   #:sprite-vram-bank #:sprite-palette-index #:sprite-x-flip-p #:sprite-y-flip-p
   #:sprite-bg-priority-p #:sprite-visible-p

   #:gbc-vram-tile #:tile-bank #:tile-index #:tile-address #:tile-pixels

   #:gbc-palette #:palette-kind #:palette-index #:palette-colors-bgra #:palette-colors-rgb555

   #:gbc-breakpoint #:bp-id #:bp-kind #:bp-address #:bp-bank #:bp-length
   #:bp-flags #:bp-symbol-name #:bp-enabled-p
   #:gbc-add-breakpoint #:gbc-remove-breakpoint #:gbc-clear-breakpoints #:gbc-list-breakpoints
   #:gbc-add-watchpoint #:gbc-remove-watchpoint #:gbc-clear-watchpoints #:gbc-list-watchpoints

   #:gbc-stop-event #:stop-reason #:stop-bp-id #:stop-pc #:stop-addr
   #:stop-bank #:stop-value #:stop-cycles-run

   #:gbc-save-slot #:slot-name #:slot-bytes #:slot-frame-count #:slot-timestamp
   #:gbc-save-state #:gbc-load-state #:gbc-list-save-slots #:gbc-delete-save-slot
   #:gbc-save-state-file #:gbc-load-state-file

   #:gbc-exec-debugger-cmd #:gbc-drain-log
   #:gbc-read-bus-slice-into
   #:gbc-audio-start #:gbc-audio-stop #:gbc-audio-running-p
   #:gbc-audio-muted-p #:gbc-audio-available-frames #:gbc-clear-audio
   #:gbc-audio-sample-rate #:gbc-drain-audio-into
   #:gbc-apu-levels-into
   #:gbc-battery-size #:gbc-load-battery #:gbc-save-battery

   ;; Symbols & Disassembler (Track 2)
   #:gbc-symbol #:sym-name #:sym-bank #:sym-address #:sym-kind #:sym-source-file #:sym-source-line
   #:gbc-symbol-table #:make-symbol-table #:symbol-table-count #:symbol-table-entries
   #:load-symbol-file #:parse-sym-stream #:parse-noi-stream #:parse-map-stream
   #:auto-discover-symbol-file
   #:resolve-symbol-by-name #:resolve-address #:format-address-with-symbol
   #:search-symbols #:read-symbol-value
   #:gbc-instruction #:insn-address #:insn-bank #:insn-bytes #:insn-length
   #:insn-mnemonic #:insn-cycles #:insn-target-address #:insn-symbol-note
   #:disassemble-instruction #:disassemble-range #:format-instruction

   ;; Studio UI & Desktop Integration (Track 3)
   #:*active-gbc-studio* #:*gbc-studios*
   #:*gbc-studio-recent-roms* #:*gbc-studio-rom-directories*
   #:gbc-studio-app #:studio-machine #:studio-active-tab #:studio-selected-object
   #:studio-scale #:studio-rom-path #:studio-status-message #:studio-view-mode
   #:ui-gbc-screen #:ui-gbc-tileset #:ui-gbc-palettes #:ui-gbc-blinkenlights
   #:gbc-studio-load-rom #:gbc-studio-reload-rom #:gbc-studio-toggle-run
   #:gbc-studio-step-frame #:gbc-studio-step-instruction #:gbc-studio-reset
   #:gbc-studio-select-tab #:gbc-studio-set-view-mode #:gbc-studio-cycle-view-mode
   #:gbc-studio-hit-test-screen #:gbc-studio-tick
   #:gbc-studio-picker-open-p #:gbc-studio-open-rom-picker #:gbc-studio-close-rom-picker
   #:gbc-studio-picker-navigate #:gbc-studio-picker-select #:gbc-studio-picker-entries
   #:gbc-read-rom-header-summary
   #:gbc-studio #:open-gbc-studio #:launch-gbc-studio-with-rom

   ;; Agentic Integration & MCP Server (Track 4 + Dedicated Dual-Mode MCP)
   #:*gbc-mcp-socket-path* #:*gbc-mcp-server*
   #:default-gbc-mcp-socket-path
   #:gbc-mcp-server #:mcp-server-running-p #:mcp-server-socket-path #:mcp-server-machine
   #:mcp-server-client-count #:mcp-server-rewind-buffer
   #:start-gbc-mcp-server #:stop-gbc-mcp-server
   #:handle-mcp-json-line #:dispatch-mcp-request
   #:gbc-mcp-tool-definitions #:gbc-mcp-resource-definitions #:gbc-mcp-prompt-definitions
   #:register-gbc-mcp-tool #:unregister-gbc-mcp-tool
   #:register-gbc-mcp-resource #:unregister-gbc-mcp-resource
   #:register-gbc-mcp-prompt #:unregister-gbc-mcp-prompt
   #:gbc-write-png-file #:gbc-capture-screen-png #:gbc-write-wav-file
   #:present-gbc-state-to-agent
   #:run-gbc-mcp-stdio #:build-gbc-mcp-core

   ;; Wave 3 Track 2: Linux evdev Gamepad & 60 Hz Rewind Ring Buffer (gamepad-rewind.lisp)
   #:*gbc-gamepad-mapping* #:*gbc-gamepad-enabled-p*
   #:gbc-gamepad-available-p #:gbc-gamepad-poll-mask #:gbc-gamepad-device-count
   #:gbc-gamepad-device-name #:gbc-gamepad-rescan #:gbc-gamepad-close
   #:gbc-rewind-buffer #:make-gbc-rewind-buffer
   #:rewind-capacity #:rewind-count #:rewind-interval-frames
   #:gbc-rewind-push #:gbc-rewind-step-back #:gbc-rewind-clear #:gbc-rewind-can-step-back-p

   ;; Wave 3 Track 3: Stage-1 Deterministic CDL Disassembler & Lockstep Diff (cdl-lifter.lisp)
   #:+cdl-flag-code+ #:+cdl-flag-data+ #:+cdl-flag-target+
   #:+cdl-flag-entry+ #:+cdl-flag-bank-switch+
   #:gbc-cdl-start #:gbc-cdl-stop #:gbc-cdl-reset #:gbc-cdl-active-p
   #:gbc-cdl-snapshot #:gbc-cdl-stats
   #:lift-rom-to-chroma #:write-lifted-chroma-file #:gbc-lockstep-diff
   #:register-gbc-cdl-mcp-tools #:unregister-gbc-cdl-mcp-tools

   ;; Wave 4 Track 3: Stage-2 Symbolic CDL Lifter & CDL Workbench Widget (cdl-lifter.lisp)
   #:lift-rom-to-chroma-stage2 #:cdl-bank-coverage-summary #:ui-gbc-cdl-view

   ;; Wave 4 Track 4: Power Debugger (RAM Search/Watch, PPU Layers, Fast-Forward) (power-debug.lisp)
   #:+gbc-layer-bg+ #:+gbc-layer-obj+ #:+gbc-layer-window+ #:+gbc-layer-all+
   #:gbc-layer-mask #:gbc-toggle-layer
   #:gbc-ram-search #:make-gbc-ram-search #:ram-search-reset #:ram-search-filter
   #:ram-search-results #:ram-search-count #:ram-search-width
   #:gbc-ram-watch #:make-gbc-ram-watch #:ram-watch-add #:ram-watch-remove
   #:ram-watch-entries #:ram-watch-read-all
   #:*gbc-fast-forward-rates* #:gbc-fast-forward-multiplier
   #:ui-gbc-ram-search-view
   #:register-gbc-power-debug-mcp-tools #:unregister-gbc-power-debug-mcp-tools

   ;; Wave 5 Unified CHROMA Studio Branding & Always-Split IDE Deck aliases (studio-ui.lisp)
   #:open-chroma #:studio-deck #:gbc-studio-select-deck

   ;; Wave 6 HACK Deck & Embedded Workbench Editor helpers (studio-ui.lisp)
   #:gbc-studio-select-hack-tab #:gbc-studio-send-to-code

   ;; Wave 7 VRAM Write-Provenance API (protocol.lisp, sameboy-backend.lisp)
   #:gbc-vram-prov-start #:gbc-vram-prov-stop #:gbc-vram-prov-reset
   #:gbc-vram-prov-active-p #:gbc-vram-prov-entry #:gbc-vram-prov-record-mock

   ;; Wave 7 Connected Studio UX hooks (studio-ui.lisp)
   #:gbc-studio-select-make-tab #:gbc-studio-open-sprite-in-spr
   #:gbc-studio-open-palette-in-pal
   #:gbc-studio-save-session #:gbc-studio-load-session
   #:studio-patch-ledger #:studio-bookmarks))
