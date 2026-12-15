;;;; Package definition for CHROMA (Color Hardware-Oriented Macro-Assembler).
;;;; Layer 1 of the Generix GBC GOAL tower: pure Common Lisp SM83 macro-assembler,
;;;; MBC5 bank packer/linker, declarative asset/blob compiler, and live SameBoy
;;;; hot-reload/MCP bridge.

(defpackage #:generix.chroma
  (:nicknames #:chroma)
  (:use #:cl)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:proto #:generix.protocol)
                    (#:json #:generix.json))
  (:export
   ;; Hardware Register & Memory Map Constants
   #:+rJOYP+ #:+rSB+ #:+rSC+ #:+rDIV+ #:+rTIMA+ #:+rTMA+ #:+rTAC+ #:+rIF+
   #:+rNR10+ #:+rNR11+ #:+rNR12+ #:+rNR13+ #:+rNR14+
   #:+rNR21+ #:+rNR22+ #:+rNR23+ #:+rNR24+
   #:+rNR30+ #:+rNR31+ #:+rNR32+ #:+rNR33+ #:+rNR34+
   #:+rNR41+ #:+rNR42+ #:+rNR43+ #:+rNR44+
   #:+rNR50+ #:+rNR51+ #:+rNR52+
   #:+rLCDC+ #:+rSTAT+ #:+rSCY+ #:+rSCX+ #:+rLY+ #:+rLYC+ #:+rDMA+
   #:+rBGP+ #:+rOBP0+ #:+rOBP1+ #:+rWY+ #:+rWX+
   #:+rKEY1+ #:+rVBK+
   #:+rHDMA1+ #:+rHDMA2+ #:+rHDMA3+ #:+rHDMA4+ #:+rHDMA5+
   #:+rRP+ #:+rBCPS+ #:+rBCPD+ #:+rOCPS+ #:+rOCPD+ #:+rOPRI+ #:+rSVBK+
   #:+rIE+
   #:+rom0-base+ #:+romx-base+ #:+vram-tiles+ #:+vram-map0+ #:+vram-map1+
   #:+sram-base+ #:+wram0-base+ #:+wramx-base+ #:+oam-base+ #:+hram-base+
   #:+mbc5-ram-enable+ #:+mbc5-rom-bank-lo+ #:+mbc5-rom-bank-hi+ #:+mbc5-ram-bank+
   #:+vec-vblank+ #:+vec-stat+ #:+vec-timer+ #:+vec-serial+ #:+vec-joypad+
   #:+nintendo-logo-bytes+

   ;; IR & Program Model (ir.lisp)
   #:chroma-error #:chroma-assembly-error #:chroma-link-error
   #:chroma-program #:make-chroma-program #:with-chroma-program
   #:*current-program* #:*current-section* #:*chroma-programs*
   #:program-name #:program-title #:program-cgb-mode #:program-mbc
   #:program-ram-size #:program-sections #:program-symbols #:program-placements
   #:program-rom-octets #:program-sym-text #:program-symbol-table
   #:program-palettes #:program-tiles #:program-metasprites #:program-blobs
   #:program-bank-usage #:program-compile-time-ms
   #:register-chroma-program #:find-chroma-program #:list-chroma-programs
   #:chroma-section #:make-chroma-section #:section-name #:section-kind
   #:section-bank #:section-fixed-address #:section-align #:section-items
   #:section-resolved-bank #:section-resolved-address #:section-byte-length
   #:section-slot-capacity #:section-source-form #:section-metadata
   #:in-section #:with-section #:find-section #:emit-item
   #:chroma-label #:make-chroma-label #:label-name #:label-local-p #:label-parent
   #:chroma-insn #:make-chroma-insn #:insn-op #:insn-operands #:insn-bytes
   #:insn-size #:insn-cycles #:insn-fixup #:insn-asm-text
   #:chroma-bytes #:make-chroma-bytes #:bytes-data
   #:chroma-word #:make-chroma-word #:word-expr
   #:chroma-space #:make-chroma-space #:space-count #:space-fill
   #:chroma-align #:make-chroma-align #:align-boundary #:align-fill
   #:chroma-fixup #:make-chroma-fixup #:fixup-kind #:fixup-offset #:fixup-expr #:fixup-origin-delta
   #:chroma-palette-asset #:palette-asset-name #:palette-asset-kind
   #:palette-asset-index #:palette-asset-colors-rgb555 #:palette-asset-label
   #:chroma-tile-asset #:tile-asset-name #:tile-asset-bytes #:tile-asset-count #:tile-asset-label
   #:chroma-metasprite-asset #:metasprite-asset-name #:metasprite-asset-entries #:metasprite-asset-label
   #:chroma-blob-asset #:blob-asset-name #:blob-asset-bytes #:blob-asset-label #:blob-asset-bank
   #:chroma-symbol-entry #:csym-name #:csym-bank #:csym-address #:csym-section #:csym-kind
   #:eval-chroma-expr #:normalize-symbol-name

   ;; SM83 Encoder & Structured Macros (Track 1: sm83-asm.lisp, macros.lisp)
   #:encode-sm83 #:asm #:emit-asm #:emit-bytes #:emit-word #:emit-words
   #:emit-space #:emit-align #:emit-label #:emit-local-label
   #:db #:dw #:ds #:label #:local-label #:align-to #:org-pad
   ;; Mnemonics / convenience forms
   #:ld #:ldh #:ld-hl-sp+ #:push-r #:pop-r
   #:add #:adc #:sub #:sbc #:and-a #:xor-a #:or-a #:cp-a
   #:inc #:dec #:daa #:cpl #:scf #:ccf #:nop #:halt #:stop #:di #:ei
   #:rlca #:rrca #:rla #:rra #:jp #:jr #:call-sub #:ret #:reti #:rst
   #:rlc #:rrc #:rl #:rr #:sla #:sra #:swap #:srl #:bit-op #:res-op #:set-op
   ;; Structured GOAL-style macros
   #:defchroma-program #:defproc #:definterrupt #:defdata
   #:defwram-var #:defhram-var
   #:when-flag #:unless-flag #:if-flag #:loop-while-flag
   #:repeat-b #:repeat-bc #:with-saved-regs
   #:wait-vblank #:lcd-off-safe #:lcd-on
   #:with-vram-bank #:with-wram-bank #:with-rom-bank
   #:copy-bytes #:fill-bytes
   #:load-cgb-bg-palettes #:load-cgb-obj-palettes
   #:install-oam-dma-hram #:trigger-oam-dma #:read-joypad-mask

   ;; Linker, Bank Packer & RGBDS Export (Track 2: linker.lisp, rgbds-export.lisp)
   #:assemble-program #:link-program #:write-rom-files
   #:compute-header-checksum #:compute-global-checksum #:valid-rom-size-bytes
   #:try-patch-section #:program-bank-report
   #:export-program-to-rgbds #:write-rgbds-file

   ;; Declarative Assets, Importers & Demo ROM (Track 3: assets.lisp, demo-rom.lisp)
   #:rgb888->rgb555 #:hex->rgb555 #:parse-color-rgb555
   #:encode-tile-2bpp #:encode-tileset-2bpp #:decode-tile-2bpp
   #:defpalette #:deftile #:deftileset #:defmap #:defmetasprite #:defblob
   #:import-binary-blob #:import-png-tiles #:import-aseprite-palettes #:import-aseprite-tiles
   #:build-chroma-demo-rom #:chroma-demo

   ;; Live Studio Bridge & MCP Tools (Track 4: studio-bridge.lisp)
   #:*active-chroma-program*
   #:chroma-compile-and-load #:chroma-hot-patch-palette #:chroma-hot-patch-section
   #:chroma-eval-form #:chroma-disassemble-section #:chroma-program-summary
   #:register-chroma-mcp-tools #:unregister-chroma-mcp-tools
   #:chroma-build-and-run #:chroma-reload-demo

   ;; Phase 2B Shared Schema Registry (ir.lisp)
   #:*current-entity-schema*
   #:program-structs #:program-entities #:program-vblank-queues #:program-far-trampolines
   #:chroma-field-schema #:make-chroma-field-schema
   #:field-name #:field-type #:field-offset #:field-size #:field-init
   #:field-enum-values #:field-bit-names #:field-label #:field-hi-label
   #:chroma-struct-schema #:make-chroma-struct-schema
   #:struct-name #:struct-bank #:struct-base-label #:struct-fields
   #:struct-total-size #:struct-fixed-address
   #:chroma-state-schema #:make-chroma-state-schema
   #:state-name #:state-id #:state-enter-label #:state-tick-label #:state-exit-label
   #:chroma-entity-schema #:make-chroma-entity-schema
   #:entity-name #:entity-pool-size #:entity-bank #:entity-metasprite
   #:entity-fields #:entity-states #:entity-soa-labels
   #:entity-init-label #:entity-spawn-label #:entity-despawn-label
   #:entity-go-state-label #:entity-tick-all-label #:entity-tick-table-label
   #:find-struct-schema #:find-entity-schema #:find-field-schema #:find-state-schema
   #:decode-field-value #:encode-field-value

   ;; Phase 2B Track 1: Typed WRAM Structs & Static-Lisp Expressions (types-exprs.lisp)
   #:defwram #:emit-init-struct
   #:goal #:compile-goal-form #:compile-goal-body
   #:field #:self #:set! #:inc! #:dec! #:add! #:sub! #:neg! #:clamp!
   #:set-flag! #:clear-flag! #:flag? #:state=? #:zero? #:nonzero? #:bit-set?
   #:gwhen #:gunless #:gif #:gwhile #:gtimes #:gcall #:button-held?

   ;; Phase 2B Track 2: GOAL Entities (SoA), State Machines & Runtime (entities.lisp, runtime.lisp)
   #:defentity #:go-state #:emit-entity-init-pool #:emit-entity-spawn
   #:emit-entity-despawn #:emit-entity-tick-all #:emit-entity-oam-sync
   #:emit-far-call-trampoline #:emit-far-call
   #:define-vblank-queue #:emit-vblank-queue-init #:emit-vblank-queue-push #:emit-vblank-queue-flush

   ;; Phase 2B Track 3: Playable GOAL Mini-Game Demo (goal-game.lisp)
   #:chroma-slime-arena #:build-chroma-slime-arena

   ;; Phase 2B Track 4: Semantic Debug, Cycle Profiler, Scenarios & MCP (semantic-debug.lisp, scenarios.lisp)
   #:chroma-read-struct #:chroma-write-struct-field
   #:chroma-read-entities #:chroma-force-entity-state
   #:chroma-profile-procs
   #:chroma-scenario-result #:scenario-passed-p #:scenario-checks #:scenario-frames-run
   #:scenario-screenshots #:scenario-failures
   #:*chroma-scenarios* #:defgbc-scenario #:run-gbc-scenario #:run-scenario-steps
   #:register-chroma-2b-mcp-tools #:unregister-chroma-2b-mcp-tools

   ;; Wave 3 Track 1: Chiptune Audio DSL & Thor Tracker / hUGE .uge Importer (audio.lisp)
   #:chroma-sfx-asset #:sfx-asset-name #:sfx-asset-channel #:sfx-asset-regs #:sfx-asset-label
   #:chroma-song-asset #:song-asset-name #:song-asset-title #:song-asset-artist
   #:song-asset-ticks-per-row #:song-asset-patterns #:song-asset-orders
   #:song-asset-instruments #:song-asset-waves #:song-asset-label
   #:program-sfx #:program-songs
   #:note->gb-period #:def-sfx #:def-song #:parse-uge-octets #:import-uge-song
   #:emit-audio-driver #:emit-play-sfx #:emit-play-song #:emit-audio-tick

   ;; Wave 3 Track 4: Phase 3 Layer 3 Scene DSL & Motif Visual Editors (scene-dsl.lisp, visual-editors.lisp)
   #:chroma-scene-asset #:scene-name #:scene-width #:scene-height #:scene-tiles
   #:scene-collision #:scene-actors #:scene-triggers #:scene-dialogs #:scene-exits
   #:scene-label #:scene-collision-label
   #:program-scenes #:find-scene-asset
   #:defscene #:defdialog #:emit-scene-runtime #:emit-load-scene #:emit-scene-tick
   #:chroma-quest #:build-chroma-quest
   #:ui-chroma-palette-editor #:ui-chroma-tile-editor #:ui-chroma-room-editor
   #:chroma-visual-studio-app #:open-chroma-visual-studio
   #:export-palette-lisp #:export-tile-lisp #:export-scene-lisp
   #:register-chroma-wave3-mcp-tools #:unregister-chroma-wave3-mcp-tools

   ;; Wave 4 Track 1: CHROMA Audio in Built-in Games & .uge Audition Builder (uge-audition.lisp)
   #:build-uge-audition-rom #:audition-uge-in-studio

   ;; Wave 4 Track 2: Full Live Hot-Patch (Tile, Tilemap, Workbench) (visual-editors.lisp)
   #:chroma-hot-patch-tile #:chroma-hot-patch-tilemap
   #:chroma-workbench-eval-and-patch

   ;; Wave 5 Track 1: Metasprite + Animator + Hitbox & Multi-Paradigm Map/UI Layout (maker-editors.lisp)
   #:ui-chroma-metasprite-editor #:metasprite-editor-size-mode #:metasprite-editor-frames
   #:metasprite-editor-active-frame #:metasprite-editor-hitbox #:metasprite-editor-hitbox-visible-p
   #:export-metasprite-lisp
   #:ui-chroma-layout-editor #:layout-editor-mode #:layout-editor-scroll-x
   #:export-layout-lisp

   ;; Wave 5 Track 2: 4-Ch Hardware SFX Lab & External Thor Tracker .uge Deck (sfx-uge-deck.lisp)
   #:chroma-sfx-patch #:make-chroma-sfx-patch #:sfx-patch->nr-regs
   #:export-sfx-lisp #:audition-sfx-patch
   #:ui-chroma-sfx-lab #:ui-chroma-uge-deck
   #:uge-deck-add-slot #:uge-deck-slots #:uge-deck-audition-slot #:uge-deck-channel-muted-p

   ;; Wave 5 Track 3: Hardware Budget HUD, File-Watcher & Cart Exporter (cart-workflow.lisp)
   #:compute-chroma-hardware-budget #:ui-chroma-budget-strip
   #:gbc-file-watcher #:make-gbc-file-watcher #:watcher-watch-path #:watcher-unwatch-all
   #:watcher-enabled-p #:watcher-poll
   #:export-chroma-rom-artifact #:export-chroma-single-file-cart

   ;; Wave 5 Track 4: Live Data-Table Inspector for Economy / Wave Tables (data-inspector.lisp)
   #:*chroma-table-schemas* #:chroma-table-schema #:make-chroma-table-schema
   #:defdata-table #:find-table-schema
   #:chroma-read-table #:chroma-write-table-cell
   #:ui-chroma-data-inspector
   #:register-chroma-data-mcp-tools #:unregister-chroma-data-mcp-tools

   ;; Wave 6 Track 1: Embedded Workbench CHROMA Code Editor (code-editor.lisp)
   #:ui-chroma-code-editor #:code-editor-view #:code-editor-buffer
   #:code-editor-load-text #:code-editor-load-file #:code-editor-lift-active-rom
   #:code-editor-extract-top-level-form #:code-editor-eval-form-at-cursor
   #:code-editor-build-and-run

   ;; Wave 6 Track 2: Interactive ROM Disassembler, Bank Heatmap & CHROMA Lifter (hack-lifter.lisp)
   #:chroma-discover-routines #:chroma-annotate-symbol #:chroma-verify-lift-roundtrip
   #:ui-chroma-hack-lifter

   ;; Wave 6 Track 3: Live SM83/Hex ROM Patcher & Standard IPS Codec (rom-patcher.lisp)
   #:chroma-assemble-patch-spec
   #:chroma-patch-ledger #:make-chroma-patch-ledger #:patch-ledger-entries
   #:chroma-apply-rom-patch #:chroma-toggle-rom-patch #:chroma-revert-all-patches
   #:encode-ips-patch #:decode-ips-patch #:write-ips-patch-file
   #:export-patch-ledger-chroma #:ui-chroma-rom-patcher

   ;; Wave 6 Track 4: Lockstep ROM Diff Workbench & ROM-Hacking MCP Tools (lockstep-view.lisp)
   #:chroma-diff-rom-vs-source #:ui-chroma-lockstep-view
   #:register-chroma-hack-mcp-tools #:unregister-chroma-hack-mcp-tools

   ;; Wave 7 Track 1: VRAM->ROM Provenance & Edit-Intent Agent Packet (vram-provenance.lisp)
   #:chroma-scan-rom-for-bytes #:chroma-resolve-tile-provenance
   #:chroma-resolve-selection-provenance #:chroma-format-tile-ascii
   #:chroma-build-edit-intent-packet #:chroma-copy-to-clipboard

   ;; Wave 7 Track 2: Live LCD->SPR/PAL Round-Trip & Closed-Loop Commit Bar (live-roundtrip.lisp)
   #:chroma-load-sprite-into-editor #:chroma-load-palette-into-editor
   #:chroma-editor-snapshot-bytes #:chroma-editor-modified-p #:chroma-editor-provenance
   #:chroma-revert-editor-vram #:chroma-commit-editor-to-patch
   #:chroma-emit-editor-to-code #:chroma-handoff-editor-to-agent
   #:ui-chroma-commit-bar

   ;; Wave 7 Track 3: Contextual LCD Selection Action Strip & Cross-Tool Promotions (studio-flows.lisp)
   #:ui-chroma-selection-bar #:selection-bar-summary #:selection-bar-actions
   #:chroma-promote-ram-to-data #:chroma-promote-ram-to-watchpoint
   #:chroma-promote-routine-to-patch #:chroma-promote-routine-to-code
   #:chroma-rename-symbol-live

   ;; Wave 7 Track 4: Per-ROM Session Persistence, Bookmarks & Provenance MCP (session-store.lisp)
   #:*chroma-session-dir* #:chroma-session-path-for-rom
   #:chroma-save-studio-session #:chroma-load-studio-session
   #:chroma-add-bookmark #:chroma-list-bookmarks #:chroma-remove-bookmark
   #:register-chroma-provenance-mcp-tools #:unregister-chroma-provenance-mcp-tools

   ;; Wave 8 Track 1: Cart / Project Asset Outline, Source Write-Back & MAKE->CART (cart-outline.lisp)
   #:chroma-parse-source-outline #:chroma-outline-from-program
   #:chroma-replace-source-form #:chroma-open-outline-asset
   #:ui-chroma-cart-workspace

   ;; Wave 8 Track 2: Starter Cart Scaffolds & Visual ROM Bank Map (cart-scaffolds.lisp)
   #:*chroma-scaffold-templates* #:chroma-generate-scaffold
   #:chroma-create-scaffold-project #:chroma-compute-bank-map

   ;; Wave 8 Track 3: ROM Free-Space Scanner, Detour Patcher & Blob Relocator (freespace-detour.lisp)
   #:chroma-find-free-space #:chroma-install-detour-patch
   #:chroma-relocate-blob-to-free-space
   #:register-chroma-freespace-mcp-tools #:unregister-chroma-freespace-mcp-tools

   ;; Wave 8 Track 4: Live WRAM/VRAM/OAM State Snapshot Diff & MCP Tool (state-diff.lisp)
   #:chroma-state-snapshot #:chroma-capture-state-snapshot #:chroma-diff-state-snapshots
   #:ui-chroma-state-diff-view
   #:register-chroma-state-diff-mcp-tools #:unregister-chroma-state-diff-mcp-tools))
