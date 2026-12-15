# CHROMA Wave 7 — Connected Studio UX Shared Contract

This contract governs the 4 parallel source-only tracks on top of `feat/chroma-studio-ux`.
Every exported symbol listed below is **already exported** in `apps/chroma/package.lisp` and
`apps/gbc-studio/package.lisp`.

## Mandatory Generix / Common Lisp Rules (All Tracks)
1. **Strict file ownership**: Only create/edit the exact 2 files assigned to your track. Do NOT edit `package.lisp`, `generix.asd`, `Makefile`, `studio-ui.lisp`, or any other track's files.
2. **Source-only**: Do NOT run `sbcl`, `make`, or tests locally (the integrator runs all verification on Switchyard).
3. **Generix UI API**:
   - Use `generix.ui:ui-invalidate` (NEVER `ui-mark-dirty`).
   - In standalone `ui-render` unit tests, pass a real `(make-instance 'generix.ui:ui-root)` as `root`.
   - Zero-allocation idle rendering: cache formatted strings and pre-allocate scratch arrays; never call `format` or `make-array` inside `ui-render` when state hasn't changed!
   - Guard byte-vector checks with `(and (vectorp x) (not (stringp x)))` because strings are vectors in CL.
   - `with-chroma-program` returns only the program variable (discarding body return values).
   - `gbc:gbc-mcp-tool-definitions` returns a vector (iterate with `loop ... across`).
4. **Agent Handoff Boundary**: Agent Handoff emits to `HACK -> CODE` (`gbc:gbc-studio-send-to-code`) + Wayland clipboard copy only. Do NOT post to the Generix Agent Bus.

---

## Already-Implemented Base Layer (on `feat/chroma-studio-ux`)
`c/gbc_sameboy_shim.{h,c}`, `apps/gbc-studio/protocol.lisp`, and `apps/gbc-studio/sameboy-backend.lisp` provide:
- `(gbc:gbc-vram-prov-start machine)` -> enables CPU (`$8000..$97FF`) & GDMA/HDMA (`$FF55`) VRAM tile write tracking.
- `(gbc:gbc-vram-prov-stop machine)`
- `(gbc:gbc-vram-prov-reset machine)`
- `(gbc:gbc-vram-prov-active-p machine)` -> boolean
- `(gbc:gbc-vram-prov-entry machine vram-bank tile-index)` -> plist `(:valid-p BOOL :kind (:none|:cpu|:gdma|:hdma) :pc U16 :rom-bank U16 :dma-src U16)`
- `(gbc:gbc-vram-prov-record-mock machine vram-bank tile-index &key (kind :cpu) (pc #x0150) (rom-bank 0) (dma-src 0))` -> mock helper for tests.

---

## Track 1 (`feat/w7-provenance`) — VRAM -> ROM Provenance & Edit-Intent Packet
**Owned files ONLY:**
- `apps/chroma/vram-provenance.lisp`
- `tests/test-chroma-w7-provenance.lisp`

**Exported API (`#:generix.chroma`):**
1. `(chroma-scan-rom-for-bytes rom-octets pattern &key (max-matches 8))`
   - Fast linear scan of `rom-octets` (`(simple-array (unsigned-byte 8) (*))`) for exact occurrences of `pattern` (non-empty u8 vector, e.g. 16B or 32B).
   - Returns list of plists: `((:offset OFF :bank BANK :addr CPU-ADDR) ...)` where `bank = (floor off #x4000)` and `addr = (if (zerop bank) (mod off #x4000) (+ #x4000 (mod off #x4000)))`.
2. `(chroma-resolve-tile-provenance machine vram-bank tile-index &key (tile-count 1) (max-matches 8))`
   - Reads `(* tile-count 16)` bytes from `machine` `:vram` at `(+ (* vram-bank #x2000) (* tile-index 16))`.
   - Scans `machine` `:rom` via `chroma-scan-rom-for-bytes`.
   - Queries `(gbc:gbc-vram-prov-entry machine vram-bank tile-index)`.
   - Looks up writer PC symbol in `(gbc:gbc-symbol-table machine)` via `gbc:resolve-address` (guarded with `fboundp`).
   - Computes `:status`:
     - `:exact-rom` when `(= (length matches) 1)`
     - `:multi-rom` when `(> (length matches) 1)`
     - `:compressed` when `(null matches)` and `(getf writer :valid-p)` is true
     - `:unknown` otherwise
   - Returns plist:
     `(:status STATUS :vram-bank VB :tile-index TI :tile-count TC :vram-addr (+ #x8000 (* TI 16)) :tile-bytes U8VEC :matches MATCHES :writer-valid-p BOOL :writer-kind KIND :writer-pc PC :writer-bank RB :writer-symbol SYMNAME-OR-NIL :dma-src DMA-SRC :summary HUMAN-STRING)`
3. `(chroma-resolve-selection-provenance machine object)`
   - Dispatches on `object`:
     - `gbc:gbc-oam-sprite` -> uses `(gbc:sprite-vram-bank obj)`, tile `(if (= (gbc:sprite-height obj) 16) (logand (gbc:sprite-tile obj) #xFE) (gbc:sprite-tile obj))`, `:tile-count (if (= (gbc:sprite-height obj) 16) 2 1)`.
     - `gbc:gbc-vram-tile` -> uses `(gbc:tile-bank obj)`, `(gbc:tile-index obj)`, `:tile-count 1`.
     - `gbc:gbc-palette` -> returns `(:status :palette :kind (gbc:palette-kind obj) :index (gbc:palette-index obj) :summary "PAL OBJ #0 ...")`.
     - `gbc:gbc-symbol` -> returns `(:status :symbol :name (gbc:sym-name obj) :bank (gbc:sym-bank obj) :address (gbc:sym-address obj) :summary "SYM ...")`.
     - `gbc:gbc-breakpoint` -> returns `(:status :breakpoint :id (gbc:bp-id obj) :address (gbc:bp-address obj) :bank (gbc:bp-bank obj) :summary "BP ...")`.
     - otherwise `nil`.
4. `(chroma-format-tile-ascii bytes &key (width 8))`
   - Decodes 16B (8x8), 32B (8x16), or 64B (16x16) 2bpp tile bytes into a list of ASCII row strings using `".123"` characters (using `decode-tile-2bpp`).
5. `(chroma-build-edit-intent-packet machine &key object orig-bytes edited-bytes provenance palette-rgb555 notes)`
   - Builds a structured plist AND formatted prompt/Lisp string `(:packet PLIST :chroma-code STRING :prompt STRING)` containing:
     - ROM title & CRC32
     - Target VRAM bank/tile/address + provenance status + exact ROM match `(bank, addr, offset)` OR writer PC/bank/kind/symbol
     - Before/After 2bpp ASCII art + hex bytes
     - Palette RGB555 values (if provided)
     - Ready-to-paste CHROMA `(deftile ...)` / `(chroma-apply-rom-patch ...)` snippet (and when `:compressed`, notes that tile is generated/compressed by the writer routine at `$BB:$AAAA` so the agent should locate/repack the source asset or patch the loader).
6. `(chroma-copy-to-clipboard text)`
   - Attempts to copy `text` via `wl-copy` if available in PATH (non-blocking / safe `ignore-errors`), and stores last copied text in a module var so headless tests can verify it cleanly without requiring a Wayland display. Returns `t` or `:stored`.

---

## Track 2 (`feat/w7-live-roundtrip`) — Live LCD -> SPR/PAL Round-Trip & Closed-Loop Commit Bar
**Owned files ONLY:**
- `apps/chroma/live-roundtrip.lisp`
- `tests/test-chroma-w7-live-roundtrip.lisp`

Note: Call Track 1 functions (`chroma-resolve-tile-provenance`, `chroma-build-edit-intent-packet`, `chroma-copy-to-clipboard`) cleanly via direct call or `fboundp` guard so the file compiles cleanly even before Track 1 is merged into your branch (all symbols are already exported in `#:generix.chroma`!).

**Exported API (`#:generix.chroma`):**
1. `(chroma-load-sprite-into-editor editor machine sprite-or-tile &key palette-rgb555)`
   - Accepts `editor` (`ui-chroma-metasprite-editor`), `machine`, and `sprite-or-tile` (`gbc:gbc-oam-sprite` or `gbc:gbc-vram-tile`).
   - Determines `vram-bank`, `tile-base`, `size-mode` (`:8x16` if OAM sprite has height 16 else `:8x8`), and `tile-count` (`2` for `:8x16`, `1` for `:8x8`).
   - Reads the real 16B or 32B 2bpp tile bytes from `(gbc:gbc-read-region machine :vram offset (* tile-count 16))` and decodes pixels into frame 0 of `editor` (using `decode-tile-2bpp`), setting `size-mode`, `tile-base`, `vram-bank`, `sprite-name`, `active-frame = 0`.
   - Fetches real hardware palette from `(gbc:gbc-palettes machine)` (OBJ palette for `gbc-oam-sprite` using `(gbc:sprite-palette-index sprite)`, BG palette 0 for `gbc-vram-tile`, or explicit `palette-rgb555` override) and sets `(metasprite-editor-palette editor)` + `(metasprite-editor-obj-palette editor)`.
   - Stores a snapshot record (in a weak/equal hash table keyed by `editor`, so we do NOT have to modify `maker-editors.lisp` or `visual-editors.lisp`!) holding `:kind :sprite`, `:vram-bank`, `:tile-base`, `:tile-count`, `:orig-bytes` (fresh copy), `:palette-rgb555`, `:source-object`, and `:provenance` (via `chroma-resolve-tile-provenance` if fboundp).
   - Refreshes editor cache & invalidates `editor`. Returns the snapshot plist.
2. `(chroma-load-palette-into-editor editor machine palette)`
   - Accepts `editor` (`ui-chroma-palette-editor`), `machine`, and `palette` (`gbc:gbc-palette`).
   - Copies `(gbc:palette-kind palette)`, `(gbc:palette-index palette)`, `(gbc:palette-colors-rgb555 palette)` into `editor` without resetting the emulator.
   - Records snapshot in the editor snapshot table (`:kind :palette`, `:pal-kind`, `:pal-index`, `:orig-rgb555` copy of 4 RGB555 words, `:source-object palette`).
   - Invalidates `editor`. Returns the snapshot plist.
3. `(chroma-editor-snapshot-bytes editor)` -> returns original u8 byte vector (16B/32B/64B for SPR, 8B little-endian RGB555 for PAL) or `nil`.
4. `(chroma-editor-modified-p editor)` -> compares current live pixels/colors of `editor` against stored original snapshot; returns `t` if modified, `nil` otherwise.
5. `(chroma-editor-provenance editor)` -> returns cached provenance plist from snapshot (or `nil`).
6. `(chroma-revert-editor-vram editor machine)`
   - Restores original snapshot bytes back into `editor` AND live into `machine` (`chroma-hot-patch-tile` for SPR, `chroma-hot-patch-palette` for PAL) with ZERO reset. Returns `t` if reverted, `nil` if no snapshot.
7. `(chroma-commit-editor-to-patch editor ledger machine &key label)`
   - For `ui-chroma-metasprite-editor`: encodes current frame tile bytes; uses cached/fresh provenance (`chroma-resolve-tile-provenance`).
     - If provenance has `:matches` (status `:exact-rom` or `:multi-rom`), takes the first match `(:bank B :addr A)` and calls `(chroma-apply-rom-patch ledger machine addr current-bytes :bank bank :label ...)`! Updates snapshot orig-bytes to committed bytes so modified flag clears. Returns `(:ok t :entry ENTRY :provenance PROV)`.
     - Otherwise (compressed/unknown) returns `(:ok nil :reason :compressed :provenance PROV)`.
   - For `ui-chroma-palette-editor`: searches ROM for the 8-byte little-endian original palette sequence via `chroma-scan-rom-for-bytes` (if fboundp); if found, patches via `chroma-apply-rom-patch` and returns `(:ok t :entry ENTRY :match MATCH)`, else `(:ok nil :reason :not-found-in-rom)`.
8. `(chroma-emit-editor-to-code editor &key app machine)`
   - Exports CHROMA Lisp (`export-metasprite-lisp` for SPR, `export-palette-lisp` for PAL) and sends it to `HACK -> CODE` via `gbc:gbc-studio-send-to-code` when `app` is provided. Returns the generated CHROMA Lisp string.
9. `(chroma-handoff-editor-to-agent editor &key app machine notes)`
   - Calls `chroma-build-edit-intent-packet` (with graceful fallback if Track 1 not loaded yet), sends the packet's `:prompt` / `:chroma-code` to `HACK -> CODE` via `gbc:gbc-studio-send-to-code` when `app` is provided, and calls `chroma-copy-to-clipboard`. Returns the packet plist.
10. `ui-chroma-commit-bar` (`generix.ui:ui-node` subclass):
    - Initargs: `:app`, `:machine`, `:editor`, `:ledger`, `:on-status`.
    - Compact single-row Motif strip (`:min-h 32`, `:max-h 34`).
    - Displays live status pill (`SYNCED` vs `VRAM MODIFIED`), provenance summary (`ROM $BB:$AAAA` / `COMPRESSED` / `LIVE`), and 4 clickable Motif buttons:
      1. `COMMIT->PATCH` (calls `chroma-commit-editor-to-patch`; if compressed/unmatched, reports clear message to `on-status` / app status)
      2. `EMIT->CODE` (calls `chroma-emit-editor-to-code`)
      3. `AGENT PROMPT` (calls `chroma-handoff-editor-to-agent` -> emits to `HACK -> CODE` + copies prompt)
      4. `REVERT` (calls `chroma-revert-editor-vram`)
    - **Strictly 0 B allocation during idle `ui-render`** (cache formatted status/provenance strings and only refresh when state/editor changes!).

---

## Track 3 (`feat/w7-promotions`) — Contextual LCD Selection Action Strip & Cross-Tool Promotions
**Owned files ONLY:**
- `apps/chroma/studio-flows.lisp`
- `tests/test-chroma-w7-promotions.lisp`

**Exported API (`#:generix.chroma`):**
1. `ui-chroma-selection-bar` (`generix.ui:ui-node` subclass):
   - Initargs: `:app`, `:machine`, `:on-action`.
   - Compact two-line Motif strip (`:min-h 54`, `:max-h 60`) placed right beneath the LCD!
   - Line 1: Selected object badge + live ROM provenance summary (via `chroma-resolve-selection-provenance` if fboundp):
     - Exact ROM match -> teal badge `ROM $BB:$AAAA`
     - Multi ROM match -> teal badge `ROM $BB:$AAAA (+N)`
     - Compressed / DMA -> amber badge `GEN · Writer $BB:$AAAA`
     - Empty selection -> muted hint `"Click LCD sprite/tile · Double-click to edit in SPR"`
   - Line 2: Context-sensitive clickable Motif action buttons:
     - When `gbc:gbc-oam-sprite` or `gbc:gbc-vram-tile`:
       - `EDIT SPR` (`:edit-spr`) -> calls `gbc:gbc-studio-open-sprite-in-spr` (or `:on-action`)
       - `EDIT PAL` (`:edit-pal`) -> calls `gbc:gbc-studio-open-palette-in-pal` (for sprite's OBJ palette / BG pal 0)
       - `WRITER/ROM` (`:inspect-writer`) -> if compressed with writer PC, opens `HACK -> LIFT` / `CPU` at writer PC; if exact ROM match, opens `HACK -> PATCH` at matched ROM `(bank, addr)`!
       - `AGENT` (`:handoff-agent`) -> builds edit-intent packet (`chroma-build-edit-intent-packet`), emits to `HACK -> CODE`, and copies to clipboard!
     - When `gbc:gbc-palette`:
       - `EDIT PAL` (`:edit-pal`)
       - `EMIT->CODE` (`:emit-pal`)
     - When `gbc:gbc-symbol` or `gbc:gbc-breakpoint`:
       - `PATCH HERE` (`:patch-here`)
       - `OPEN LIFT` (`:open-lift`)
       - `TOGGLE BP` (`:toggle-bp`)
   - Readers: `(selection-bar-summary bar)` -> cached string; `(selection-bar-actions bar)` -> list of active `(action-kw . label)` pairs.
   - **Strictly 0 B allocation during idle `ui-render`**: track `(last-selected-object, last-prov-key)` and recompute cached summary/buttons ONLY when selection changes!
2. Cross-tool promotion functions (all work cleanly with both a real `gbc:gbc-studio-app` and a headless/mock app):
   - `(chroma-promote-ram-to-data app address &key (name nil) (type :u8) (rows 1))`
     - Creates/registers a `chroma-table-schema` (via `defdata-table` / `make-chroma-table-schema` in `*chroma-table-schemas*`) anchored at `address`, switches `app` to `MAKE` deck -> `:data` tab (if `app` is a `gbc-studio-app`), updates status message, returns the schema.
   - `(chroma-promote-ram-to-watchpoint app address &key (length 1) (flags '(:write)) (symbol-name nil))`
     - Adds a hardware watchpoint on `(gbc:studio-machine app)` via `gbc:gbc-add-watchpoint`, updates status message, returns the `gbc:gbc-breakpoint`.
   - `(chroma-promote-routine-to-patch app address &key (bank -1) label)`
     - Sets target address/bank on `app`'s `HACK -> PATCH` widget (if present) and switches `app` to `HACK -> :patch` tab. Returns plist `(:address ADDR :bank BANK :label LABEL)`.
   - `(chroma-promote-routine-to-code app address &key (bank -1) (max-insns 24) label)`
     - Disassembles/lifts up to `max-insns` at `(address, bank)` into CHROMA Layer 1 Lisp text and sends it to `HACK -> CODE` via `gbc:gbc-studio-send-to-code`. Returns the generated string.
   - `(chroma-rename-symbol-live app address new-name &key (bank -1) (kind :label))`
     - Calls `(chroma-annotate-symbol (gbc:studio-machine app) address new-name :bank bank :kind kind)`, updates `app` status message, returns the `gbc:gbc-symbol`.

---

## Track 4 (`feat/w7-session-persist`) — Per-ROM Session Persistence, Bookmarks & `chroma_vram_provenance` MCP Tool
**Owned files ONLY:**
- `apps/chroma/session-store.lisp`
- `tests/test-chroma-w7-session-store.lisp`

**Exported API (`#:generix.chroma`):**
1. `*chroma-session-dir*` (default `nil` -> resolves to `~/.local/share/generix/chroma-sessions/`).
2. `(chroma-session-path-for-rom rom-path &key rom-crc32 rom-title)`
   - When `rom-path` is a non-empty string/pathname pointing to a writable directory, returns sidecar pathname `<rom-path>.chroma-session.sexp` (or `<dir>/<name>.chroma-session.sexp`).
   - When `rom-path` is `nil` (in-memory ROM), returns a deterministic path under `*chroma-session-dir*` keyed by CRC32 hex + sanitized title.
3. Bookmarks API (stored per app/machine or in a session bookmark store):
   - `(chroma-add-bookmark target address &key (bank -1) label note)` -> adds/updates bookmark plist `(:address ADDR :bank BANK :label LABEL :note NOTE)` on `target` (`gbc-studio-app` or `gbc-machine`) and returns it.
   - `(chroma-list-bookmarks target)` -> returns list of bookmark plists sorted by address.
   - `(chroma-remove-bookmark target address &key (bank -1))` -> removes matching bookmark, returns `t`/`nil`.
4. `(chroma-save-studio-session app &key path)`
   - Serializes a clean, readable S-expression with header `(:chroma-studio-session :version 1 ...)` containing:
     - `:rom-title`, `:rom-crc32`, `:rom-path`
     - `:symbols` -> list of `(:name :bank :address :kind)` from `(gbc:gbc-symbol-table machine)`
     - `:patches` -> list of `(:label :address :bank :rom-offset :region :enabled-p :asm-text :patched-hex :original-hex)` from ledger (via `gbc:studio-patch-ledger` if fboundp, or explicit ledger slot)
     - `:tables` -> list of user/custom `chroma-table-schema` specs `(:name :base-address :row-count :row-stride :columns)`
     - `:bookmarks` -> list from `(chroma-list-bookmarks app)`
   - Writes atomically via `<path>.tmp` + `rename-file` with `(*print-readably* nil *print-pretty* t *package* (find-package :keyword))` (or standard safe printed keywords/strings/integers). Returns `(namestring final-path)`.
5. `(chroma-load-studio-session app &key path (apply-patches-p t))`
   - Reads S-expression safely with `(*read-eval* nil)`. Validates `:chroma-studio-session` header.
   - Restores `:symbols` into machine's `gbc-symbol-table` (creating one via `gbc:make-symbol-table` if nil, using `chroma-annotate-symbol`).
   - Restores `:tables` into `*chroma-table-schemas*` via `make-chroma-table-schema`.
   - Restores `:bookmarks` via `chroma-add-bookmark`.
   - Restores `:patches` into app's patch ledger (via `chroma-apply-rom-patch`, and toggles off any entry with `:enabled-p nil` if `apply-patches-p` is true).
   - Returns summary plist `(:loaded-p t :path PATH :symbols N :patches N :tables N :bookmarks N)` (or `(:loaded-p nil)` if file missing).
6. MCP Tool #41: **`chroma_vram_provenance`**
   - `(register-chroma-provenance-mcp-tools)` / `(unregister-chroma-provenance-mcp-tools)`
   - Auto-called at file load time (`(register-chroma-provenance-mcp-tools)`), matching Wave 5 & Wave 6 convention.
   - Tool schema:
     - Name: `"chroma_vram_provenance"`
     - Description: `"Resolve VRAM tile provenance: exact ROM byte offset/bank matches plus SameBoy live VRAM writer PC/bank/GDMA/HDMA info and 2bpp ASCII preview."`
     - Properties: `vram_bank` (integer 0..1, default 0), `tile_index` (integer 0..383, required), `tile_count` (integer 1..4, default 1).
     - Handler calls `chroma-resolve-tile-provenance` (if fboundp) + `chroma-format-tile-ascii` (if fboundp) and returns clean JSON object with `status`, `vram_bank`, `tile_index`, `vram_addr`, `matches`, `writer`, `ascii`, `summary`.
