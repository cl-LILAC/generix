# CHROMA Studio Wave 8 — Cart Workspace, Scaffolds, Free-Space Detours & State Diff Contract

Governs 4 parallel source-only tracks on top of `feat/chroma-wave8`.
All symbols below are **already exported** in `apps/chroma/package.lisp`.

## Mandatory Generix / Common Lisp Rules (All Tracks)
1. **Strict file ownership**: Create/edit ONLY the exact 2 files assigned to your track. Do NOT edit `package.lisp`, `generix.asd`, `Makefile`, `studio-ui.lisp`, or any other track's files.
2. **Source-only**: Do NOT run `sbcl`, `make`, or tests locally (the integrator runs all verification on Switchyard).
3. **Generix UI API**:
   - Use `generix.ui:ui-invalidate` (NEVER `ui-mark-dirty`).
   - Do NOT pass unsupported `:max-w` or `:max-h` default-initargs to `generix.ui:ui-node` subclasses! Use `:min-w`, `:min-h`, `:weight` (and `ui-measure`).
   - In standalone `ui-render` unit tests, pass a real `(make-instance 'generix.ui:ui-root)` as `root`.
   - Before measuring `(sb-ext:get-bytes-consed)` for 0-B idle checks, run the canonical settlement sequence: `(sb-ext:gc :full t) (sb-impl::run-pending-finalizers) (sb-ext:gc :full t) (sleep 0.05)`.
   - Guard byte-vector checks with `(and (vectorp x) (not (stringp x)))`.
   - `with-chroma-program` returns only the program variable.
   - `gbc:gbc-mcp-tool-definitions` returns a vector (iterate with `loop ... across`).
   - `format` left-alignment in Common Lisp is `~34A` (NEVER `~-34A`).

---

## Track 1 (`feat/w8-cart-outline`) — Cart / Project Asset Outline, Source Sync & `MAKE -> CART` Widget
**Owned files ONLY:**
- `apps/chroma/cart-outline.lisp`
- `tests/test-chroma-w8-cart-outline.lisp`

**Exported API (`#:generix.chroma`):**
1. `(chroma-parse-source-outline source-text &key pathname)`
   - Scans `source-text` (top-level forms AND forms nested inside `defchroma-program` / `with-chroma-program`!) tracking exact character offsets (`:start-pos`, `:end-pos`, 1-based `:line`) safely without evaluating code (`*read-eval* nil`, reading in `#:generix.chroma` or tolerant symbol-name matching).
   - Recognizes CHROMA definers: `defchroma-program` (`:program`), `defpalette` (`:palette`), `deftile` (`:tile`), `deftileset` (`:tileset`), `defmetasprite` (`:metasprite`), `defmap` (`:map`), `defscene` (`:scene`), `def-sfx` (`:sfx`), `def-song`/`import-uge-song` (`:song`), `defwram`/`defwram-var` (`:wram`), `defentity` (`:entity`), `defdata-table` (`:data-table`), `defproc`/`definterrupt` (`:proc`).
   - Returns list of plists: `(:kind KW :name STR :line N :start-pos N :end-pos N :pathname PATH :summary STR)`.
2. `(chroma-outline-from-program program)`
   - Builds the same outline plist format directly from a live `chroma-program` (inspecting `program-palettes`, `program-tiles`, `program-metasprites`, `program-scenes`, `program-sfx`, `program-songs`, `program-structs`, `program-entities`, `program-sections`), plus any registered `*chroma-table-schemas*`.
3. `(chroma-replace-source-form source-text kind name new-form-text)`
   - Finds the matching entry `(kind, name)` via `chroma-parse-source-outline` (case-insensitive name match).
   - If found with valid `:start-pos`/`:end-pos`, surgically splices `new-form-text` in place, preserving all surrounding comments and whitespace, and returns `(VALUES updated-source t)`.
   - If not found, cleanly appends `new-form-text` (before the closing `)` of `defchroma-program` if present, else at EOF) and returns `(VALUES updated-source nil)`.
4. `(chroma-open-outline-asset app entry &key source-text)`
   - Navigates `app` (real `gbc-studio-app` or mock) to the right editor for `entry`:
     - `:palette` -> `MAKE -> :pal` (loads matching palette if live)
     - `:tile` / `:tileset` / `:metasprite` -> `MAKE -> :spr`
     - `:map` / `:scene` -> `MAKE -> :map`
     - `:sfx` -> `MAKE -> :sfx`
     - `:song` -> `MAKE -> :uge`
     - `:data-table` / `:wram` -> `MAKE -> :data`
     - `:proc` / `:entity` / `:program` -> `HACK -> :code` (loads `source-text` if provided)
   - Returns the target `(deck . tab)` cons.
5. `ui-chroma-cart-workspace` (`generix.ui:ui-node` subclass, `:app`, `:machine`, `:source-path`, `:source-text`, `:on-status`):
   - Native Motif `MAKE -> CART` dashboard (`:min-w 420 :min-h 260 :weight 1`).
   - Top bar buttons: `NEW:TRADERS`, `NEW:SHMUP`, `NEW:TOPDOWN` (call `chroma-generate-scaffold` / `chroma-create-scaffold-project` via `fboundp`), `REBUILD & RUN`, `SYNC->SRC`.
   - Left half: clickable **Asset Outline** list (kind badge `[PAL]`, `[SPR]`, `[MAP]`, `[SFX]`, `[TBL]`, `[PROC]` + name + summary; clicking opens asset via `chroma-open-outline-asset`).
   - Right half: **Visual ROM Bank Map** (calls `chroma-compute-bank-map` via `fboundp`, with clean fallback if Track 2 not yet loaded; draws per-bank 16 KiB segmented color bars for CODE / TILES / AUDIO / DATA / FREE + percentage labels).
   - **Strictly 0 B idle allocation** during `ui-render` (cache all strings/arrays by revision/source hash!).

---

## Track 2 (`feat/w8-scaffolds-bankmap`) — Starter Cart Scaffolds & Visual ROM Bank Map
**Owned files ONLY:**
- `apps/chroma/cart-scaffolds.lisp`
- `tests/test-chroma-w8-scaffolds.lisp`

**Exported API (`#:generix.chroma`):**
1. `*chroma-scaffold-templates*` -> list of template metadata plists for `(:space-traders :shmup :topdown)`:
   `(:key KW :label STR :description STR :default-title STR)`
2. `(chroma-generate-scaffold template-key &key name title)`
   - Returns a complete, readable, valid single-file `.chroma.lisp` source string using CHROMA's real macros/DSL (`in-package #:generix.chroma`, `defchroma-program`, `defpalette`, `deftile`, `defwram`, `defdata-table`/`def-sfx`/`defentity`/`defscene`, `defproc` with real SM83 VBlank/LCD/joypad loop!).
   - **CRITICAL**: All 3 templates (`:space-traders`, `:shmup`, `:topdown`) MUST actually evaluate, assemble, and link cleanly via CHROMA into valid `>= 32768`-byte `.gbc` ROMs with valid Nintendo header checksums (test this directly in `tests/test-chroma-w8-scaffolds.lisp`!).
   - `:space-traders`: Space-Traders / Drug-Wars × Shmup hybrid (HUD/economy `defdata-table` for commodities like Fuel/Spice/Chips, `defwram` player credits/cargo/hull, starship & crate tiles, CGB terminal + space palettes, VBlank main loop).
   - `:shmup`: Scrolling shmup starter (ship & enemy tiles, laser `def-sfx`, `defentity` enemy/shot pool, SCX scroll + joypad movement).
   - `:topdown`: Top-down RPG room starter (uses Layer 3 `defscene` 20×18 room + `defdialog` + hero/slime tiles + movement).
3. `(chroma-create-scaffold-project template-key output-path &key name title machine (compile-p t))`
   - Generates source via `chroma-generate-scaffold`, writes atomically to `output-path` (ensuring parent directories exist).
   - When `compile-p` is true, evaluates & compiles the scaffold safely into a `chroma-program` (preserving `*active-chroma-program*` only if `machine` is nil; loading into `machine` via `gbc:gbc-load-rom-octets` when `machine` is provided!).
   - Returns plist `(:ok t :template template-key :path (namestring output-path) :source src :program prog :rom-bytes n)`.
4. `(chroma-compute-bank-map machine &key program)`
   - Computes per-bank 16 KiB usage & segment layout from `program` (or `*active-chroma-program*` if `program` is nil and matches) OR raw ROM bytes in `machine` (`gbc:gbc-read-region machine :rom 0 sz` + optional `gbc:gbc-cdl-snapshot`).
   - Returns plist:
     `(:source (:program|:rom|:empty) :total-bytes N :bank-count B :used-bytes U :free-bytes F :banks ((:bank 0 :capacity 16384 :used U :free F :used-pct PCT :code-bytes CB :tile-bytes TB :audio-bytes AB :data-bytes DB :segments ((:kind :code|:tiles|:audio|:data|:free :start A :size S :label L) ...)) ...))`.

---

## Track 3 (`feat/w8-freespace-detour`) — ROM Free-Space Scanner, Detour Patcher & Blob Relocator
**Owned files ONLY:**
- `apps/chroma/freespace-detour.lisp`
- `tests/test-chroma-w8-freespace.lisp`

**Exported API (`#:generix.chroma`):**
1. `(chroma-find-free-space rom-or-machine &key (min-size 16) (bank nil) (fill-bytes '(#xFF #x00)) (max-results 16))`
   - Accepts either a byte vector `(and (vectorp x) (not (stringp x)))` or a `gbc:gbc-machine`.
   - Scans each 16 KiB ROM bank (or only `bank` when integer `bank` is given), excluding cartridge vectors/header `$0000..$014F` in Bank 0!
   - Finds maximal contiguous runs of any byte in `fill-bytes` of length `>= min-size`.
   - Sorts largest-first (tie-break lowest offset) and returns up to `max-results` plists:
     `((:bank B :addr CPU-ADDR :offset ROM-OFF :size N :fill-byte BVAL) ...)` where `addr` is `$0000..$3FFF` in Bank 0 and `$4000..$7FFF` in Bank >= 1.
2. `(chroma-install-detour-patch ledger machine hook-addr payload-spec &key (bank 0) (cave-bank nil) (mode :jp) (return-addr nil) (hook-size 3) (label nil))`
   - Assembles `payload-spec` (hex string, byte vector, or CHROMA SM83 Lisp) via `chroma-assemble-patch-spec`.
   - Appends return trailer:
     - If `return-addr` is an integer: appends 3 bytes `#xC3 (ldb (byte 8 0) return-addr) (ldb (byte 8 8) return-addr)` (`JP return-addr`).
     - Else if `(eq mode :call)` and payload does not end with `#xC9` (`RET`) or `#xD9` (`RETI`): appends `#xC9` (`RET`).
   - Searches for a free cave of length `>= (length full-payload)` in `(or cave-bank (if (< hook-addr #x4000) 0 (max 1 bank)))` via `chroma-find-free-space`.
   - If no cave fits, returns `(:ok nil :reason :no-free-space :needed (length full-payload))`.
   - Re-assembles `payload-spec` at `:org cave-addr` (so relative/absolute PC expressions in SM83 Lisp resolve cleanly!) + trailer.
   - Applies TWO revertible patches to `ledger` via `chroma-apply-rom-patch`:
     1. Payload at `(cave-bank, cave-addr)` with label `(format nil "~A [cave]" base-lbl)`
     2. Hook at `(eff-hook-bank, hook-addr)`: 3-byte `JP cave-addr` (`#xC3`) or `CALL cave-addr` (`#xCD`) + `(max 0 (- hook-size 3))` trailing `#x00` NOPs, with label `(format nil "~A [hook]" base-lbl)`.
   - Returns `(:ok t :cave CAVE :hook-entry E1 :payload-entry E2 :payload-bytes N)`.
3. `(chroma-relocate-blob-to-free-space ledger machine blob-bytes &key (bank nil) (label "RelocatedBlob"))`
   - Coerces `blob-bytes` to a u8 vector, locates a free cave via `chroma-find-free-space`, writes it via `chroma-apply-rom-patch`, and returns `(:ok t :cave CAVE :entry ENTRY)` (or `(:ok nil :reason :no-free-space :needed N)`).
4. MCP Tool #42: **`chroma_find_free_space`**
   - `(register-chroma-freespace-mcp-tools)` / `(unregister-chroma-freespace-mcp-tools)` + auto-call `(register-chroma-freespace-mcp-tools)` at load time.
   - Args: `min_size` (integer, default 16), `bank` (optional integer), `max_results` (integer, default 8).
   - Returns JSON `{ "count": N, "caves": [ { "bank": B, "addr": "$XXXX", "offset": OFF, "size": N, "fill_byte": "0xFF" }, ... ] }`.

---

## Track 4 (`feat/w8-state-diff`) — Live WRAM/VRAM/OAM State Snapshot Diff & MCP Tool #43
**Owned files ONLY:**
- `apps/chroma/state-diff.lisp`
- `tests/test-chroma-w8-state-diff.lisp`

**Exported API (`#:generix.chroma`):**
1. `chroma-state-snapshot` class/struct + `(chroma-capture-state-snapshot machine &key (label "Snap A"))`
   - Captures fresh copies of WRAM (`#xC000..#xDFFF` bus or `:wram` first 8 KiB + `:hram` 127 B at `$FF80..$FFFE`), `:vram` (up to 16 KiB across Bank 0 & 1 = 768 tiles × 16 B), `:oam` (40 entries via `gbc:gbc-oam-entries`), and CPU `frame-count` / `pc`.
2. `(chroma-diff-state-snapshots snap-a snap-b &key (max-wram 64) (max-tiles 32))`
   - Compares `snap-a` and `snap-b` cleanly:
     - `:wram-diffs` (up to `max-wram`): list of `(:address ADDR :before B0 :after B1 :delta (- B1 B0))` across `$C000..$DFFF` and `$FF80..$FFFE`.
     - `:wram-total-count`: total changed WRAM/HRAM bytes before truncation.
     - `:vram-tile-diffs` (up to `max-tiles`): list of `(:vram-bank VB :tile-index TI :vram-addr (+ #x8000 (* TI 16)) :changed-bytes N)` for Bank 0 (`0..383`) & Bank 1 (`0..383`).
     - `:vram-total-count`: total changed 8×8 tiles.
     - `:oam-diffs`: list of `(:index I :x0 X0 :y0 Y0 :x1 X1 :y1 Y1 :tile0 T0 :tile1 T1 :flags0 F0 :flags1 F1 :changes (KEYWORDS))` for every OAM entry where x/y/tile/flags changed.
     - `:summary`: concise summary string `"WRAM: N Δ · VRAM: M tiles · OAM: K sprites"`.
3. `ui-chroma-state-diff-view` (`generix.ui:ui-node` subclass, `:app`, `:machine`):
   - Native Motif `LAB -> DIFF` workbench widget (`:min-w 360 :min-h 240 :weight 1`).
   - Top toolbar buttons: `SNAP A`, `DIFF NOW`, `CLEAR`, filter pills `WRAM` | `VRAM` | `OAM`, and 1-click promotion buttons `->DATA`, `->WP`, `->SPR` (calling `chroma-promote-ram-to-data`, `chroma-promote-ram-to-watchpoint`, `gbc:gbc-studio-open-sprite-in-spr` via `fboundp`!).
   - Clickable row list showing color-coded diffs; clicking a row selects it (and selecting a VRAM/OAM diff row selects the corresponding live `gbc-vram-tile` / `gbc-oam-sprite`!).
   - **Strictly 0 B idle allocation** during `ui-render` (cache all formatted row strings & summary!).
4. MCP Tool #43: **`gbc_state_diff`**
   - `(register-chroma-state-diff-mcp-tools)` / `(unregister-chroma-state-diff-mcp-tools)` + auto-call `(register-chroma-state-diff-mcp-tools)` at load time.
   - Args: `action` (`"snap"` | `"diff"` | `"clear"`, required), `slot` (string, default `"default"`), `max_wram` (integer, default 32), `max_tiles` (integer, default 16).
   - Stores per-machine snapshots in a weak hash table (`:test #'eq :weakness :key`) so `"snap"` captures baseline and `"diff"` compares live machine state against the stored snapshot!
