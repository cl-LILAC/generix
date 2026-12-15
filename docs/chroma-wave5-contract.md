# CHROMA Always-Split IDE Deck — Wave 5 Parallel Contract

Checkpoint tag before Wave 5: `gbc-studio-pre-chroma-v1`.
Layout choice: **Option B — Always-Split IDE Deck** (permanent live LCD + Budget HUD on the left; grouped `LAB | MAKE` tabs on the right; 100% of existing hardcore tools preserved).
Primary artifact: **`.gbc` ROM** (+ optional single-file **`*.chroma.lisp`** transparent share).
Music stays external (**Thor Tracker `.uge`**); code stays external (Workbench / SIDE2 / Emacs / agents).

Every worker owns strictly disjoint NEW files. **No worker** may edit `generix.asd`, `Makefile`, `apps/chroma/package.lisp`, `apps/gbc-studio/package.lisp`, `apps/gbc-studio/studio-ui.lisp`, or `apps/gbc-studio/mcp-server.lisp`. Source-only workers: do NOT run `sbcl`/`make`/`switchyard` (Integrator verifies all suites on Switchyard).

---

## Track 1 (`feat/w5-spr-map-ui`) — Metasprite/Animator/Hitbox (`SPR`) & Multi-Paradigm Map/UI Layout (`MAP/UI`)
- **Owned files (ONLY):**
  - `apps/chroma/maker-editors.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w5-spr-map.lisp` (NEW)
- **Contract:**
  1. `ui-chroma-metasprite-editor` (`ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional, `:initarg :live-patch-p` default `t`):
     - Size modes: `:8x8` (1 tile), `:8x16` (1×2 tiles), `:16x16` (2×2 tiles, default `:16x16`) via `metasprite-editor-size-mode`.
     - Multi-frame animation (`metasprite-editor-frames`, `metasprite-editor-active-frame`, up to 4 frames, clickable `FRM 0..3`, `+FRM` copy-frame button, `8x8`/`8x16`/`16x16` mode pills).
     - Hitbox overlay: `metasprite-editor-hitbox` (`(list x y w h)` in sprite-local pixels), `metasprite-editor-hitbox-visible-p` (`HB` toggle button).
     - Clickable zoom pixel canvas with 4-color OBJ palette bar; painting a pixel live-patches VRAM tiles via `chroma-hot-patch-tile` when attached to a live machine (`:machine` or `(gbc:studio-machine app)` or `gbc:*active-gbc-studio*`) with zero reset.
     - `export-metasprite-lisp (editor &key (name 'hero-ship))` emitting valid parseable `(deftile ...)` + `(defmetasprite ...)` CHROMA Lisp.
     - Strictly **0 B idle allocation**!
  2. `ui-chroma-layout-editor` (`ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional, `:initarg :live-patch-p` default `t`):
     - `layout-editor-mode`: `:room` (20×18 top-down room + `#` solid collision + actors/exits), `:strip` (32×18 scrolling BG strip for shmups/platformers with `layout-editor-scroll-x` pan controls), `:terminal` (20×18 BG/Window HUD & Drug-Wars/Space-Traders menu/table layout with border/header/row/value cell stamps!).
     - Clickable tile grid painting live to BG VRAM via `chroma-hot-patch-tilemap` (zero reset!).
     - `export-layout-lisp (editor &key (name 'sector-map))` emitting valid parseable `(defscene ...)` / `(defmap ...)` CHROMA Lisp.
     - Strictly **0 B idle allocation**!
  3. `tests/test-chroma-w5-spr-map.lisp`: standalone `with-checks` suite (loads `generix/chroma` + conditional load via `find-symbol`) verifying 8×8/8×16/16×16 metasprite painting, animation frames, hitbox overlay, live VRAM hot-patch on mock & SameBoy, Lisp export round-trip, `:room`/`:strip`/`:terminal` modes + live tilemap hot-patch, and 0-B idle gate.

---

## Track 2 (`feat/w5-sfx-uge-deck`) — 4-Ch Hardware SFX Lab (`SFX`) & External `.uge` Deck (`.UGE`)
- **Owned files (ONLY):**
  - `apps/chroma/sfx-uge-deck.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w5-sfx-uge.lisp` (NEW)
- **Contract:**
  1. `chroma-sfx-patch` struct/class + `make-chroma-sfx-patch (&key (name "SFX_CUSTOM") (channel 1) (period 1546) (sweep 0) (duty 2) (volume 14) (env-dir 0) (env-pace 2) (noise-poly #x44) (length-frames 16))`
  2. `sfx-patch->nr-regs (patch)` -> returns 5-element list `(r0 r1 r2 r3 r4)` matching real GBC hardware registers (`NR10..NR14`, `NR21..NR24`, `NR30..NR34`, `NR41..NR44`).
  3. `export-sfx-lisp (patch)` -> returns valid parseable `(def-sfx ...)` Lisp string.
  4. `audition-sfx-patch (patch &key machine)` -> triggers the real 4-channel GBC hardware sound on `machine` (or `*active-gbc-studio*`) by enabling `NR52=#x80`, `NR50=#x77`, `NR51=#xFF` and writing the channel's hardware NR registers directly (or building a minimal SFX ROM if no ROM is running), returning the written 5 register bytes.
  5. `ui-chroma-sfx-lab` (`ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Built-in presets (`LASER`, `BOOM`, `SHIELD`, `TRADE`, `JUMP`, `COIN`), `CH1..CH4` selector, interactive pitch/sweep/volume/duty/decay bars, `AUDITION` button, and live `(def-sfx ...)` preview — **0 B idle**!
  6. `ui-chroma-uge-deck` (`ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Slot list for external Thor Tracker `.uge` songs (`uge-deck-add-slot`, `uge-deck-slots`, `uge-deck-audition-slot` calling `audition-uge-in-studio`), per-channel `CH1..CH4` mute/solo controls (`uge-deck-channel-muted-p`, masking live `NR51` so channels mute/unmute cleanly on SameBoy!), live 4-channel APU level bars, and `(import-uge-song ...)` preview — **0 B idle**!
  7. `tests/test-chroma-w5-sfx-uge.lisp`: standalone `with-checks` suite verifying `sfx-patch->nr-regs`, `export-sfx-lisp` round-trip, live SameBoy `audition-sfx-patch` producing real non-silent 48 kHz PCM via `gbc-drain-audio-into` on CH1 & CH4, `ui-chroma-sfx-lab` & `ui-chroma-uge-deck` rendering/clicks (including real `main.uge` when present), CH1–CH4 mute/solo `NR51` masking, and 0-B idle gate.

---

## Track 3 (`feat/w5-cart-watch-export`) — Hardware Budget HUD, File-Watcher & Cart Exporter
- **Owned files (ONLY):**
  - `apps/chroma/cart-workflow.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w5-cart-workflow.lisp` (NEW)
- **Contract:**
  1. `compute-chroma-hardware-budget (machine &key program)` -> returns plist:
     `(:rom-used N :rom-cap C :rom-pct P :vram-used T :vram-cap 768 :vram-pct VP :oam-visible V :oam-cap 40 :max-scanline-sprites MS :scanline-cap 10 :cpu-pct F)`
     Counts non-zero 16-byte VRAM tiles across Bank 0 & Bank 1, visible OAM sprites, and exact max sprites overlapping any scanline `0..143` (respecting 8×8 vs 8×16 `LCDC` bit 2!).
  2. `ui-chroma-budget-strip` (`ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Compact horizontal Motif strip rendering color-coded `ROM`, `VRAM`, `OAM/LINE`, and `CPU%` bars (teal <70%, amber 70–89%, crimson >=90%). Caches by studio state revision so idle frames allocate **0 B**!
  3. `gbc-file-watcher`:
     - `make-gbc-file-watcher (&key (enabled-p nil) (poll-interval-ms 350))`
     - `watcher-watch-path (watcher path &key (kind :auto))` (`:rom` for `.gb`/`.gbc`, `:chroma-lisp` for `.lisp`)
     - `watcher-unwatch-all (watcher)`, `watcher-enabled-p (watcher)` (setf-able)
     - `watcher-poll (watcher machine &key preserve-slot)` -> returns `NIL` immediately with **0 B** when disabled or before poll interval; when a watched file's `file-write-date` advances, reloads `.gb`/`.gbc` (optionally preserving `preserve-slot`) or evaluates `.lisp` via `chroma-workbench-eval-and-patch` / `load`, returning `(:reloaded-path P :kind K :ok t)`!
  4. Cart Exporters:
     - `export-chroma-rom-artifact (program output-gbc-path)` -> assembles `program`, writes real `.gbc` + adjacent `.sym` (primary hardware artifact!), returns `(:gbc-path P :sym-path S :rom-bytes N :crc32 C :banks B)`.
     - `export-chroma-single-file-cart (program output-lisp-path)` -> writes a self-contained, human-readable single-file `*.chroma.lisp` transparent cart containing header comment, palettes, tiles, scenes, SFX/songs, and Lisp program definition; returns `(values path source-string)`.
  5. `tests/test-chroma-w5-cart-workflow.lisp`: standalone `with-checks` suite verifying `compute-chroma-hardware-budget` (including exact scanline sprite density detection with 8 sprites on the same scanline!), `ui-chroma-budget-strip` render + 0-B idle gate, `gbc-file-watcher` mtime change detection for both `.gbc` and `.lisp` (+ 0 B when disabled), `export-chroma-rom-artifact`, and `export-chroma-single-file-cart` round-trip.

---

## Track 4 (`feat/w5-data-table-inspector`) — Live Data-Table Inspector (`DATA`)
- **Owned files (ONLY):**
  - `apps/chroma/data-inspector.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w5-data-inspector.lisp` (NEW)
- **Contract:**
  1. `*chroma-table-schemas*` hash table + `chroma-table-schema` struct/class + `make-chroma-table-schema` + `defdata-table` macro + `find-table-schema`:
     - Declares typed record tables (e.g., Space Traders `commodities` with `(:name :ascii :size 8) (:price :u16) (:stock :u8) (:volatility :enum (:low :med :high))`, or Shmup `enemy-waves` with `(:spawn-frame :u16) (:kind :enum ...) (:x :u8) (:hp :u8)`) with `:base-address` (or `:label`), `:count`, `:stride`, `:region` (`:bus`/`:wram`/`:rom`), and `:fields` (`:u8`, `:s8`, `:u16`, `:s16`, `:fixed8.8`, `:enum`, `:bits`, `:ascii`).
  2. `chroma-read-table (machine table-or-name &key program)` -> decodes every row into plists `(:index I :address A :fields ((:field-name . decoded-value) ...))`. Also supports auto-reading any `program-structs` or `program-entities` from `program` (or `*active-chroma-program*`) when passed their name!
  3. `chroma-write-table-cell (machine table-or-name row-index field-name value &key program)` -> encodes & writes the new value directly into live emulator memory with zero reset, returning the updated decoded row.
  4. `ui-chroma-data-inspector` (`ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Table selector pills (declared `defdata-table`s + active program structs/entities), live spreadsheet rows, clickable row/field selection, `-10`/`-1`/`+1`/`+10` live value nudger buttons for real-time economy/wave balancing, and **0-B idle allocation**!
  5. `register-chroma-data-mcp-tools` / `unregister-chroma-data-mcp-tools` (auto-registered when `gbc:register-gbc-mcp-tool` is fboundp): exposes **`chroma_inspect_table`** (`table?`, `row?`, `field?`, `value?`, `program?`) -> brings total MCP tools to **38**!
  6. `tests/test-chroma-w5-data-inspector.lisp`: standalone `with-checks` suite testing `defdata-table` with `:ascii`/`:u16`/`:u8`/`:fixed8.8`/`:enum` rows, live `chroma-read-table` & `chroma-write-table-cell` on mock & SameBoy, auto-inspection of `chroma-slime-arena` entities, `ui-chroma-data-inspector` render/nudge + 0-B idle gate, and `chroma_inspect_table` MCP tool.
