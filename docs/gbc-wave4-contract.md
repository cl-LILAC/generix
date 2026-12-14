# Generix GBC Studio & CHROMA — Wave 4 Parallel Contract

Shared contract committed on `feat/gbc-wave4` before branching the 4 parallel source-only workers.
Every track owns strictly disjoint files; **none** of the workers may edit `generix.asd`, `Makefile`, `apps/gbc-studio/package.lisp`, `apps/chroma/package.lisp`, `apps/gbc-studio/studio-ui.lisp`, or `apps/gbc-studio/mcp-server.lisp` (Integrator owns wiring & verification on Switchyard).

---

## Track 1 (`feat/w4-chroma-audio-games`) — Audio in Built-in CHROMA Games & `.uge` Audition
- **Owned files:**
  - `apps/chroma/goal-game.lisp`
  - `apps/chroma/scene-dsl.lisp`
  - `apps/chroma/uge-audition.lisp` (NEW)
  - `tests/test-chroma-wave4-audio-games.lisp` (NEW)
- **Contract:**
  1. Wire Wave 3 `emit-audio-driver`, `def-sfx`, `def-song`, `emit-play-song`, `emit-play-sfx`, `emit-audio-tick` into `chroma-slime-arena` (hero hop/score SFX + 4-ch upbeat dungeon loop) AND `chroma-quest` (gentle BGM + NPC dialog chime SFX on `:a` + room transition SFX on exit). Preserve ALL existing WRAM structs, entity pools, scene schemas, and gameplay behavior so `test-chroma-game` (11/11) and `test-chroma-layer3` (13/13) stay 100% green!
  2. Implement `build-uge-audition-rom (path &key (title "UGEPLAY"))` -> returns `(values rom-octets program song-asset)` compiling any Thor Tracker `.uge` v5/v6 file (or raw octet vector) into a playable CGB ROM that initializes the APU, starts the song, ticks `ChromaAudioTick` every VBlank, and renders a clean CGB backdrop.
  3. Implement `audition-uge-in-studio (path &key machine)` -> builds the audition ROM and loads it into `machine` (or `*active-gbc-studio*`'s machine), returning `(values program song-asset)`.
  4. `tests/test-chroma-wave4-audio-games.lisp`: standalone `with-checks` suite verifying live SameBoy audio (`gbc-audio-available-frames > 0`, non-silent PCM via `gbc-drain-audio-into`, APU levels > 0) for `chroma-slime-arena`, `chroma-quest`, and `build-uge-audition-rom` (real `/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge` when present + synthetic v6 `.uge`).

---

## Track 2 (`feat/w4-visual-hotpatch`) — Live Tile/Room Hot-Patch & Workbench Bridge
- **Owned files:**
  - `apps/chroma/visual-editors.lisp`
  - `tests/test-chroma-wave4-hotpatch.lisp` (NEW)
- **Contract:**
  1. `chroma-hot-patch-tile (machine tile-index bytes16 &key (vram-bank 0))` -> writes 16 bytes of 2bpp tile data directly into VRAM bank `0` or `1` (`offset = (+ (* vram-bank #x2000) (* tile-index 16))`) via `gbc-write-region` with ZERO reset; returns `bytes16`.
  2. `chroma-hot-patch-tilemap (machine tiles-20x18 &key (map-base #x9800) (vram-bank 0) attrs-20x18)` -> writes a 20×18 tilemap (and optional CGB attribute map into bank 1) directly into VRAM `$9800` or `$9C00` (strided by 32 bytes/row) with ZERO reset; returns count of bytes written.
  3. Upgrade `ui-chroma-tile-editor` and `ui-chroma-room-editor` in `apps/chroma/visual-editors.lisp` with live hot-patch toggle (`:live-patch-p`, default `t`), tile index & VRAM bank selection on Tile Editor, and live propagation on every painted pixel/tile to `*active-gbc-studio*` (or explicit `:machine`), preserving 0-B idle allocation.
  4. `chroma-workbench-eval-and-patch (source-string &key machine)` -> reads/evaluates a CHROMA Lisp form string in `#:generix.chroma` (`defpalette`, `deftile`, `defscene`, `defproc`, or `defchroma-program`) and hot-patches it live into `machine` (or `*active-gbc-studio*`) without resetting when possible (`defpalette` -> `chroma-hot-patch-palette`, `deftile` -> `chroma-hot-patch-tile`, `defscene` -> `chroma-hot-patch-tilemap`, `defproc` -> `chroma-hot-patch-section` fallback to `chroma-compile-and-load`), returning a plist `(:mode :palette|:tile|:tilemap|:section|:full :ok t ...)`.
  5. `tests/test-chroma-wave4-hotpatch.lisp`: standalone `with-checks` suite verifying live VRAM tile/tilemap hot-patch (bank 0 & bank 1, zero reset), UI pointer painting live propagation, `chroma-workbench-eval-and-patch`, and 0-B idle gate.

---

## Track 3 (`feat/w4-stage2-cdl`) — Stage-2 Symbolic CDL Lifter & CDL Workbench Widget
- **Owned files:**
  - `apps/gbc-studio/cdl-lifter.lisp`
  - `tests/test-gbc-stage2-cdl.lisp` (NEW)
- **Contract:**
  1. `lift-rom-to-chroma-stage2 (rom-octets cdl-flags &key program-name symbol-table)` (and optional `:stage 2` keyword on `lift-rom-to-chroma`, keeping `:stage 1` default untouched):
     - Maps hardware I/O addresses `$FF00..$FFFF` (`$FF00` `rP1`, `$FF04` `rDIV`, `$FF0F` `rIF`, `$FF10..$FF26` `rNR10..rNR52`, `$FF40` `rLCDC`, `$FF41` `rSTAT`, `$FF42` `rSCY`, `$FF43` `rSCX`, `$FF44` `rLY`, `$FF46` `rDMA`, `$FF47..$FF49` `rBGP`/`rOBP0`/`rOBP1`, `$FF4F` `rVBK`, `$FF51..$FF55` `rHDMA1..rHDMA5`, `$FF68..$FF6B` `rBCPS`/`rBCPD`/`rOCPS`/`rOCPD`, `$FF70` `rSVBK`, `$FFFF` `rIE`) as symbolic annotations/constants on `ldh`/`ld` instructions.
     - Assigns semantic routine/vector labels (`rst_00..38`, `vblank_isr`, `stat_isr`, `timer_isr`, `serial_isr`, `joypad_isr`, `entry_0100`, `sub_B<bank>_<addr>`, `loc_B<bank>_<addr>`) and annotates detected 8-byte RGB555 CGB palette candidates & 16-byte 2bpp tile runs in data sections.
     - **CRITICAL INVARIANT:** Re-assembling the Stage-2 lifted CHROMA program MUST reproduce the original ROM **BIT-FOR-BIT `EQUALP`**!
  2. `cdl-bank-coverage-summary (machine-or-flags)` -> returns clean list of per-bank plists `(:bank B :size S :code C :data D :unknown U :coverage-pct PCT)` with total summary.
  3. `ui-gbc-cdl-view` (Motif `ui-node` subclass, `:initarg :app`) -> renders CDL active badge, overall & per-bank color-coded Code (green) / Data (amber) / Unknown (slate) bar chart, interactive clickable `START/STOP`, `RESET`, `EXPORT S1`, `EXPORT S2` controls, and 0-B idle allocation.
  4. `tests/test-gbc-stage2-cdl.lisp`: standalone `with-checks` suite proving Stage-2 lifting on live SameBoy `chroma-demo` & `chroma-quest` contains symbolic hardware register annotations (`rLCDC`/`rLY`/routine labels) AND re-assembles **BIT-FOR-BIT `EQUALP`**, plus `cdl-bank-coverage-summary` and `ui-gbc-cdl-view` render + 0-B idle gate.

---

## Track 4 (`feat/w4-power-debugger`) — RAM Search/Watch, PPU Layer Toggles & Fast-Forward
- **Owned files:**
  - `c/gbc_sameboy_shim.h`
  - `c/gbc_sameboy_shim.c`
  - `apps/gbc-studio/power-debug.lisp` (NEW)
  - `tests/test-gbc-power-debug.lisp` (NEW)
- **Contract:**
  1. **C11 SameBoy Shim (`c/gbc_sameboy_shim.{h,c}`, `-std=c11 -Wall -Wextra -Werror`):**
     - `enum gx_gbc_layer_flags { GX_GBC_LAYER_BG = 1u, GX_GBC_LAYER_OBJ = 2u, GX_GBC_LAYER_WINDOW = 4u, GX_GBC_LAYER_ALL = 7u };`
     - `void gx_gbc_set_layer_mask(gx_gbc_t *ctx, uint32_t mask);` — calls SameBoy's `GB_set_background_rendering_disabled(ctx->gb, (mask & GX_GBC_LAYER_BG) == 0u)` and `GB_set_object_rendering_disabled(ctx->gb, (mask & GX_GBC_LAYER_OBJ) == 0u)`, storing `ctx->layer_mask = mask & GX_GBC_LAYER_ALL`.
     - `uint32_t gx_gbc_get_layer_mask(gx_gbc_t *ctx);` — defaults to `GX_GBC_LAYER_ALL` (`7u`) on `gx_gbc_create`.
  2. **Lisp Power Debugger (`apps/gbc-studio/power-debug.lisp`, `in-package #:generix.gbc-studio`):**
     - Constants `+gbc-layer-bg+` (`1`), `+gbc-layer-obj+` (`2`), `+gbc-layer-window+` (`4`), `+gbc-layer-all+` (`7`).
     - Generic/methods `gbc-layer-mask (machine)`, `(setf gbc-layer-mask) (mask machine)`, `gbc-toggle-layer (machine layer)` (`:bg`, `:obj`, `:window`) working cleanly on both `sameboy-machine` (via lazy SB-ALIEN bindings) and `mock-gbc-machine`.
     - **RAM Search (`gbc-ram-search`):** `make-gbc-ram-search (&key (width :u8) (start #xC000) (end #xDFFF) (include-hram-p t))`, `ram-search-reset (search machine)`, `ram-search-filter (search machine op &optional value)` where `op` is one of `:equal`, `:not-equal`, `:greater`, `:less`, `:changed`, `:unchanged`, `:increased`, `:decreased`, returning narrowed candidate count; `ram-search-results (search &key (limit 64))` returning list of `(:address A :value V :prev P)`, `ram-search-count (search)`.
     - **RAM Watch (`gbc-ram-watch`):** `make-gbc-ram-watch ()`, `ram-watch-add (watch address &key label (width :u8))`, `ram-watch-remove (watch address)`, `ram-watch-entries (watch)`, `ram-watch-read-all (watch machine)`.
     - **Fast-Forward:** `*gbc-fast-forward-rates*` (`#(1 2 4)`), `gbc-fast-forward-multiplier (machine-or-rate)` clean helper.
     - **Motif `ui-gbc-ram-search-view`** (`ui-node` subclass, `:initarg :app`): renders `BG`/`OBJ`/`WIN` layer toggle pills, RAM Search controls (`RESET`, `CHG`, `INC`, `DEC`, `==`), top live candidates & Watch rows, 0-B idle allocation.
     - **MCP tools (`register-gbc-power-debug-mcp-tools`, auto-registered when `register-gbc-mcp-tool` is fboundp):** `gbc_ram_search` (`action`: `reset|filter|results`, `op`, `value`, `width`) and `gbc_ppu_layers` (`bg`, `obj`, `window` booleans or query).
  3. `tests/test-gbc-power-debug.lisp`: standalone `with-checks` suite testing RAM search narrowing across `:u8`/`:u16` and all 8 ops, RAM watch tracking, live SameBoy PPU layer toggling (disabling BG/OBJ measurably alters framebuffer hash!), both MCP tools, and `ui-gbc-ram-search-view` render + 0-B idle gate.
