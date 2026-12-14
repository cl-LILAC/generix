# Generix GBC Studio & CHROMA Wave 3 Parallel Contract

Base branch: `feat/gbc-wave3` (branched from `main` at `50669ed`).

## Shared Rules for All 4 Source-Only Workers
1. **Do NOT edit** `generix.asd`, `Makefile`, `apps/chroma/package.lisp`, `apps/chroma/ir.lisp`, `apps/gbc-studio/package.lisp`, `apps/gbc-studio/studio-ui.lisp`, or any file outside your assigned ownership list.
2. **Source-only discipline:** Do NOT run `make`, `sbcl` test suites, or `switchyard compute` from worker panes (RAM budget on `steam-machine1`). Perform careful static audits (parenthesis/string balance, C11 `-Wall -Wextra -Werror` cleanliness, exact exported symbol coverage), then commit cleanly on your worker branch.
3. **Standalone test compatibility:** Each test file should use `tests/test-helpers.lisp` (`with-checks`, `run-check`) and load `:generix/chroma` (or `:generix/gbc-studio`) plus `(unless (fboundp ...) (load ...))` for its own new Lisp file(s) so it works both standalone and after integration wires `generix.asd`.
4. **SameBoy CGB boot awareness in live tests:** `cgb_boot_fast.bin` takes ~30 frames to finish and jump to `$0100`, and WRAM is randomized on power-on. Step >= 90 frames (or wait for boot completion) before inspecting WRAM/OAM/APU.

---

## Track 1 (`feat/w3-chroma-audio-uge`) — CHROMA Chiptune Audio DSL & Thor Tracker `.uge` Importer
- **Owns:** `apps/chroma/audio.lisp`, `tests/test-chroma-audio.lisp`
- **Exports in `#:generix.chroma`:**
  - `note->gb-period (note-spec)` -> 11-bit GB frequency period (`0..2047`) for note keywords/strings like `:c4`, `:a4`, `:f#5`, `"C-4"`, or MIDI/hUGE note index `0..71` (C-3=0..B-8=71).
  - `def-sfx (name (&key (channel :ch1) ...) &body register-or-step-specs)` -> emits compact ROM data for a hardware APU SFX (CH1/CH2/CH3/CH4 register sequence) and registers a `chroma-sfx-asset` in `(program-sfx *current-program*)`.
  - `def-song (name (&key (ticks-per-row 6) title artist ...) &body body)` -> declarative 4-channel pattern song emitting ROM pattern/order/instrument tables and registering a `chroma-song-asset` in `(program-songs *current-program*)`.
  - `parse-uge-octets (octets)` & `import-uge-song (name path &key (bank :auto))` -> pure-Common-Lisp binary parser for **hUGETracker / Thor Tracker `.uge` v5 and v6** files (header version `uint32`, shortstring title/artist/comment, 15 duty instruments, 15 wave instruments, 15 noise instruments, 16×32-nibble wavetables, `uint32` pattern count + `64`-row patterns with `(note, instrument, effect_code, effect_param)`, 4 order lists, ticks-per-row, optional v6 timer/subpattern fields) producing a `chroma-song-asset` and emitting playable ROM song tables. Test against real `/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge` when present!
  - `emit-audio-driver (&key (bank :rom0) (wram-bank 0))` -> emits a real, compact, zero-dependency pure-SM83 4-channel APU music & SFX driver (`ChromaAudioInit`, `ChromaAudioPlaySong`, `ChromaAudioPlaySfx`, `ChromaAudioTick`): turns on NR52/NR51/NR50, advances song tick/row/order across CH1 (Pulse1), CH2 (Pulse2), CH3 (Wave), CH4 (Noise) with SFX override priority on CH1/CH4, so live SameBoy produces real 48 kHz PCM audio and lights up `gbc-apu-levels-into`!
  - `emit-play-sfx`, `emit-play-song`, `emit-audio-tick`.

## Track 2 (`feat/w3-controller-rewind`) — Linux evdev Gamepad & 60 Hz Rewind Ring Buffer
- **Owns:** `c/gbc_gamepad.h`, `c/gbc_gamepad.c`, `apps/gbc-studio/gamepad-rewind.lisp`, `tests/test-gbc-gamepad-rewind.lisp`
- **C library (`build/libgenerix_gamepad.so`, `-std=c11 -O2 -fPIC -Wall -Wextra -Werror`, zero external deps — pure Linux `<linux/input.h>`):**
  - `uint32_t gx_pad_abi_version(void);` (`1`)
  - `gx_pad_ctx_t *gx_pad_create(void);`
  - `void gx_pad_destroy(gx_pad_ctx_t *ctx);`
  - `int32_t gx_pad_rescan(gx_pad_ctx_t *ctx);` (scans `/dev/input/event*` non-blocking `O_RDONLY | O_NONBLOCK`, detects gamepads via `EVIOCGBIT` `BTN_GAMEPAD`/`BTN_SOUTH` or D-pad/axes, reads name via `EVIOCGNAME`, handles disconnect `ENODEV` cleanly)
  - `uint32_t gx_pad_device_count(gx_pad_ctx_t *ctx);`
  - `int32_t gx_pad_device_name(gx_pad_ctx_t *ctx, uint32_t idx, char *out, size_t cap);`
  - `uint8_t gx_pad_poll_gbc_mask(gx_pad_ctx_t *ctx);` (zero-alloc polling of evdev events -> GBC bitmask: Right=1, Left=2, Up=4, Down=8, A=16, B=32, Select=64, Start=128; supports D-pad `ABS_HAT0X/Y` + `BTN_DPAD_*` + left stick `ABS_X/Y` with deadzone + `BTN_SOUTH`/`BTN_EAST` + `BTN_SELECT`/`BTN_START`, plus `BTN_TL` exposed via `uint32_t gx_pad_poll_extra_mask(gx_pad_ctx_t *ctx)` bit 0 = L1/Rewind!)
- **Lisp (`apps/gbc-studio/gamepad-rewind.lisp`, package `#:generix.gbc-studio`):**
  - Lazy-loads `build/libgenerix_gamepad.so` with graceful fallback when absent (never errors at load time!).
  - Exports `*gbc-gamepad-mapping*`, `*gbc-gamepad-enabled-p*`, `gbc-gamepad-available-p`, `gbc-gamepad-poll-mask`, `gbc-gamepad-device-count`, `gbc-gamepad-device-name`, `gbc-gamepad-rescan`, `gbc-gamepad-close`.
  - `gbc-rewind-buffer`: circular ring buffer of in-memory save states (`make-gbc-rewind-buffer &key (capacity 180) (interval-frames 4)` -> ~12 seconds of rewind at 60 FPS with minimal RAM!), `gbc-rewind-push (buf machine &key force)` (pushes snapshot every `interval-frames`), `gbc-rewind-step-back (buf machine)` (restores previous snapshot cleanly), `gbc-rewind-clear`, `gbc-rewind-can-step-back-p`, `rewind-capacity`, `rewind-count`, `rewind-interval-frames`. Works on BOTH `mock-gbc-machine` and `sameboy-machine`!

## Track 3 (`feat/w3-cdl-disasm`) — Stage-1 Deterministic CDL Disassembler & Lockstep Diff
- **Owns:** `c/gbc_sameboy_shim.h`, `c/gbc_sameboy_shim.c`, `apps/gbc-studio/cdl-lifter.lisp`, `tests/test-gbc-cdl.lisp`
- **ONLY worker allowed to modify `c/gbc_sameboy_shim.{h,c}`!** Keep ABI v1 backwards-compatible (additive functions only!).
- **CDL C flags (`uint8_t` per ROM byte, dynamically allocated to `rom_size` when CDL is enabled, freed on destroy/ROM reload):**
  - `GX_GBC_CDL_CODE        = 0x01` (executed as instruction opcode/operand byte)
  - `GX_GBC_CDL_DATA        = 0x02` (read as data from ROM)
  - `GX_GBC_CDL_TARGET      = 0x04` (branch/jump/call target address)
  - `GX_GBC_CDL_ENTRY       = 0x08` (call/interrupt/entry point `$0100` / `$0040..$0060`)
  - `GX_GBC_CDL_BANK_SWITCH = 0x10` (instruction executed around MBC ROM bank write)
- **Additive C exports:**
  - `int32_t gx_gbc_cdl_start(gx_gbc_t *ctx);`
  - `void    gx_gbc_cdl_stop(gx_gbc_t *ctx);`
  - `void    gx_gbc_cdl_reset(gx_gbc_t *ctx);`
  - `int32_t gx_gbc_cdl_active(gx_gbc_t *ctx);`
  - `uint32_t gx_gbc_cdl_size(gx_gbc_t *ctx);`
  - `int32_t gx_gbc_cdl_copy(gx_gbc_t *ctx, uint8_t *out_flags, uint32_t cap);`
  - Hook into `gx_exec_cb` & `gx_read_mem_cb` (when `ctx->cdl_active` is true, enable callbacks even if `bp_count == 0` / `wp_read_count == 0`, with zero overhead when `cdl_active == false`!).
- **Lisp (`apps/gbc-studio/cdl-lifter.lisp`, package `#:generix.gbc-studio`):**
  - FFI wrappers `gbc-cdl-start`, `gbc-cdl-stop`, `gbc-cdl-reset`, `gbc-cdl-active-p`, `gbc-cdl-snapshot` (returns `(simple-array (unsigned-byte 8) (*))`), `gbc-cdl-stats` (plist `:rom-bytes :code-bytes :data-bytes :unknown-bytes :coverage-pct :banks`).
  - `lift-rom-to-chroma (rom-octets cdl-flags &key program-name symbol-table)` -> deterministic Stage-1 lifter emitting a **valid, self-contained CHROMA Layer 1 Lisp source string** (`defchroma-program` with header metadata, per-bank `defproc`/`defdata` sections, exact SM83 S-exprs for `CODE` runs and `(db ...)` for `DATA`/unknown runs, preserving exact byte offsets so re-assembling with CHROMA reproduces the original ROM **bit-for-bit identically**!).
  - `write-lifted-chroma-file (path rom-octets cdl-flags &key program-name symbol-table)`.
  - `gbc-lockstep-diff (rom-a-octets rom-b-octets &key (frames 60) input-schedule)` -> boots both ROMs on fresh machines (SameBoy when available, else mock), runs identical frames/inputs, and compares framebuffer FNV-1a hash + CPU registers + WRAM diff!
  - `register-gbc-cdl-mcp-tools` / `unregister-gbc-cdl-mcp-tools` registering 2 MCP tools: `gbc_cdl_export_chroma` and `gbc_lockstep_diff`.

## Track 4 (`feat/w3-chroma-layer3`) — CHROMA Phase 3 Layer 3 Scene DSL & Motif Visual Editors
- **Owns:** `apps/chroma/scene-dsl.lisp`, `apps/chroma/visual-editors.lisp`, `tests/test-chroma-layer3.lisp`
- **Scene DSL (`apps/chroma/scene-dsl.lisp`, package `#:generix.chroma`):**
  - `defdialog (name &rest lines)` -> emits 0-terminated uppercase ASCII/tilemap string data for textbox display.
  - `defscene (name (&key (width 20) (height 18) (bank :auto) ...) &body clauses)` -> declarative room definition supporting:
    - `(:tiles (row-strings ...))` or tile index matrix (20×18 BG tilemap)
    - `(:collision (row-strings ...))` (`#` solid, `.` walkable -> packed collision map)
    - `(:actor name :x px :y py :tile t :palette p :dialog dlg-name :behavior ...)`
    - `(:trigger :x tx :y ty :exit target-scene :spawn-x sx :spawn-y sy)` or `(:trigger :x tx :y ty :dialog dlg-name)`
    - Registers a `chroma-scene-asset` in `(program-scenes *current-program*)` and emits ROMX tilemap + collision + actor/trigger tables.
  - `emit-scene-runtime (&key (bank :rom0))`, `emit-load-scene`, `emit-scene-tick` -> compiles Layer 3 scenes down to Layer 2 GOAL (`defwram`, `(goal ...)`, `emit-far-call`, OAM sync, tile collision check, room transition on exit trigger, and dialog flag/box!).
  - `chroma-quest` / `build-chroma-quest` -> playable 2-room pure-Lisp CGB mini-adventure (`town-square` ↔ `slime-meadow`, hero knight with tile collision, NPC sign/villager dialog trigger, and walking through the east exit transitions cleanly into Room 2 and back!).
- **Native Motif Visual Editors (`apps/chroma/visual-editors.lisp`, package `#:generix.chroma`):**
  - `ui-chroma-palette-editor` (`generix.ui:ui-node` / container): displays 4 RGB555 color swatches with live R5/G5/B5 editing, calls `chroma-hot-patch-palette` live onto `*active-gbc-studio*` when open, and `export-palette-lisp` produces copy-pasteable `(defpalette ...)` source!
  - `ui-chroma-tile-editor`: interactive 8×8 2bpp pixel canvas (click pixels to paint color index 0..3, color selector 0..3, live VRAM preview, `export-tile-lisp` produces exact ASCII `(deftile ...)` source!).
  - `ui-chroma-room-editor`: interactive 20×18 tilemap + collision overlay painter (click to paint tile or toggle solid collision `#`, place actor/trigger markers, `export-scene-lisp` produces exact `(defscene ...)` Lisp source!).
  - `chroma-visual-studio-app` + `open-chroma-visual-studio` Generix application (`ui-window-app`) with 3 tabs (`Palette`, `Tile`, `Room`) and a **0-B idle allocation footprint** (no per-frame polling!).
