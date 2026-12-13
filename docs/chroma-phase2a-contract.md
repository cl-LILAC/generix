# CHROMA Phase 2A — Parallel Architecture Contract

## Overview

**CHROMA** (*Color Hardware-Oriented Macro-Assembler*) is Layer 1 of Generix's
GOAL-inspired Game Boy Color development tower (`generix/chroma` in `apps/chroma/`).
It provides a pure Common Lisp Sharp SM83 macro-assembler, MBC5 bank packer/linker,
declarative asset & binary blob compiler, `.gbc` + `.sym` emitter, and live
SameBoy hot-reload + MCP tools.

All 4 worker branches start from this contract commit and MUST respect strict file ownership.

## Locked Contract Files (DO NOT MODIFY in worker branches)

- `apps/gbc-studio/package.lisp`, `apps/gbc-studio/mcp-server.lisp` (added `register-gbc-mcp-tool` / `unregister-gbc-mcp-tool`)
- `apps/chroma/package.lisp` — `#:generix.chroma` (nickname `#:chroma`) and all public exports
- `apps/chroma/ir.lisp` — hardware constants, IR structs/classes, program/section helpers, `eval-chroma-expr`
- `generix.asd`, `Makefile` — owned exclusively by the Integrator

## Worker File Ownership

| Track | Worktree / Branch | Owned Files |
|---|---|---|
| **W1: SM83 Encoder & GOAL Macros** | `generix-wt-chroma-asm` (`feat/chroma-w1-sm83-asm`) | `apps/chroma/sm83-asm.lisp`, `apps/chroma/macros.lisp`, `tests/test-chroma-asm.lisp` |
| **W2: Linker, Bank Packer & RGBDS Export** | `generix-wt-chroma-linker` (`feat/chroma-w2-linker`) | `apps/chroma/linker.lisp`, `apps/chroma/rgbds-export.lisp`, `tests/test-chroma-linker.lisp` |
| **W3: Declarative Assets, Importers & Demo ROM** | `generix-wt-chroma-assets` (`feat/chroma-w3-assets`) | `apps/chroma/assets.lisp`, `apps/chroma/demo-rom.lisp`, `tests/test-chroma-assets.lisp` |
| **W4: Live Studio Bridge & CHROMA MCP Tools** | `generix-wt-chroma-studio` (`feat/chroma-w4-studio-mcp`) | `apps/chroma/studio-bridge.lisp`, `tests/test-chroma-studio.lisp` |

## Cross-Track API Contracts

### Track 1 (`sm83-asm.lisp`, `macros.lisp`)
- `(encode-sm83 op &rest operands)` -> returns a `CHROMA-INSN` struct (bytes vector with 0 placeholder bytes for any unresolved operand, exact `insn-size`, exact `insn-cycles`, optional `chroma-fixup`, and `insn-asm-text`).
- Operand syntax:
  - 8-bit regs: `:a :b :c :d :e :h :l`
  - 16-bit regs: `:af :bc :de :hl :sp`
  - Memory indirects: `(:hl)`, `(:bc)`, `(:de)`, `(:hl+)` / `(:hli)`, `(:hl-)` / `(:hld)`, `(:c)` / `(:ff00+c)`, `(:@ expr)` (16-bit addr), `(:ff00+ expr)` (8-bit high-RAM offset, accepts either `$00..$FF` or `$FF00..$FFFF`!)
  - Condition codes: `:nz :z :nc :c`
  - Immediate integer or symbolic expression (`expr`, e.g. `#x42`, `'MainLoop`, `'(+ wVar 2)`, `'(bank Foo)`, `'(low Table)`, `'(high Table)`).
- `(emit-asm op &rest operands)` emits `(apply #'encode-sm83 op operands)` into `*current-section*`.
- `(asm &body forms)` macro lets you write clean assembly sequences (`(ld :a #x80)`, `(ldh (:ff00+ +rLCDC+) :a)`, `(label MainLoop)`, `(jr :nz .loop)`, `(db 1 2 3)`, `(dw 'Start)`).
- Data & label emitters: `emit-bytes`, `emit-word`, `emit-words`, `emit-space`, `emit-align`, `emit-label`, `emit-local-label`, plus macro forms `db`, `dw`, `ds`, `label`, `local-label`, `align-to`, `org-pad`.
- Structured macros (`macros.lisp`):
  - `(defchroma-program name (&key title (cgb-mode :cgb-only) (mbc :mbc5) (ram-size 0)) &body body)`: registers a builder thunk in `*chroma-programs*` AND defines a zero-arg function `name` returning the assembled `chroma-program` (if `assemble-program` is fboundp, else the built program).
  - `(defproc name (&key (bank :rom0) fixed-address align) &body body)`: opens section `name` (`:kind (if (or (eq bank :rom0) (eql bank 0)) :rom0 :romx)` `:bank (if (integerp bank) bank (when (eq bank :auto) :auto))`), emits global label `name`, runs `body`.
  - `(definterrupt vector-addr name &body body)`: opens `:rom0` at `fixed-address vector-addr` and emits `name`.
  - `(defdata name (&key (bank :rom0) fixed-address align) &body body)`: opens data section `name`, emits global label `name`.
  - `(defwram-var name (&optional (size 1) &key (bank 0) fixed-address))` / `(defhram-var name (&optional (size 1) &key fixed-address))`: emits WRAM0/WRAMX/HRAM variable reservation section & label.
  - Structured control flow: `when-flag`, `unless-flag`, `if-flag`, `loop-while-flag`, `repeat-b`, `repeat-bc`, `with-saved-regs`.
  - GBC hardware macros: `wait-vblank`, `lcd-off-safe`, `lcd-on`, `with-vram-bank`, `with-wram-bank`, `with-rom-bank`, `copy-bytes`, `fill-bytes`, `load-cgb-bg-palettes`, `load-cgb-obj-palettes`, `install-oam-dma-hram`, `trigger-oam-dma`, `read-joypad-mask`.

### Track 2 (`linker.lisp`, `rgbds-export.lisp`)
- `(assemble-program program)` / `(link-program program)` -> resolves all section placements (fixed ROM0, floating ROM0, fixed/auto-packed ROMX across 16 KiB banks, WRAM0 `$C000`, WRAMX `$D000`, HRAM `$FF80`, VRAM0/1 `$8000`, SRAM `$A000`), builds `program-symbols`, resolves all `chroma-fixup`s (`:u8`, `:u16`, `:s8-rel`, `:ff00+n`, `:bank`), writes Nintendo logo + header + checksums (`$0104–$014F`), populates `program-rom-octets`, `program-sym-text`, `program-symbol-table` (a live `generix.gbc-studio:gbc-symbol-table`), `program-bank-usage`, `program-compile-time-ms`, and returns `program`.
- `(write-rom-files program rom-path &key sym-path)` -> writes `.gbc` and sibling `.sym`.
- `(try-patch-section program section-name new-section)` -> re-encodes `new-section` against `program-symbols` at `old-section`'s resolved address/bank. If byte length <= `section-slot-capacity`, returns `(values patched-bytes rom-file-offset bank addr t)` (padding slack with NOP `#x00`); otherwise returns `(values nil nil nil nil nil)`.
- `(program-bank-report program)` -> list of plists `(:bank N :used B :free F :capacity 16384 :sections (...))`.
- `(export-program-to-rgbds program)` -> RGBDS `.asm` string; `(write-rgbds-file program path)`.

### Track 3 (`assets.lisp`, `demo-rom.lisp`)
- `rgb888->rgb555 (r g b)`, `hex->rgb555 (hex-str-or-int)`, `parse-color-rgb555 (spec)`.
- `encode-tile-2bpp (rows)` (8 strings of 8 chars `.`/`0`/`1`/`2`/`3` -> 16-byte `(simple-array (unsigned-byte 8) (16))`), `decode-tile-2bpp (bytes)`, `encode-tileset-2bpp (tile-list)`.
- `defpalette (name kind index colors &key (bank :rom0))` -> registers `chroma-palette-asset` on `*current-program*` AND emits 8 bytes (4 little-endian RGB555 words) under label `name`.
- `deftile (name rows &key (bank :rom0))` / `deftileset (name tiles &key (bank :rom0))` -> registers `chroma-tile-asset` AND emits 2bpp bytes under label `name`.
- `defmap (name width height entries &key attrs (bank :rom0))` -> emits tilemap bytes (and optional `<name>_ATTRS` CGB attribute map).
- `defmetasprite (name entries &key (bank :rom0))` -> registers `chroma-metasprite-asset` and emits OAM entry table.
- `defblob (name octets &key (bank :auto))` / `import-binary-blob (name path &key (bank :auto))` -> registers `chroma-blob-asset` and emits raw bytes into a ROM section with `<name>`, `<name>_END`, `<name>_SIZE`.
- `import-png-tiles (path &key max-tiles)` -> pure-CL PNG decoder returning `(values tiles-2bpp palette-rgb555 tile-count)`.
- `import-aseprite-palettes (path)` / `import-aseprite-tiles (path)` -> pure-CL `.aseprite` (magic `#xA5E0`) palette chunk (`#x2019`) & cel chunk (`#x2005`) readers.
- `demo-rom.lisp`: defines `chroma-demo` via `defchroma-program` and `build-chroma-demo-rom` — a complete pure-Lisp CGB demo ROM (4 tiles, 8 BG + 8 OBJ CGB palettes, 4 sprites, WRAM `$C000` frame counter, `$C001` joypad mask, `$C002`/`$C003` Sprite 0 X/Y moved by D-pad).

### Track 4 (`studio-bridge.lisp`)
- `chroma-compile-and-load (program-or-name &key studio machine restore-slot save-before-reload)`
- `chroma-hot-patch-palette (machine kind palette-index colors)` -> pokes 8 bytes directly into `:bgp` or `:obp` with zero reset!
- `chroma-hot-patch-section (program section-name new-section machine)` -> uses `try-patch-section` and writes directly into `:rom` via `gbc-write-region` (or signals/returns `:reload-required` if larger than slot).
- `chroma-eval-form (form-or-string &key machine studio program)` -> live-evaluates a CHROMA form (e.g. palette tweak or program rebuild) and applies to live emulator!
- `chroma-disassemble-section (program section-name)` -> list of formatted SM83 instructions + cycle totals.
- `chroma-program-summary (program)` -> structured hash-table/plist summary of ROM size, bank usage, symbols, assets.
- Registers 4 MCP tools via `generix.gbc-studio:register-gbc-mcp-tool`:
  `chroma_compile`, `chroma_eval`, `chroma_inspect_program`, `chroma_disassemble_proc`.
- Defines Generix commands `chroma-build-and-run` and `chroma-reload-demo`.

## Build & Memory Discipline

- **Workers do SOURCE WORK ONLY.** Do not launch heavy builds or SBCL test suites on `steam-machine`; the Integrator will merge all 4 tracks and run the full verification serialized via Switchyard.
- Every worker MUST commit cleanly on its own branch before reporting done.
