# Generix GBC Studio — Phase 1 Parallel Architecture Contract

## Overview

`generix/gbc-studio` is a native Generix desktop application and agent-inspectable
Game Boy Color development IDE built over a thin C11 `libsameboy` shim (`build/libgenerix_gbc.so`).

All four parallel worker branches are created from this contract commit and must
strictly respect file ownership so the integration merge is conflict-free.

## Locked Contract Files (DO NOT MODIFY in worker branches)

- `c/gbc_sameboy_shim.h` — C11 ABI v1 shared between `c/gbc_sameboy_shim.c` and `sameboy-backend.lisp`.
- `apps/gbc-studio/package.lisp` — `#:generix.gbc-studio` package and all public exports.
- `apps/gbc-studio/protocol.lisp` — `gbc-machine-protocol`, domain classes (`gbc-cpu-state`, `gbc-oam-sprite`, `gbc-vram-tile`, `gbc-palette`, `gbc-breakpoint`, `gbc-stop-event`, `gbc-save-slot`, `gbc-symbol`, `gbc-instruction`), and `mock-gbc-machine`.
- `generix.asd`, `Makefile`, `lisp/session.lisp`, `lisp/front-panel.lisp` — owned exclusively by the Integrator.

## Worker File Ownership

| Track | Worktree / Branch | Owned Files |
|---|---|---|
| **W1: SameBoy Shim + Backend** | `generix-wt-gbc-shim` (`feat/gbc-w1-sameboy-shim`) | `c/gbc_sameboy_shim.c`, `apps/gbc-studio/sameboy-backend.lisp`, `tests/gbc-fixtures/test_rom.asm`, `tests/test-gbc-shim.lisp` |
| **W2: Symbols & SM83 Disasm** | `generix-wt-gbc-symbols` (`feat/gbc-w2-symbols-disasm`) | `apps/gbc-studio/symbols.lisp`, `apps/gbc-studio/disasm.lisp`, `tests/test-gbc-symbols.lisp` |
| **W3: Native Studio UI** | `generix-wt-gbc-ui` (`feat/gbc-w3-studio-ui`) | `apps/gbc-studio/studio-ui.lisp`, `tests/test-gbc-ui.lisp` |
| **W4: Agentic & MCP Server** | `generix-wt-gbc-agent` (`feat/gbc-w4-mcp-agentic`) | `apps/gbc-studio/agentic.lisp`, `apps/gbc-studio/mcp-server.lisp`, `scripts/gbc-mcp-bridge.py`, `tests/test-gbc-agent.lisp` |

## Cross-Track Contracts

### Track 1 (`sameboy-backend.lisp`)
- Must define `sameboy-machine` (subclass of `gbc-machine`), `make-sameboy-machine`, and `%sameboy-backend-available-p`.
- Must lazily load `build/libgenerix_gbc.so` (or `*gbc-shim-library-path*` if set) via `sb-alien:load-shared-object`. If the `.so` does not exist, `%sameboy-backend-available-p` returns `NIL` cleanly without signaling at file load time.
- Must implement every generic of `gbc-machine-protocol` over `c/gbc_sameboy_shim.h`.
- `gbc-blit-screen` on `sameboy-machine` must call `gx_gbc_blit_scaled` directly into `(generix.canvas::canvas-sap canvas)` with clip bounds from `(generix.canvas::%clip-bounds canvas)` at **0 B GC consing**.
- `gbc-load-rom` should automatically load an adjacent boot ROM (`cgb_boot_fast.bin` / `cgb_boot.bin` / `dmg_boot.bin`) if found in `*default-boot-rom-dir*` or `~/Repos/SameBoy/build/bin/BootROMs/` (and also work gracefully if no boot ROM is found yet).
- `c/gbc_sameboy_shim.c` compiles cleanly with `-std=c11 -O2 -g -fPIC -Wall -Wextra -Werror -I$(SAMEBOY_DIR)/Core` and links against `$(SAMEBOY_DIR)/build/lib/libsameboy.so` (or `.a`).

### Track 2 (`symbols.lisp`, `disasm.lisp`)
- `symbols.lisp`:
  - `make-symbol-table`, `symbol-table-count`, `symbol-table-entries`
  - `load-symbol-file (path)` — auto-detects `.sym` (RGBDS), `.noi` (GBDK/No$gmb), `.map` (SDCC/ASlink)
  - `parse-sym-stream`, `parse-noi-stream`, `parse-map-stream`
  - `auto-discover-symbol-file (rom-path)` — checks sibling `.sym`, `.noi`, `.map`
  - `resolve-symbol-by-name (table name)` -> `gbc-symbol` or `NIL`
  - `resolve-address (table address &key bank)` -> `(values gbc-symbol offset)` (exact or nearest preceding symbol in matching bank or bank-independent RAM/IO)
  - `format-address-with-symbol (table address &key bank)` -> string like `"_update_player+$04 ($02:4124)"` or `"$4124"`
  - `search-symbols (table query &key limit)` -> list of `gbc-symbol`
  - `read-symbol-value (machine symbol-or-name &key (type :u8))` -> `:u8 :s8 :u16 :s16`
- `disasm.lisp`:
  - `disassemble-instruction (read-byte-fn address &key (bank 0) symbol-table)` -> `gbc-instruction`
  - `disassemble-range (machine address count &key symbol-table)` -> list of `gbc-instruction`
  - `format-instruction (insn)` -> formatted string `"$0100: 3C        INC A"` (+ optional `; sym`)
  - Must cover all 256 primary SM83 opcodes + all 256 `0xCB` opcodes accurately.

### Track 3 (`studio-ui.lisp`)
- Must work cleanly with ONLY `generix/core` + `package.lisp` + `protocol.lisp` loaded (use `fboundp` / `funcall` for optional symbols/disasm/agentic hooks if Track 2 or Track 4 isn't loaded yet, so `tests/test-gbc-ui.lisp` runs standalone!).
- `gbc-studio-app` (subclass of `ui-window-app`), `(define-application gbc-studio ...)`, `(define-command open-gbc-studio ...)`, `launch-gbc-studio-with-rom`.
- Custom widgets: `ui-gbc-screen` (clickable sprite/tile hit-testing + integer scale + joypad key handling), `ui-gbc-tileset`, `ui-gbc-palettes`.
- 5 inspector tabs in `ui-tab-view`: CPU/Disasm, VRAM/Palettes, OAM Sprites, Memory/Symbols, Slots/Breaks.
- Presentations (`present-object`) and `inspect-object` methods for all GBC domain objects.
- `gbc-studio-tick (ticks)` must allocate **0 bytes** when paused/idle.

### Track 4 (`agentic.lisp`, `mcp-server.lisp`, `scripts/gbc-mcp-bridge.py`)
- `agentic.lisp`: `serialize-for-agent` methods on `gbc-machine`, `gbc-cpu-state`, `gbc-oam-sprite`, `gbc-vram-tile`, `gbc-palette`, `gbc-symbol`, `gbc-stop-event`, `gbc-studio-app` (installed cleanly when `generix.agentic` is present; do not crash if `generix.agentic` isn't loaded). `present-gbc-state-to-agent`.
- `mcp-server.lisp`: Pure SBCL JSON-RPC 2.0 MCP server (`protocolVersion "2025-06-18"`) using `generix.json:parse-json` + own clean JSON encoder, serving over Unix domain socket (`$XDG_RUNTIME_DIR/generix/gbc-mcp.sock`, overridable via `*gbc-mcp-socket-path*`) AND exposing `handle-mcp-json-line (server line)` for direct in-process testing.
- Must include a pure-Lisp PNG encoder (`gbc-write-png-file`, `gbc-capture-screen-png`) with zero external dependencies (or matching `tests/test-helpers.lisp`'s Up-filter + stored/fixed-deflate PNG writer) so `gbc_screenshot` works in production without loading `tests/test-helpers.lisp`.
- `scripts/gbc-mcp-bridge.py`: Executable Python 3 stdio <-> Unix socket newline-delimited JSON-RPC bridge.

## Build & Memory Discipline

- **Workers do SOURCE WORK ONLY.** Do not launch heavy builds or concurrent SBCL test suites on `steam-machine` while MemAvailable is tight; the Integrator will run all builds and test suites serialized after merging.
- Every worker MUST commit its work cleanly to its own branch before reporting done.
