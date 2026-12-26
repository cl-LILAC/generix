# Generix

Generix is a Common Lisp desktop environment and Wayland compositor built on SBCL. It runs nested inside an existing Wayland session or standalone on DRM/KMS, and serves as the desktop for [LILAC OS](https://github.com/cl-LILAC/lilac-os) alongside [lilac-init](https://github.com/cl-LILAC/lilac-init).

![Generix Super-Workbench showing the live Lisp editor, Docs command examiner, and CDE Front Panel](docs/screenshots/workbench.png)

## Screenshots

| Native Handbook & Keybinding Studio | CHROMA Studio (Game Boy Color IDE) |
| :---: | :---: |
| ![Native Handbook alongside live Keybinding Studio](docs/screenshots/handbook-settings.png) | ![CHROMA Studio running a GBC ROM with OAM sprite inspection](docs/screenshots/chroma-studio.png) |

## Start with a click

Click the clock to open Calendar. Now open Calendar by name. Which window should appear if you changed Activity in between? [Follow the click from the panel to a live Lisp object](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/DESKTOP.md#chapter-inside-generix). The [Generix Handbook](https://github.com/cl-LILAC/generix-handbook) includes a practice desktop, an offline HTML reader, and an EPUB.

In a running desktop, choose **Applications → Handbook** or **Workbench → Docs → Handbook**. For a source checkout, place `generix-handbook` beside `generix` and choose **Reload** in the reader. The seven volumes cover the desktop, Workbench, applications, sessions, LILAC OS, building Generix, and CHROMA Studio.

- [Move one shortcut and put it back](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/DESKTOP.md#chapter-bindings-move) — compare the running keymap with published defaults in **Keys**.
- [Change a definition live](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/DESKTOP.md#chapter-live-lisp) — compare the running function, its registration, and what a fresh image will load.
- [Trace two writers to the same tab](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/SESSIONS.md#chapter-two-writers) — inspect client checks and server-side conflict rejection.
- Search Workbench Editor buffers with **Super+Ctrl+B** or workspace files with **Super+Ctrl+P** (or `>switch-workbench-buffer` / `>find-workbench-file` in Meta-Run).
- [Park a window and arrange your displays](docs/window-management.md) — use the Shadow Realm, Meta-Run recall, and per-monitor layouts.

## Architecture & Capabilities

Generix draws on Symbolics Genera and Motif/CDE: every rendered presentation retains its live Lisp object and semantic type, so commands, probes, and inspectors operate directly on what you see on screen.

- **3-tier memory architecture:** A non-Lisp C11 scanout/input shim (Tier 0) keeps pointer motion and VSync independent of Lisp GC; the compositor and render-list engine (Tier 1) targets `0 B` steady-state GC consing using `sb-vm` arenas and off-heap buffers; the desktop world and apps (Tier 2) use idiomatic CLOS. See [docs/architecture.md](docs/architecture.md).
- **Two-layer fault isolation:** Dynamic hooks and user-redefinable methods run behind guarded circuit breakers with automatic fallback to last-known-good implementations, while heavy or experimental tasks run in out-of-core SBCL worker processes (`lisp/worker.lisp`).
- **Display & input HAL:** A thin C11 ABI (`c/hal.h`) separates the Lisp desktop core from backends—`wlroots 0.20` (`wlr_scene`) today, plus a direct DRM/KMS backend and GPU-UI shader path. See [docs/hal.md](docs/hal.md) and [docs/roadmap.md](docs/roadmap.md).
- **Self-documenting live desktop:** Self-registering macros (`define-protocol`, `define-command`, `define-presentation-type`, `define-setting`, `define-keymap`) back the Presentation Listener, Object & Fault Inspector, Document Examiner, Visual Probe (`Super+?`), Keybinding Studio (`Super+,`), and Meta-Run launcher (`Super+p` / `Alt+x`).
- **Super-Workbench & native apps:** Built-in Lisp Editor (Evil + SLIME chords, sandbox-first eval and explicit live promote), Presentation Shell, `glish` integration, native Handbook reader, Calendar, Folio reader, Generix Epoch & Save World, Relay, and CHROMA Studio (Game Boy Color emulator, debugger, and CHROMA language IDE).
- **Motif/CDE theme & Front Panel:** Parametric `theme-protocol` with hot-swappable presets, unified server-side decorations for native and Wayland windows, Activity switches, extensible panel instruments (GC/Arena oscilloscope, Worker LEDs, Hook Guard), and a live Genera mouse-documentation strip.

## Documentation

- [docs/architecture.md](docs/architecture.md) — Design pillars, 3-tier memory architecture, two-layer fault isolation, and discoverability model.
- [docs/hal.md](docs/hal.md) — Hardware Abstraction Layer (HAL) contract between the Lisp desktop core and display/input backends.
- [docs/roadmap.md](docs/roadmap.md) — Standalone DRM/KMS launch guide (TTY, SDDM/GDM/greetd) and pure-Lisp framebuffer kernel track.
- [docs/window-management.md](docs/window-management.md) — Shadow Realm, multi-monitor layouts, and top-strip configuration.
- [docs/EPOCH.md](docs/EPOCH.md) — Desktop generations, Herbarium, private machine transfers, and OS recovery.
- [docs/SAVE_WORLD.md](docs/SAVE_WORLD.md) — Editing a private LILAC generation, reloading Lisp, recording reviewed LIVE definitions, and rolling back.
- [docs/chroma-guide.md](docs/chroma-guide.md) — Playing, debugging, and writing Game Boy Color games in CHROMA Studio.
- [docs/relay.md](docs/relay.md) — Phone inbox, Android device pairing, and sharing annotated screenshots.
- [docs/side2.md](docs/side2.md) — SIDE2 terminal/fleet integration, `cl-side2` setup, and daemon tests.
- [Folio (`apps/smallweb`)](apps/smallweb/README.md) — RSS/Atom, Hacker News, Lobsters, Lemmy, Mastodon, Gopher, Gemini, and NomadNet reader.
- [Native Handbook (`apps/handbook`)](apps/handbook/README.md) — Built-in Handbook reader and offline edition staging.

## Connecting an agent (MCP)

Only connect trusted clients, and identify the target desktop before sharing buffers or sending commands. The [connection exercise](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/SESSIONS.md#chapter-agent-tools-practice) starts in a throwaway profile.

| Server | Launcher | Default socket under `$XDG_RUNTIME_DIR/generix/` | First status call |
| --- | --- | --- | --- |
| **Desktop & Super-Workbench** (`sys_*`, `wb_*`) | [`scripts/generix-mcp`](scripts/generix-mcp) | `generix-mcp.sock` | `sys_status` (or `wb_status` with Workbench open) |
| **CHROMA Studio** (`gbc_*`, `chroma_*`) | [`scripts/generix-gbc-mcp`](scripts/generix-gbc-mcp) ([docs](docs/gbc-mcp-server.md)) | `gbc-mcp.sock` (or `--mode headless`) | `gbc_status` |
| **Microbench** (`mb_*`) | [`scripts/generix-microbench-mcp`](scripts/generix-microbench-mcp) | stdio (direct USB-serial) | `mb_list_boards` |

- `scripts/generix-mcp` consolidates the system (`sys_*`) and Super-Workbench (`wb_*`) tool surfaces onto a single Unix socket; `scripts/generix-workbench-mcp` remains only as a deprecated forwarding wrapper.
- Run `./scripts/generix-mcp --status` to inspect a running desktop, or `./scripts/generix-mcp --install {claude,codex,agy,all}` to register the launcher in supported agent harnesses.
- For a local desktop, compare `server_pid` with `(sb-posix:getpid)` in that desktop's Listener. Pass an explicit `--socket` and `--mode attach` when you want to require a specific live instance.
- If two logins share the same runtime directory, set a distinct private `GENERIX_MCP_SOCKET` (and `GENERIX_GBC_MCP_SOCKET` for Studio) before launching each session. A new listener declines to start if a socket is already owned; never unlink a live socket to resolve a collision.

## Target environment

- **Lisp:** SBCL on `x86_64` / `aarch64` (verified on SBCL 2.6+ with `sb-vm` arenas).
- **Linux Display/Input Backend:** Thin C11 shim over `wlroots 0.20` (`wlr_scene`; Wayland, DRM/KMS, `libinput`, `wlr_session` VT switching), optional direct DRM/KMS HAL, and a C11 FreeType2 glyph helper (`libgenerix_font.so`).
- **Development workflow:** `make run-nested` or `./scripts/generix-session.sh`. Check startup output for a live REPL on `127.0.0.1:4005` (Swank when loaded, otherwise a built-in evaluator). Run only on a trusted host.

## Building & Testing

Generix loads `cl-side2` through ASDF for Workbench terminal/fleet features—place `cl-side2` in `../cl-side2` or set `CL_SIDE2_DIR` to its absolute path (see [docs/side2.md](docs/side2.md) for daemon details and `make test-side2`).

```bash
make all                   # Build C shims (mock, wlroots, optional kms, shader, font, pty, term, side2, gbc, ...)
make run-nested            # Launch Generix nested inside an existing Wayland session (REPL on 127.0.0.1:4005)
make run-standalone        # Launch standalone on DRM/KMS via scripts/generix-session.sh (Ctrl+Alt+F1..F12 VT switch)
```

Selected test targets (see `Makefile` for prerequisites and the full suite):

```bash
make test                  # Mock HAL, SBCL arena, and circuit-breaker tests
make test-wlroots          # Headless wlroots 0.20 compositor + clients + HUD + PNG capture
make test-hardening        # Idle 0-commit, texture reclamation, live DEFUN, open CLOS, keymaps, REPL mailbox
make test-floating         # Floating windows, mixed foreign/native Z-stacking, drag/resize
make test-editor           # Native Lisp Editor, Layer 2 sandbox eval/promote, jump-to-source
make test-shell-palette    # Genera Presentation Shell and floating Meta-Run palette
make test-settings         # WM Settings & Keybinding Studio
make test-motif-theme      # Motif/CDE theme protocol, backdrops, unified SSD, Front Panel
make test-handbook         # Native reader, links, Workbench host, idle/repaint checks
make test-local-listeners  # Socket collisions, ownership, and recovery in private directories
make test-side2            # SIDE2 client and daemon integration tests
make test-gpu-ui           # Shader-drawn GPU-UI pipeline tests
make test-gbc-studio       # CHROMA Studio emulation, debugger, and MCP tests
make test-all              # Aggregate test suite
```
