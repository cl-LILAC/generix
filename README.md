# Generix

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) project alongside [lilac-init](https://github.com/cl-LILAC/lilac-init) and [lilac-os](https://github.com/cl-LILAC/lilac-os). Runs 100% standalone on any Linux desktop today.

A Symbolics Genera × Motif/CDE-inspired, deeply dynamic desktop environment built from the ground up in Common Lisp (SBCL on amd64), targeting Linux via Wayland (`wlroots`) first—with a strict Hardware Abstraction Layer (HAL) designed so the upper desktop stack can eventually ride on top of a custom Lisp kernel.

## Core Vision

- **Presentations, not dead pixels or text:** Visual elements retain references to live Lisp objects and semantic types. Commands accept objects directly from anywhere on screen.
- **Extreme dynamism, locked frame pacing:** Live class/method/layout redefinition at runtime without dropping frames or freezing input.
- **Unkillable core:** Misbehaving hooks or runaway user tasks cannot lock up compositing, cursor movement, or recovery access.
- **Radical discoverability:** Every protocol, command, presentation type, hook, and setting is self-documenting, inspectable, and cross-referenced at runtime (Emacs `C-h` + Genera Document Examiner ethos).
- **Future Lisp OS seam:** Linux + `wlroots` is a backend, not the architecture.

## Documents

- [Native Handbook](apps/handbook/README.md) — Open **Applications → Handbook** or **Workbench → Docs → Handbook**. Put [generix-handbook](https://github.com/cl-LILAC/generix-handbook) next to this checkout for the Desktop and CHROMA Studio volumes.
- [Generix Epoch](docs/EPOCH.md) — Manage desktop generations, Herbarium, private transfers and OS recovery.
- [Save World](docs/SAVE_WORLD.md) — Edit a private LILAC generation, reload Lisp, record reviewed LIVE definitions and try or roll back a desktop.
- [CHROMA Studio field guide](docs/chroma-guide.md) — Play and debug Game Boy Color games, write games in CHROMA and edit palettes, tiles and rooms in CHROMA Asset Editors.
- [docs/architecture.md](docs/architecture.md) — Design pillars, 3-tier memory architecture, two-layer fault isolation, discoverability model, and language/DSL strategy.
- [docs/hal.md](docs/hal.md) — Hardware Abstraction Layer (HAL) contract between the Lisp desktop core and display/input backends (`wlroots` C shim today, bare-metal Lisp kernel tomorrow).
- [docs/roadmap.md](docs/roadmap.md) — Standalone DRM/KMS launch guide (TTY & SDDM/GDM/greetd) and Option D roadmap (pure-Lisp software framebuffer backend for the concurrent Lisp kernel).

## Target Environment (Initial)

- **Lisp:** SBCL (amd64, verified on SBCL 2.6.10 with `sb-vm` arenas)
- **Linux Display/Input Backend:** Thin C11 shim over `wlroots` 0.20 (`wlr_scene`; Wayland + DRM/KMS + libinput + `wlr_session` VT switching) + thin C11 FreeType2 glyph helper (`libgenerix_font.so`)
- **Development Workflow:** Nested Wayland window (`make run-nested`) or standalone bare-DRM/KMS (`./scripts/generix-session.sh`), with live Swank/TCP REPL on `127.0.0.1:4005`.

## Building & Testing

Generix loads `cl-side2` through ASDF. Place the checkout in `../cl-side2` or set
`CL_SIDE2_DIR` to its absolute path before starting SBCL. Workbench connects to
`side2d` over `side2.v2` at `$XDG_RUNTIME_DIR/side2/ws.sock` by default.
Use `SIDE2_WS_SOCKET` for a custom path. The desktop operations for layout
edits, review and fleet management require a daemon advertising `desktop`
in its welcome message. Update the daemon and shared client before restarting
Workbench in a fresh Lisp image.

The wlroots and mock backends wait for display input and WebSocket readiness
in the same poll. Rebuild the HAL with `make mock wlroots` when upgrading
from the timer-based client. The shared client supplies deadlines for
handshakes and keepalives. Workbench also tracks reconnects and SSH probes.

`make side2` checks the Lisp dependency and builds the native grid and painter
when a C++ compiler is available. All communication uses the shared Lisp client.
`make test-side2` runs the offline suite and exercises two disposable daemons
when `../side2d/build/side2d` exists. Pass `SIDE2D=/absolute/path/to/side2d` to
require integration coverage. CI always requires a real daemon.
`make test-side2-capture` uses headless wlroots
and writes `build/side2-workbench.png`.

```bash
make test           # C11 mock Tier 0 shim + 18 SBCL unit/arena/circuit-breaker tests
make test-wlroots   # Real wlroots 0.20 headless compositor + 2 Alacritty clients + HUD + PNG capture
make test-slice3    # Interactive hover highlight, Object Inspector, Master-Stack hot-swap, REPL & fault recovery
make test-m1        # Milestone 1: FreeType2 Listener, splicing, Visual Probe, Doc Examiner, define-setting & Layer 2 workers
make test-m2        # Milestone 2 (Slices 1-2): Unified windows, define-application, SSD, Activities & WM chords
make test-hardening # Hardening pass: idle 0-commit, slot/texture reclamation, live DEFUN, open CLOS, keymaps, REPL mailbox
make test-floating  # Floating windows & unified painter's-order mixed foreign/native Z-stacking + drag/resize
make test-editor        # Milestone 2 Slice 3: Evil+chord Lisp Editor, Layer 2 sandbox-first eval/promote & jump-to-source
make test-shell-palette # Milestone 3 Slice 1: Genera Presentation Shell (PTY + SGR + file:line jumps) & Floating Palette
make test-settings         # Milestone 3 Slice 2: WM Settings & Keybinding Studio (press-to-rebind, sloppy focus, Lisp config)
make test-clipboard-editor # Milestone 3 Slice 3: Wayland wlr_data_device clipboard + Editor click/search/visual/yank/paste
make test-motif-theme      # Milestone 4: Motif/CDE theme-protocol, procedural backdrops, unified 5px SSD & Front Panel
make test-all              # Run all 12 test suites (226 checks total)
make run-nested     # Launch unified Milestone 2 workspace nested inside your Wayland session (REPL 127.0.0.1:4005)
make run-standalone # Launch unified Milestone 2 workspace on bare DRM/KMS (Ctrl+Alt+F1..F12 safe VT switching)
```

## Progress

- [x] **Milestone 0 (Slices 1–3):** Locked C11 HAL ABI (`c/hal.h`), `wlroots 0.20` shim (`c/hal_wlroots.c`), `define-protocol` / presentation / command registry, 0-GC-byte SBCL arena frame loop, hover→window highlight, live Object/Fault Inspector, Master-Stack hot-swap, and live REPL.
- [x] **Milestone 1 (Options A–C + Standalone DRM/KMS):** FreeType2 typography (`c/font_ft.c`), pointer/scroll forwarding, interactive Listener with `(%obj N)` presentation splicing, `Super+?` Visual Probe, observable `define-setting`, Layer 2 out-of-core SBCL worker images (`lisp/worker.lisp`), and standalone DRM/KMS session kit.
- [x] **Milestone 2 (Slices 1–2 — Paused for Interface Review before Slice 3):**
  - **Slice 1:** Unified `window-protocol` & `application-protocol`, `define-application`, minimal reusable pane toolkit (`lisp/windows.lisp`), slim 28px top Genera Status & Activity Bar, and graduated tileable `Presentation Listener`, `Object Inspector`, and `Document Examiner` (`lisp/apps.lisp`) running at `0 B` GC consing alongside Wayland apps.
  - **Slice 2:** `xdg_decoration` Server-Side Decorations (no redundant client titlebars), `xdg_popup` support, Genera Activities (`:dev`, `:web`, `:kernel` via `Super+1..3`), and core keyboard WM chords (`Super+j/k`, `Super+Shift+Return`, `Super+m`, `Super+q`, `Super+d`).
- [x] **Hardening & Refactor Pass (Before Slice 3):**
  - **Substrate Performance & Correctness:** True idle-sleep (`engine-scene-dirty-p` -> 0 commits when idle), `CTRL_TEXTURE_DESTROY` GPU buffer reclamation, 256-window slot reuse, `HAL_EV_OUTPUT_CHANGED` dynamic output resize, `HAL_EV_POINTER_AXIS` scroll routing, and zero-swizzle premultiplied `BGRA8888` canvas & FreeType2 fast path (`lisp/canvas.lisp`).
  - **Live-Editing & Open Extensibility:** Symbol-backed `guarded-hook` & `invoke-command` (live `(defun ...)` takes effect immediately), open CLOS `present-object` & `inspect-object` generics (plus `sb-mop` fallback slot inspector), live introspectable `*global-keymap*` (`define-keymap`/`bind-key`/`lookup-key`), `window-handle-scroll`/`app-handle-scroll`, CLOS `desktop-session`/`sbcl-worker`, zero ad-hoc inter-app callbacks or `::` private reaches, and thread-safe main-loop REPL eval mailbox.
- [x] **Unified Painter's-Order Z-Stacking & Floating Windows:** Single `layer_windows` scene tree in [c/hal_wlroots.c](c/hal_wlroots.c) for true mixed foreign/native Z-order & pointer hit-testing, zero-cons Z-sorted floating windows with drop shadows, `Super+Shift+Space`/`Super+Space` float toggle, click-to-raise, `Super+Left-drag` move, `Super+Right-drag` resize, titlebar drag on floating native panes, and auto-float for Wayland transient dialogs.
- [x] **Milestone 2 Slice 3 (Native Live Lisp Code Editor):** Evil-mode (`h/j/k/l`, `i/a/o/O`, `dd`, `u`, `gd`, `:w/:e/:b/:q`) + SLIME prefix chords (`C-c C-c` Layer 2 sandbox eval, `C-c C-p` explicit promote to live desktop, `C-c C-k`, `C-x C-s/C-f/b`, `M-.`) backed by live introspectable keymaps ([editor.lisp](file:///home/swatson/Repos/generix/lisp/editor.lisp)); adjustable line-vector buffers with per-buffer toggleable `:generix` / `:bare` sandbox workers; syntax coloring, matching-paren highlight, and Lisp auto-indent; clickable eval result pills; and `[EDIT SOURCE]` jump-to-source from Document Examiner, Object Inspector, and Fault Recovery Inspector.
- [x] **Milestone 3 Slice 1 (Genera Presentation Shell & Floating Command/File Palette):** Thin POSIX PTY helper ([pty_helper.c](file:///home/swatson/Repos/generix/c/pty_helper.c)) + native `lisp-shell` (`Super+t`, [shell.lisp](file:///home/swatson/Repos/generix/lisp/shell.lisp)) with non-blocking SGR ANSI colors, inline Lisp S-expr eval, visual TUI Alacritty handoff, `Ctrl+C` job interruption, and automatic clickable `file:line` jump-to-editor & `shell-job` presentations; plus floating fuzzy `command-palette` (`Super+p` / `Alt+x`, [palette.lisp](file:///home/swatson/Repos/generix/lisp/palette.lisp)) across commands (`>`), project files (`@`), windows/buffers (`#`), and live registries (`?`).
- [x] **Milestone 3 Slice 2 (WM Settings & Keybinding Studio):** Native `wm-settings` (`Super+,`, [settings.lisp](file:///home/swatson/Repos/generix/lisp/settings.lisp)) with `[KEYBINDS]` explorer across all 8 live keymaps, human-readable chord formatting (`format-key-chord`), live filtering, interactive press-to-rebind capture mode (intercepting `Super+...` chords before `*global-keymap*`), `[UNBIND]`, `[SETTINGS]` type-driven inline controls (`:window-gap`, `:focus-policy` incl. live `:sloppy` focus-follows-mouse, `:default-layout`, `:auto-float-dialogs`, `:hud-height`), and separate handwritten `config.lisp` and generated `settings.lisp` in `~/.config/generix/`.
- [x] **Milestone 3 Slice 3 (Wayland Clipboard + Editor QoL):** Bidirectional `wlr_data_device` Wayland clipboard in [c/hal_wlroots.c](c/hal_wlroots.c) / [lisp/hal-abi.lisp](lisp/hal-abi.lisp) (`backend-clipboard-set`/`backend-clipboard-get`), plus Lisp Editor pixel-accurate click-to-position cursor, `/search` + `n`/`N` with amber match highlights, Evil Visual (`v`/`V`) selection highlights with `y`/`yy`/`d`/`dd`/`p`/`P` & Insert `Ctrl+V` synced directly to the Wayland clipboard, and `Ctrl+V` clipboard paste in Presentation Shell & Presentation Listener.
- [x] **Milestone 4 (Motif / CDE × Lisp-Machine Theme Engine, Unified 5px SSD & Front Panel):**
  - Formal `theme-protocol` ([theme.lisp](file:///home/swatson/Repos/generix/lisp/theme.lisp)) with parametric 5-tone CDE bevel ramp derivation (`compute-bevel-ramp` + WCAG auto-contrast foreground), 5 bundled hot-swappable presets (`:motif-crimson` default, `:motif-indigo`, `:motif-obsidian`, `:motif-broica`, `:motif-parchment`), and cached procedural BGRA backdrop tiles (`:weave`, `:grid`, `:stipple`, `:parens`, `:linen`, `:solid`) rendering at `0 B` GC per frame.
  - Dual FreeType2 typography (`DejaVuSans` UI + `Hack` Mono code) & Motif 3D bevel, etched groove, scrollbar, and sparkline primitives ([canvas.lisp](file:///home/swatson/Repos/generix/lisp/canvas.lisp)); unified full 5px chiseled Motif outer frames with corner resize grips on BOTH native Lisp panes ([windows.lisp](file:///home/swatson/Repos/generix/lisp/windows.lisp)) and foreign Wayland SSD clients ([tier1.lisp](file:///home/swatson/Repos/generix/lisp/tier1.lisp), [session.lisp](file:///home/swatson/Repos/generix/lisp/session.lisp)).
  - Interactive bottom CDE Front Panel ([front-panel.lisp](file:///home/swatson/Repos/generix/lisp/front-panel.lisp)) with pure `:front-panel` default + optional `:front-panel+top-strip` setting, launcher tiles + clickable upward `^` pop-up subpanel drawers, 2×2 Activity rocker switches (`:DEV`, `:WEB`, `:KERNEL`, `:DOCS`), extensible `panel-instrument-protocol` (GC/Arena oscilloscope, Layer 2 Worker LEDs, Hook Guard circuit-breaker lamp, Clock/Display), and integrated live Genera Mouse-Documentation Strip (`describe-pointer-actions`).
- [ ] **Option D (Interactive Kernel Track):** Pure-Lisp software framebuffer `display-backend` (zero `wlroots`/C) for the concurrent bare-metal Lisp kernel (see [docs/roadmap.md](docs/roadmap.md)).
