# lisp-de

A Symbolics Genera-inspired, deeply dynamic desktop environment built from the ground up in Common Lisp (SBCL on amd64), targeting Linux via Wayland (`wlroots`) first—with a strict Hardware Abstraction Layer (HAL) designed so the upper desktop stack can eventually ride on top of a custom Lisp kernel.

## Core Vision

- **Presentations, not dead pixels or text:** Visual elements retain references to live Lisp objects and semantic types. Commands accept objects directly from anywhere on screen.
- **Extreme dynamism, locked frame pacing:** Live class/method/layout redefinition at runtime without dropping frames or freezing input.
- **Unkillable core:** Misbehaving hooks or runaway user tasks cannot lock up compositing, cursor movement, or recovery access.
- **Radical discoverability:** Every protocol, command, presentation type, hook, and setting is self-documenting, inspectable, and cross-referenced at runtime (Emacs `C-h` + Genera Document Examiner ethos).
- **Future Lisp OS seam:** Linux + `wlroots` is a backend, not the architecture.

## Documents

- [docs/architecture.md](docs/architecture.md) — Design pillars, 3-tier memory architecture, two-layer fault isolation, discoverability model, and language/DSL strategy.
- [docs/hal.md](docs/hal.md) — Hardware Abstraction Layer (HAL) contract between the Lisp desktop core and display/input backends (`wlroots` C shim today, bare-metal Lisp kernel tomorrow).

## Target Environment (Initial)

- **Lisp:** SBCL (amd64, verified on SBCL 2.6.x)
- **Linux Display/Input Backend:** Thin C shim over `wlroots` (Wayland + DRM/KMS + libinput + XWayland)
- **Development Workflow:** Nested Wayland window inside an existing Linux session with live SLY/SLIME attachment.

## Milestone 0 (Proof of Architecture)

1. Thin `wlroots` C shim exposing the HAL ring-buffer/draw-list ABI, runnable nested in a window.
2. SBCL connects to the HAL, hosts 1–2 real Linux Wayland apps (terminal + browser) at native refresh rate with zero-consing steady-state frames.
3. One native Lisp overlay surface: a presentation-aware Listener + Object Inspector.
4. Prove the "Symbolics moment": evaluate `(list-windows)`, hover/click live window presentations to highlight the real Wayland surfaces, invoke typed commands on them, and hot-redefine the window layout live without a single dropped frame—plus prove that injecting a broken layout method trips the circuit breaker into a recovery inspector instead of freezing the desktop.
