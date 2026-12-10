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

- **Lisp:** SBCL (amd64, verified on SBCL 2.6.10 with `sb-vm` arenas)
- **Linux Display/Input Backend:** Thin C11 shim over `wlroots` 0.20 (`wlr_scene` first; Wayland + DRM/KMS + libinput + XWayland)
- **Development Workflow:** Nested Wayland window inside an existing Linux session, targeting SLIME first (editor-agnostic).

## Building & Testing

```bash
make test          # C11 mock Tier 0 shim + 18 SBCL unit/arena/circuit-breaker tests
make test-wlroots  # Real wlroots 0.20 headless compositor + 2 Alacritty clients + HUD + PNG capture
make test-slice3   # Interactive hover highlight, Object Inspector, Master-Stack hot-swap, REPL & fault recovery
make run-nested    # Launch lisp-de interactively nested inside your Wayland session (REPL on 127.0.0.1:4005)
```

- `make test` compiles `build/libhal_mock.so` (C11, `-Wall -Wextra -Werror`) and verifies C11 ↔ SBCL ABI parity, the ring-backed UTF-8 string arena, zero GC-heap consing across 100 arena-backed frames, Tier 0 scanout GC-immunity, protocol/presentation/command discovery, and guarded-hook circuit-breaker rollback (including zero arena pointer leaks after mid-arena faults).
- `make test-wlroots` compiles `build/libhal_wlroots.so` against `wlroots-0.20` (`wlr_scene`), launches two real Alacritty Wayland clients inside a headless 1280×720 output, verifies zero GC-heap consing across 60 live `wlroots` frames, uploads the off-heap Lisp Presentation Listener HUD, and captures `build/wlroots-slice2.png`.
- `make test-slice3` drives live pointer motion/clicks and a live TCP REPL against two hosted Alacritty windows, proving:
  1. Hovering a `#<DESKTOP-WINDOW ...>` presentation pill highlights the actual Wayland window border live.
  2. Clicking a presentation pill focuses the window and opens the live Object Inspector, and clicking `[LAYOUT -> MASTER-STACK]` hot-swaps the Tier 1 layout hook live with `0 B` GC consing across 60 steady-state frames.
  3. Injecting a crashing live layout trips the circuit breaker, rolls back to the last-known-good layout without crashing or leaking arena pointers, opens the Fault Recovery Inspector, and resets cleanly on `[RESET-HOOK]`.

## Milestone 0 (Proof of Architecture)

- [x] **Slice 1:** Locked C11 HAL ABI (`c/hal.h`), mock Tier 0 pthread shim (`c/hal_mock.c`), `define-protocol` / presentation / command registry, Tier 1 SBCL arena frame loop, guarded-hook circuit breaker, and automated proof tests.
- [x] **Slice 2:** Real `wlroots` 0.20 C11 shim (`c/hal_wlroots.c` → `libhal_wlroots.so`), live Wayland socket hosting real clients (Alacritty), off-heap Lisp RGBA canvas + Genera Presentation Listener HUD, and RGBA screenshot readback (`hal_capture_rgba`).
- [x] **Slice 3:** Interactive nested session (`make run-nested`), pointer hit-testing + clickable `(list-windows)` presentations, hover highlight on real Wayland surfaces, live Object Inspector + Fault Recovery Inspector, Master-Stack hot-swap, and live TCP/Swank REPL server (`127.0.0.1:4005`).
