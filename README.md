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

## Building & Testing (Slice 1)

```bash
make test
```

Compiles `build/libhal_mock.so` (C11, `-Wall -Wextra -Werror`) and runs the SBCL test suite verifying C11 ↔ SBCL ABI parity, the ring-backed UTF-8 string arena, zero GC-heap consing across 100 arena-backed frames, Tier 0 scanout GC-immunity, protocol/presentation/command discovery, and guarded-hook circuit-breaker rollback (including zero arena pointer leaks after mid-arena faults).

## Milestone 0 (Proof of Architecture)

- [x] **Slice 1:** Locked C11 HAL ABI (`c/hal.h`), mock Tier 0 pthread shim (`c/hal_mock.c`), `define-protocol` / presentation / command registry, Tier 1 SBCL arena frame loop, guarded-hook circuit breaker, and automated proof tests.
- [ ] **Slice 2:** Install `wlroots0.20` + `wayland-protocols` and build `c/hal_wlroots.c` (`libhal_wlroots.so`), runnable nested and headless.
- [ ] **Slice 3:** Wire SBCL to `libhal_wlroots.so`, host real Wayland apps, and render the first live Lisp overlay + clickable `(list-windows)` Presentation Listener.
