# Generix Live Hot-Reload Audit

> **Goal:** Enumerate every remaining reason a user or developer currently has to restart `generix` instead of hot-reloading live via `(asdf:load-system :generix)`, classify each by root cause, and specify the concrete engineering path to eliminate or contain it.

---

## Executive Summary

Today, **~85% of day-to-day Generix work already hot-reloads live** inside a running desktop session via `(asdf:load-system :generix)` over `127.0.0.1:4005` (or the built-in Listener/Editor):
- Function & CLOS method redefinitions (`app-render`, `app-handle-key`, `%handle-workspace-input`, `session-step`, `render-motif-front-panel`, `draw-window-frame`) take effect on the **next 16 ms frame**.
- Symbol-backed Tier 1 layout hooks (`default-tiled-layout`, `master-stack-layout`, `tabbed-layout`, `monocle-layout`, `floating-layout`) hot-swap immediately with circuit-breaker rollback.
- CLOS class redefinitions (`desktop-session`, `native-lisp-window`, `wm-settings-app`, `lisp-editor-app`, `motif-theme`, etc.) automatically migrate live instances via `update-instance-for-redefined-class`.

Every remaining restart requirement falls into **6 concrete categories**, ranked below from easiest to eliminate → deepest architectural boundary.

---

## Category 1 — Main-Loop Unhandled Condition Risk (Safety Blocker)

**Why it forces a restart today:**
- While Tier 1 layout hooks are protected by `guarded-hook` ([lisp/isolation.lisp](../lisp/isolation.lisp)), `session-step` inside `run-standalone-session` and `run-nested-session` ([lisp/session.lisp](../lisp/session.lisp)) only catches `sb-sys:interactive-interrupt`.
- Any typo or type error introduced during a live edit to `app-render`, `%handle-workspace-input`, or `%sync-front-panel` unwinds out of the main loop and exits the entire Wayland compositor (taking every open Wayland client with it).

**What it takes to resolve (Effort: Small — ~30 LOC):**
- Wrap each `session-step` iteration in a top-level **Compositor Fault Guard** (`handler-case` / `restart-case` with `CONTINUE` and `DISABLE-OFFENDING-WINDOW` restarts):
  - Log the condition + backtrace into the Presentation Listener & stderr,
  - Surface a red Motif notification toast naming the faulted function/window,
  - Keep the compositor loop, Wayland clients, and `:4005` REPL alive so you can immediately fix & re-eval the broken form.
- Later (Phase 4 Workbench): surface an interactive **Genera Condition & Restart Picker** directly in the Workbench.

---

## Category 2 — `defstruct` Schema Changes (`REDEFINITION-WITH-DEFSTRUCT`)

**Why it forces a restart today:**
In SBCL, adding, removing, or reordering a slot in a `defstruct` signals a continuable error whose `CONTINUE` restart **invalidates all existing instances**. A full audit of `lisp/` finds **14 `defstruct` definitions**:

| File | Struct | Hot-Path 0 B GC? | Action |
|---|---|---|---|
| [lisp/tier1.lisp](../lisp/tier1.lisp) | `tier1-engine` | **Yes** (`engine-tick`) | Keep `defstruct`; add a single `ext` plist/table slot for future extensions |
| [lisp/tier1.lisp](../lisp/tier1.lisp) | `surface-entry` | **Yes** (`engine-tick`) | Keep `defstruct`; add a single `ext` plist/table slot |
| [lisp/tier1.lisp](../lisp/tier1.lisp) | `output-entry` | **Yes** (`engine-tick`) | Keep `defstruct`; add a single `ext` plist/table slot |
| [lisp/isolation.lisp](../lisp/isolation.lisp) | `guarded-hook` | **Yes** (per-frame) | Stable 10-slot primitive; rarely changes |
| [lisp/canvas.lisp](../lisp/canvas.lisp) | `rgba-canvas` | Low-level FFI buffer | Stable 5-slot wrapper; rarely changes |
| [lisp/theme.lisp](../lisp/theme.lisp) | `bevel-ramp` | Cached value object | Stable 6-slot color tuple; rarely changes |
| [lisp/front-panel.lisp](../lisp/front-panel.lisp) | `front-panel-state` | **No** (dirty-only) | **Convert to CLOS `defclass`** |
| [lisp/overlay.lisp](../lisp/overlay.lisp) | `hud-state` | **No** (dirty-only) | **Convert to CLOS `defclass`** |
| [lisp/canvas.lisp](../lisp/canvas.lisp) | `presentation-box` | **No** (dirty-only) | **Convert to CLOS `defclass`** (or keep small, extend in `generix.ui`) |
| [lisp/canvas.lisp](../lisp/canvas.lisp) | `listener-entry` | **No** | **Convert to CLOS `defclass`** |
| [lisp/palette.lisp](../lisp/palette.lisp) | `palette-item`, `desktop-app-entry` | **No** | **Convert to CLOS `defclass`** |
| [lisp/shell.lisp](../lisp/shell.lisp) | `shell-line` | **No** | **Convert to CLOS `defclass`** |
| [lisp/notifications.lisp](../lisp/notifications.lisp) | `desktop-notification` | **No** | **Convert to CLOS `defclass`** |
| [lisp/windows.lisp](../lisp/windows.lisp) | `pane-ctx` | Transient per-render | Superseded by new `generix.ui` CLOS widget tree |
| [lisp/session.lisp](../lisp/session.lisp) | `%eval-request` | Transient per-REPL | Stable internal mailbox struct |

**Design rule going forward (especially for Phase 3 GUI Toolkit):**
- **All** UI state, widgets, apps, themes, panels, and session models MUST be **CLOS `defclass`** (never `defstruct`).
- Only Tier 1 zero-GC frame-tick structs use `defstruct`, and each carries an `ext` slot so new experimental state never requires mutating the struct layout.

---

## Category 3 — Anonymous Startup Closures & Reload Side Effects

**Why reload can silently miss changes or clobber state today:**
1. **8 anonymous setting observers in `make-workspace-session`** ([lisp/session.lisp](../lisp/session.lisp#L1967-L2016)):
   - Registered as `(lambda (name new-val) ...)` closures when the session starts.
   - Reloading `session.lisp` does *not* update those live closures, and newly added setting observers inside `make-workspace-session` never run in an already-running session.
2. **`*global-keymap*` (`defparameter`) overwrites user runtime rebinds on reload** ([lisp/session.lisp](../lisp/session.lisp#L857)):
   - Reloading `session.lisp` re-executes `define-keymap :global-wm`, overwriting any user customizations until `load-user-config` is called again.
3. **No post-reload redraw / sync trigger:**
   - Editing colors, fonts, Front Panel gauges, or window frames doesn't automatically bump `*theme-generation*` or mark canvases dirty until the next interaction.
4. **Startup-only GPU resource allocation:**
   - Any subsystem initialized only inside `make-workspace-session` (e.g., top-bar canvas/tex) wouldn't appear on reload, whereas lazy self-initializing sync functions (like `%sync-tab-bar` and `%sync-notifications`) come alive automatically on the next frame.

**What it takes to resolve (Effort: Small — ~80 LOC):**
- Replace anonymous setting observers with a **named declarative registry** (`define-setting-handler :xkb-options (session new-val) ...`) stored in a hash table keyed by setting name — reloading `session.lisp` immediately updates existing handlers *and* activates brand-new ones!
- Add a first-class **`(generix.session:reload-generix)`** command (also callable from `Super+p` Command Palette and `:4005` REPL) that:
  1. Runs `(asdf:load-system :generix)` safely,
  2. Re-applies `~/.config/generix/config.lisp` overrides (with `*suppress-config-autosave* = t`),
  3. Bumps `*theme-generation*`, calls `engine-reconfigure-surfaces`, and marks all native windows, foreign SSD frames, backdrop, tab bar, and Front Panel dirty so visual changes appear **instantly**.
- Keep all new subsystems (especially the Phase 3 GUI toolkit) **lazily self-initializing** inside `session-sync-workspace`.

---

## Category 4 — `defconstant`, `(declaim (inline ...))`, and Package Changes

**Why it can trip a live reload:**
- Changing a numeric `defconstant` value (e.g. `+tab-bar-height+` in [lisp/tier1.lisp](../lisp/tier1.lisp)) raises `SB-EXT:DEFCONSTANT-UNEQL` on reload.
- Redefining an `(declaim (inline ...))` helper via single-form eval (`C-c C-c`) won't update already-compiled callers until their files are recompiled (whereas `(asdf:load-system :generix)` handles `:serial t` dependencies automatically).
- Renaming/removing exported symbols in [lisp/package.lisp](../lisp/package.lisp) can trigger package-variance warnings or symbol conflicts on live reload.

**What it takes to resolve (Effort: Tiny):**
- Reserve `defconstant` strictly for frozen C ABI layout constants ([lisp/hal-abi.lisp](../lisp/hal-abi.lisp)); use `defparameter` for any tunable UI/layout constant (`*tab-bar-height*`).
- Treat [lisp/package.lisp](../lisp/package.lisp) as append-only during live sessions (deprecate rather than delete exports mid-session).

---

## Category 5 — Stateless C Helpers (`libgenerix_font.so`, `libgenerix_pty.so`)

**Why it forces a restart today:**
- Both libraries are loaded once via `sb-alien:load-shared-object` ([lisp/canvas.lisp](../lisp/canvas.lisp#L128), [lisp/shell.lisp](../lisp/shell.lisp#L47)). `dlopen()` returns the cached handle for the same path even after recompilation.

**What it takes to resolve (Effort: Medium, low priority):**
- These two libraries are tiny (~200 LOC combined) and almost never change.
- If we ever want to hot-swap FreeType/text shaping without restarting, load versioned filenames (`build/libgenerix_font.<mtime>.so`) and call through a mutable alien function-pointer vector (closing old FT faces cleanly before switching).

---

## Category 6 — Tier 0 C Wayland/DRM HAL (`libhal_wlroots.so`) — *The Hard Boundary*

**Why it forces a restart today:**
- `libhal_wlroots.so` owns the live `wl_display` Unix socket, every connected Wayland client (`wl_client` / `wl_resource`), the DRM/KMS master FD + `wlr_session` (`libseat`), the EGL/GLES2 GPU renderer & scene graph, the `wlr_thread_main` pthread, and the XWayland child process.
- You cannot `dlclose()` and reload `libhal_wlroots.so` in-process while active pthreads, Wayland callbacks, and GPU objects hold code pointers into it.

**What it takes to resolve (3 tiers of ambition):**
1. **Tier 1 — Freeze & Shrink Tier 0 (Recommended Now):**
   - Keep `c/hal_wlroots.c` strictly as a **policy-free hardware & protocol bridge** (wlroots plumbing, input forwarding, surface lifecycle, frame-op playback).
   - Once the remaining protocol plumbing (cursor, clipboard, XWayland, fractional scale, maximize/minimize, DRM/VT) settles, **99% of future Generix evolution lives in Lisp** and never needs a C rebuild or restart.
2. **Tier 2 — Clean Session Save/Restore across Restart (Medium Effort):**
   - Persist open native Lisp workspace state (open editor buffers, shell working dirs, activity assignments, floating positions, active layout) to `~/.local/state/generix/session.sexp` so a rare Tier 0 restart restores your Lisp workspace in <1 second.
3. **Tier 3 — True Compositor Live-Exec Without Dropping Clients (Long-Term / Research):**
   - The Wayland wire protocol itself has no client-reconnect mechanism (except emerging `xx_session_management_v1`).
   - True zero-drop Tier 0 restart requires either a tiny permanent **Wayland socket broker process** holding client FDs across Generix restarts, or moving toward the long-term **LILAC Lisp kernel / pure-Lisp Wayland server** where even Tier 0 is live-redefinable Lisp!

---

## Recommended Action Plan

| Priority | Item | Eliminates Restart For… | Effort |
|---|---|---|---|
| **P0** | Compositor Fault Guard around `session-step` | Typos/runtime bugs during live hacking | ~30 LOC |
| **P0** | Declarative setting handlers + `reload-generix` command | New/edited setting observers, keymap clobbering, instant visual redraw | ~80 LOC |
| **P1** | Convert UI/app `defstruct`s → CLOS `defclass` + `ext` slot on Tier 1 structs | Adding fields to Front Panel, Notifications, Palette, Shell, or Tier 1 state | ~150 LOC |
| **P1** | Enforce **CLOS-only widgets** in Phase 3 Native GUI Toolkit | Every future widget, layout, theme, and Workbench feature | Built into Phase 3 |
| **P2** | Native workspace state snapshot (`session.sexp`) | Rare Tier 0 C HAL upgrades | ~100 LOC |
