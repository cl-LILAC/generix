# Generix Ergonomics Wave — Decision Record & Implementation Plan

**Branch:** `feat/ergonomics-wave` · **Worktree:** `~/Repos/lilac/generix-wt-ergonomics-wave`  
**Date:** 2026-12-20 · **Status:** Design Locked (Ready for Phased Implementation)

---

## 1. Goal & Scope

Close the remaining "Lisp-machine cohesion" gaps across Generix's 37 applications, 112 presentation types, and 204 typed commands—making existing capabilities tactile, discoverable, extensible by plugins, and scriptable from the REPL without breaking Generix's strict engineering invariants.

### In Scope (4 Locked Pillars)
1. **Universal Right-Click Presentation Action Menu + Meta-Run Click-to-Supply Arguments**
2. **Open Meta-Run Provider Protocol (`define-meta-run-provider`) + Expanded `define-generix-plugin` Lifecycle**
3. **`GENERIX-USER` (`:gx`) Ergonomic Desktop Scripting Facade**
4. **Contextual Keymap Cheat-Sheet (`Super+/`) + Declarative Activity Blueprints & Native `session.sexp` Restore**

### Explicitly Deferred (Out of Scope for This Wave)
- **Object Shelf & Typed Presentation Ring (`Super+V`)** — deferred to a follow-up wave.
- **Desktop Rules & Event Conductor (`define-desktop-rule`)** — deferred to a follow-up wave.
- **Async streaming Meta-Run providers** — v1 providers are strictly fast/cached & non-blocking on open.

---

## 2. Locked Design Decisions

### Pillar 1 — Presentation Action Menu & Click-to-Supply Arguments
- **Uniform Pointer Contract across all native apps:**
  - **Left click:** Primary action.
  - **Middle click:** Splice object into the active Listener / Workbench REPL.
  - **Right click (explicit presentations only):** Opens the **Presentation Action Menu** *only* on `ui-presentation-chip` subclasses (covering `data-row`, `icon-tile`, `calendar-day-cell`, `ui-chooser-row`, `item-chip`, `extension-chip`, etc.). Ordinary widgets (text editors, sliders, canvases) keep their native right-click behavior untouched.
  - **`Super+?` / Visual Probe (and `Super+Shift+X` X-Ray):** Deep object/layout probe remains unchanged.
- **Presentation Action Menu structure:**
  - Dynamically built for the clicked presentation `(object, ptype)`:
    1. **Top section:** Applicable 1-arg typed commands from `(generix.protocol:find-commands-for-type ptype)`.
    2. **Separator**
    3. **Bottom universal section:** `Inspect`, `Splice into REPL`, `Copy`, `Stage for Agent` (`generix.agentic:stage-for-agent` when loaded).
  - Rendered as a compositor overlay surface (`ensure-overlay-surface` / `upload-overlay-surface`) in active Motif/Chroma Lithograph chrome (`theme-paint-bevel`, surface-aware tokens).
  - Fully keyboard navigable (`j`/`k`/arrows, `Enter`, `Esc`) and mouse clickable; auto-dismisses on outside click, `Esc`, Activity switch, or session lock.
- **Meta-Run Click-to-Supply Arguments (Context-First + Pick Mode):**
  - When a typed command is highlighted in Meta-Run:
    - If a compatible hovered/focused context object exists, `Enter` executes on it immediately (preserving current fast path).
    - Pressing `Tab` (or selecting `"Pick target on screen…"`) enters **Target-Pick Mode**: Meta-Run minimizes/yields focus while Tier 1 Target Lighting illuminates **all matching `ui-presentation-chip`s across all visible native windows** (extending `meta-run-update-target-lighting` in `lisp/palette.lisp` beyond windows & Front Panel hit-boxes).
    - Clicking any lit presentation supplies that live CLOS object directly as the command's argument and invokes the command; `Esc` cancels cleanly and clears target lights.

### Pillar 2 — Open Meta-Run Provider Protocol & Plugin Lifecycle
- **`define-meta-run-provider` (`lisp/palette.lisp` / `lisp/protocol.lisp`):**
  - Replaces the hardcoded `append` collector list in `meta-run-refresh-candidates` (`lisp/palette.lisp`) with an open CLOS provider registry.
  - Provider descriptor fields: `:id`, `:category` (existing or custom), `:prefix` (optional single-char query prefix), `:badge`, `:priority`, `:collector` (function `(engine &key editor-app) -> list of palette-item`), `:documentation`.
  - **Performance contract:** Collectors MUST read from cached in-memory state—never spawn blocking subprocesses or perform network I/O when Meta-Run opens.
  - Built-in sources (native apps, windows, buffers, commands, XDG `.desktop`, Firefox, Nyxt, Passwords vault, project/home files, docs) are migrated onto `define-meta-run-provider` cleanly.
  - Follow-on app providers (e.g. `lispamp` tracks/bookmarks, `calendar` events, `switchyard` hosts, `hacker-news` saved stories) can register themselves directly in their own subsystems with zero edits to `lisp/palette.lisp`.
- **Expanded `define-generix-plugin` (`lisp/plugins.lisp`):**
  - Extend `registrations` / `forget-registration` / `declared-items` beyond `(:mode :drawer :notes :bar :panel :menu)` to also snapshot and cleanly unload:
    - `:command` (`*commands*`)
    - `:meta-run-provider` (`*meta-run-providers*`)
    - `:keybind` (tracked keymap entries)
    - `:application` (`*applications*`)

### Pillar 3 — `GENERIX-USER` (`:gx`) Ergonomic Scripting Facade
- Flesh out the existing `defpackage #:generix-user` stub (`lisp/package.lisp`) with nickname `#:gx` and a dedicated module (`lisp/user-facade.lisp`), exporting ~25 curated, well-documented desktop verbs & REPL helpers:
  - **Windows & Activities:** `focused-window`, `windows`, `activities`, `current-activity`, `switch-activity`, `focus-window`, `float-window`, `park-window`, `recall-window`
  - **Apps & UI:** `open-app`, `notify`, `set-theme`, `set-backdrop-shader`, `reload-desktop`
  - **Presentations & REPL:** `inspect`, `splice`, `clip`, `paste`, `present-to-agent`
  - **Customization & Blueprints:** `bind-key`, `set-setting`, `get-setting`, `define-activity-blueprint`, `apply-blueprint`, `save-session-state`, `restore-session-state`
- All exported symbols carry full docstrings (`audit-exported-docstrings`), use live dynamic dispatch (hot-reload safe), and avoid leaking internal Tier 1 `sap-ref-*` or private `::` internals.

### Pillar 4 — Contextual Keymap Cheat-Sheet (`Super+/`) & Activity Blueprints / `session.sexp`
- **Contextual Keymap Cheat-Sheet (`Super+/`):**
  - Toggleable overlay (`Super+/` to open/close, `Esc` to dismiss) rendered on an off-heap overlay surface (`ensure-overlay-surface`).
  - Two-column layout live-read directly from `generix.protocol:*keymaps*` (never stale, always reflects Settings Studio user rebinds):
    - **Left column:** Active window / application keymap(s) (e.g. Editor Evil/SLIME chords, Workbench modes, GBC Studio, Firefox bridge).
    - **Right column:** Global WM chords (`*global-keymap*`).
  - Instant **type-to-filter** narrows both columns by chord or command name/docstring.
- **Declarative Activity Blueprints + Native `session.sexp` Restore:**
  - **`(define-activity-blueprint name &key activity outputs layout apps post-hook documentation)`**:
    - Declarative Lisp recipe runnable from `config.lisp`, REPL (`gx:apply-blueprint`), or Meta-Run (`>apply-blueprint`).
    - Supports both native Generix apps (with initial paths/modes/floating geometry) and opt-in foreign Wayland apps (launched via `build-desktop-env-args`) placed onto specified monitors/layouts.
  - **Automatic Native `session.sexp` Snapshot & Restore (`~/.local/state/generix/session.sexp`):**
    - Persists open native Lisp windows (application name, activity, floating bounds, editor open buffer pathnames, shell working directories, Workbench active mode/split) safely using `*read-eval* nil` and atomic temp-file rename.
    - Never persists secrets (Passwords vault state, sensitive settings, lock passphrases are strictly excluded).
    - Foreign Wayland apps are intentionally *not* magically restored by `session.sexp`; repeatable foreign setups use Activity Blueprints.

---

## 3. Non-Negotiable Invariants (`Skills/generix-dev.md`)

1. **0 B steady-state idle allocation:** All new overlays (Presentation Action Menu, Target-Pick lighting, `Super+/` Keymap Cheat-Sheet) and Meta-Run provider registries must allocate **0 bytes** across 4,096 idle `session-step` ticks when inactive/quiescent.
2. **CLOS-only state:** Every new state holder, provider descriptor, blueprint, and menu item uses `defclass` (zero new `defstruct`s) for live hot-reload safety.
3. **Theme & chrome discipline:** Use `generix.theme:theme-paint-bevel` / `generix.ui:paint-bevel` and surface-aware tokens (`theme-semantic-fg`, `theme-chrome-*`, `theme-well-*`) — zero hardcoded dark-mode RGBA literals; verify legibility across Chroma Lithograph (dark + light) and Motif presets.
4. **Docstrings & zero external deps:** Pure SBCL + existing HAL; every exported symbol carries a docstring (`audit-exported-docstrings`).
5. **Single source of truth for pointer hints:** Front Panel Mouse-Documentation Strip advertises the exact right-click Action Menu behavior on `ui-presentation-chip`s.

---

## 4. Phased Implementation Plan

| Phase | Deliverable | Primary Files | Verification Gates |
| --- | --- | --- | --- |
| **Phase 1** | Open `define-meta-run-provider` registry + migrate built-in Meta-Run sources + expand `define-generix-plugin` lifecycle | `lisp/protocol.lisp`, `lisp/palette.lisp`, `lisp/plugins.lisp`, `lisp/package.lisp` | Unit tests for provider registration/priority/prefix/unload + `test-shell-palette` + 0 B idle gate |
| **Phase 2** | Universal Right-Click Presentation Action Menu on `ui-presentation-chip` + Target-Pick Mode (lighting native `ui-presentation-chip`s + click-to-supply arg) | `lisp/presentation-menu.lisp` *(new)*, `lisp/ui-core.lisp`, `lisp/ui-widgets.lisp`, `lisp/palette.lisp`, `lisp/session-input.lisp`, `lisp/session-chrome.lisp`, `generix.asd` | Headless mock + wlroots screenshot captures (dark + light themes), right-click isolation test on non-chip widgets, click-to-supply arg test, 0 B idle gate |
| **Phase 3** | `GENERIX-USER` (`:gx`) ergonomic facade + `Super+/` Contextual Keymap Cheat-Sheet overlay with live type-to-filter | `lisp/user-facade.lisp` *(new)*, `lisp/keymap-overlay.lisp` *(new)*, `lisp/session-input.lisp`, `lisp/session-chrome.lisp`, `lisp/package.lisp`, `generix.asd` | Export docstring audit, REPL smoke tests for `:gx` verbs, `Super+/` filter/capture test (dark + light), 0 B idle gate |
| **Phase 4** | Declarative `define-activity-blueprint` + native `session.sexp` snapshot/restore (secret-safe, `*read-eval* nil`) + Meta-Run integration | `lisp/workspace-blueprints.lisp` *(new)*, `lisp/session-workspace.lisp`, `lisp/user-facade.lisp`, `generix.asd` | Round-trip save/restore test (editor buffers, shell cwds, activities, floating bounds, secret exclusion), blueprint apply test, full Switchyard `chungus1` regression sweep |
