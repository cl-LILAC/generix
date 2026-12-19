# RFC: `generix.ui` Native GUI Toolkit & Interactive Lisp Workbench

- **Status:** **v2 — Consensus Approved** (incorporating all peer-review findings from [ui-workbench-review-codex.md](./ui-workbench-review-codex.md))
- **Repo:** `/home/swatson/Repos/lilac/generix`
- **Visual Reference:** Switchyard Artifact `generix--ui-workbench-mockups` (Rev 1)

---

## Consensus Architectural Contracts (Locked Before Implementation)

### 1. Clipping & Coordinate Space (`c/font_ft.c`, `lisp/canvas.lisp`, `lisp/ui-core.lisp`)
- **Half-open pixel clip rectangles** stored in dynamically scoped bindings associated with the target `rgba-canvas` (preserving `rgba-canvas`'s existing struct/FFI contract cleanly across hot reloads!).
- `with-canvas-clip (canvas x y w h)` intersects with the parent clip and canvas allocation; non-positive extents short-circuit cleanly; `unwind-protect` always restores previous bounds.
- **FreeType C clipping (`c/font_ft.c`):** Add a new entry point `generix_font_draw_clipped(...)` accepting `(clip_x0, clip_y0, clip_x1, clip_y1)` while preserving exact row stride, bearing, baseline, advance, and alpha blending. Keep a runtime fallback in `lisp/canvas.lisp` (reusable tightly packed BGRA scratch blit) if a running session still has an older `.so` loaded without the new symbol!
- **Retained content-local coordinates:** `ui-node` bounds are integer pixels in window-content space (derived from `draw-window-frame`). Screen → window → content conversion happens once in the `ui-window-app` adapter; scroll translation is applied once per `ui-scroll-view`. Hit-testing clips to viewports and walks children in reverse paint order.

### 2. Unified Pointer Sequence Ownership & HAL Grab Derivation (`lisp/session.lisp`, `lisp/windows.lisp`)
- Add `window-handle-pointer-motion (win eng sx sy)` and `window-handle-pointer-button (win eng sx sy button state mods)` to `WINDOW-PROTOCOL` (with foreign methods returning `NIL`, and legacy native apps mapping left-press to `window-handle-click` and uncaptured motion to `window-handle-hover` so every existing app keeps working identically).
- **Single pointer capture owner on `desktop-session`:** Mutually exclusive with WM window drag (`%session-drag-mode` / `%session-pending-drag-surf`). While captured by a `ui-root` widget (sash, scrollbar thumb, slider, pressed button), all motion and the matching release button go directly to the capturing widget *before* hover, sloppy focus, or new hit tests — even if the cursor leaves the window!
- **Ordinary Middle/Right clicks:** `:tabbed` middle/right handlers claim the event *only* on an actual tab hit; otherwise 272/273/274 route cleanly into native content.
- **Centralized HAL grab mask:** Recompute `+hal-grab-keyboard+` / `+hal-grab-pointer+` from a single function of `(locked-p, probe-p, wm-drag-p, ui-capture-p, native-wants-kbd-p)`. Cancel capture cleanly on detach, hide, window close, Activity switch, lock, or unwind (validating `native-window-live-p`).
- **Scroll wheel:** Route at engine pointer, bubbling from deepest visible node to the nearest scrollable ancestor with room in the requested direction; preserve horizontal `dx` and detent vs smooth policy.

### 3. Focus, Key Routing & Bound Key Repeat (`lisp/session.lisp`, `lisp/ui-core.lisp`)
- Split **desktop window focus** (owned by `desktop-session`) from **intra-window widget focus** (owned by `ui-root`, restored when window regains desktop focus).
- Replace hardcoded class checks in `%native-app-wants-kbd-grab-p` and Settings capture with app capability generics (`app-wants-keyboard-grab-p`, `app-capturing-chords-p`) with legacy defaults.
- **Key press order:** Lock screen → active exclusive chord capture → `*global-keymap*` → focused widget → ancestors → root `Tab` / `Shift+Tab` (`ISO_Left_Tab`) traversal over visible, enabled, attached descendants.
- **Bound key repeat:** Bind repeat to `(window, node, keycode)` and check widget repeatability so holding Eval, Tab, or prefix chords never repeats 30 Hz. Disarm on release, focus/target change, lock, or detach.

### 4. Dual 0 B GC Acceptance Gates (`engine-tick` + whole idle `session-step`)
- Track separate counters on `ui-root` for `layout-count`, `paint-count`, `upload-count`.
- On a dirty pass, repaint the full visible root & chrome (no stale siblings after backing clear), preserving retained layout when only paint is dirty.
- Eliminate idle consing in `session-sync-workspace` (zero-cons iteration over `engine-surfaces` & constant-time empty worker check) so **both** `engine-tick` AND thousands of idle `session-step` cycles allocate **0 B** with zero redundant paints/uploads.

### 5. Minimal, Live-Reloadable CLOS Toolkit API (`generix.ui`)
- **ASDF Load Order:** `theme → overlay → windows → ui-core → ui-widgets → apps → editor → shell → palette → settings → front-panel → notifications → workbench-eval → workbench-tour → workbench → session`.
- **Core classes:** `ui-node`, `ui-container`, `ui-root`, `ui-window-app`.
- **Presentation sentinel:** Explicit `object-bound-p` / sentinel slot on `ui-node` so presenting Lisp `NIL` works cleanly (defaults to presenting the widget itself when unbound!). One shared session adapter keeps Mouse-Doc strip hints and actual L/M/R actions 100% consistent.
- **Core widgets (Milestone A):** `ui-vstack`, `ui-hstack`, `ui-split-pane`, `ui-tab-view`, `ui-scroll-view` (single geometry calculation for paint/hit/thumb-drag), `ui-label`, `ui-divider`, `ui-button`, `ui-toggle`, `ui-radio-group`, `ui-slider`, `ui-text-input`, `ui-presentation-chip`, `ui-tree`, `ui-table`, `ui-sparkline`.
- **Live reload hook:** `reload-generix` invalidates `ui-root` layout/paint caches and clears transient pointer capture while preserving buffer identity, valid focus, scroll offsets, and sash positions.

### 6. Interactive Lisp Workbench & Pre-Unwind Condition/Restart Debugger (Milestone B)
- **Reuse `editor-buffer`:** Extract shared document/editing/scanner/paren/form/source-lookup ops from `lisp/editor.lisp` so `ui-code-view` composes directly with `editor-buffer` (embeddable in both Dev Forms and Guided Tour lesson cards!) while keeping legacy `open-editor` and `edit-source` intact. Inline result chips map visually to lines without ever mutating saved file text or undo history.
- **Three honest Condition/Restart semantics (zero compositor blocking!):**
  1. **Tier 2 Sandbox Worker:** Dedicated nonblocking transport thread per worker (`*read-eval* nil`, framed messages, job-ID routing). Pre-unwind `handler-bind` inside child publishes bounded stack frames + opaque restart indices/descriptions and parks *in the child* until the user clicks a restart (including argument input for `use-value`) or cancels/closes!
  2. **Supervised Live-Image Evaluator Thread:** Trusted forms needing live Lisp object identities run on a dedicated evaluator thread (never holding UI locks while parked); desktop mutations queue cleanly back to the main thread.
  3. **Compositor / Layout-Hook Faults (`session-step-guarded`):** Install a pre-unwind `handler-bind` *inside* `session-step-guarded` to capture a bounded diagnostic incident snapshot before unwinding; Workbench displays the incident with **new-operation** recovery actions (`Retry Repaint`, `Re-enable Hook`, `Reload Generix`) without pretending an unwound restart is still live.
- **Guided Tour (`workbench-tour.lisp`):** Curated beginner → power-user cards with `[RUN LIVE]`, `[RUN SANDBOX]`, and honest scoped `[REVERT]` (restoring snippet text, fresh sandbox, or explicitly recorded setting values).
- **Wiring:** `Super+e` shows or stows Workbench (`toggle-super-workbench`). Use `open-workbench` to always open or focus it. `open-editor` and `edit-source` keep their existing behavior.

---

## Disjoint Two-Worker Parallel Plan (`LILAC-W1`)

| Worker | Worktree & Branch | Exclusive File Ownership | Deliverables & Gates |
|---|---|---|---|
| **Worker A** (`session_id: 20`) — Toolkit & Integration | `../generix-wt-ui` (`feat/ui-toolkit`) | `c/font_ft.c`, `lisp/canvas.lisp`, `lisp/windows.lisp`, `lisp/session.lisp`, `lisp/package.lisp`, `generix.asd`, `Makefile`, `lisp/theme.lisp`, `lisp/protocol.lisp`, `lisp/front-panel.lisp`, `lisp/ui-core.lisp`, `lisp/ui-widgets.lisp`, `tests/test-ui-toolkit.lisp` | Clipped FreeType+bitmap canvas, unified pointer capture/motion/button/grab routing, focus & bound key repeat, whole-step 0 B GC idle sync, full `generix.ui` CLOS toolkit + `ui-window-app`, `make test-ui-toolkit` + full suite green |
| **Worker B** (`session_id: 26`) — Workbench & Evaluator | `../generix-wt-workbench` (`feat/workbench`) | `lisp/editor.lisp`, `lisp/worker.lisp`, `lisp/workbench-eval.lisp`, `lisp/workbench-tour.lisp`, `lisp/workbench.lisp`, `tests/test-workbench.lisp` | Extracted `editor-buffer` editing API, nonblocking restart-capable Tier 2 + live-thread evaluator transport, Guided Tour cards, System Explorer, Live Object Inspector, Condition/Restart Debugger, `tests/test-workbench.lisp` |

**Integration Flow:**
1. Both workers branch from the exact consensus commit on `main`.
2. **Worker A** builds & verifies Milestone A (`generix.ui` + canvas clip + session pointer/focus/0-GC) in `../generix-wt-ui`.
3. **Worker B** concurrently builds & tests the editor extraction, nonblocking restart-capable `worker.lisp` / `workbench-eval.lisp` transport, and tour/inspector models in `../generix-wt-workbench` (standalone tests passing before UI wiring!).
4. Once Worker A lands `generix.ui` on `main`, Worker B rebases onto `main` cleanly (zero file conflicts!), attaches the Workbench views onto `generix.ui`, and we run the combined `make test-all` + visual screenshot verification!
