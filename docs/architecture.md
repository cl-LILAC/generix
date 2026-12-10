# Architecture & Design Pillars

## 1. What Makes It Symbolics-Like (Not Just a WM in Lisp)

1. **Presentations (Typed UI):** Every drawn element carries a reference to the live Lisp object and semantic presentation type it represents. When a command expects a `window`, `pathname`, `process`, or `command`, hovering anywhere on screen highlights valid candidates and lets the user pass them directly.
2. **Shared Live Heap + Foreign App Containment:** Native tools (compositor policy, listener, inspector, file browser, doc examiner, editor) share a live CLOS world. Foreign Linux apps (browsers, games, Electron) are hosted as Wayland surfaces wrapped in Lisp proxy objects so they still participate in workspaces, tagging, and commands.
3. **Commands & Conditions as Universal UX:** User actions are first-class Command objects with typed arguments and preconditions. Failures enter structured Conditions and Restarts rather than silent crashes or hung UIs.
4. **Live Evolution:** Redefining classes, methods, layouts, or keymaps updates running state (`update-instance-for-redefined-class`) without tearing down the session.

---

## 2. The 3-Tier Memory Architecture

Garbage collection pause latency—not raw CPU throughput—is the #1 threat to desktop responsiveness in SBCL. SBCL's default generational GC (`gencgc`) is stop-the-world for Lisp threads, so the system is structured into three explicit memory tiers:

### Tier 0 — Native Non-Lisp Scanout & Input Thread (Zero GC Exposure)
- Lives in the thin `wlroots` C shim (and later, interrupt/driver layer in a Lisp kernel).
- Owns hardware cursor updates, VSync presentation, DMA-BUF compositing of foreign Wayland surfaces, and raw input queueing.
- **Never touches the Lisp heap.** SBCL's stop-the-world GC signal only halts Lisp threads, so even a Lisp GC pause or REPL hiccup will not freeze the pointer or stutter video playback in foreign apps.

### Tier 1 — Lower-Level Lisp Compositor, Layout & Render-List Engine (Manual + Arenas)
- Runs in SBCL, targeting **zero GC heap consing on steady-state frames**.
- **Per-frame scratch:** Uses SBCL's built-in arena allocator (`sb-vm:new-arena`, `sb-vm:with-arena`, `sb-vm:rewind-arena`). Transient layout passes, hit-testing scratch, damage-region merges, and draw-list assembly allocate in an arena bypassed by GC and reset in O(1) at end of frame. Strict discipline (audited via `sb-vm:points-to-arena` in debug builds) ensures arena objects never escape to the traced heap.
- **Persistent low-level structures:** Scene nodes, spatial indices, vertex/instance buffers, ring buffers, and glyph atlas metadata live in off-heap foreign memory (`mmap` / custom Lisp slab & pool allocators accessed via `sb-sys:sap-ref-*`) or pinned `static-vectors`.
- **Stack allocation:** `(declare (dynamic-extent ...))` for local vectors and closures in hot paths.
- **Off-heap bulk media:** Decoded images, textures, audio buffers, and Wayland SHM/DMA-BUF handles never live in the traced Lisp heap.

### Tier 2 — Upper-Level Desktop World (Idiomatic Common Lisp + Tuned GC)
- CLOS objects, MOP-backed reactive slots, Presentations, Command Tables, Listener, Inspector, Documentation Examiner, and native apps.
- Uses normal SBCL GC, kept snappy because Tier 1 keeps bulk data and per-frame churn off the traced heap.
- **GC tuning & scheduling:**
  - Tune `sb-ext:bytes-consed-between-gcs` so gen-0 collections stay sub-millisecond.
  - Trigger opportunistic `(sb-ext:gc :gen 0)` immediately *after* submitting a frame commit (during post-VSync slack) rather than letting allocations surprise mid-frame.
  - Wire `sb-ext:*after-gc-hooks*` and `sb-ext:get-bytes-consed` into a live frame-budget HUD so consing regressions are immediately visible.
  - Benchmark SBCL's `--with-mark-region-gc` once real workloads exist.

> **Portability bonus:** Tier 1's manual slab/pool allocators and flat buffer layouts translate directly to a future bare-metal Lisp kernel.

---

## 3. Two-Layer Fault Isolation (Solving Emacs's Lockup Problem)

In SBCL, killing an arbitrary thread (`sb-thread:terminate-thread`) inside the core image is unsafe if that thread holds a lock or is mid-mutation of shared state. Isolation therefore splits cleanly into two layers:

### Layer 1 — Guarded In-Core Execution (Compositor Policy, Layouts, Themes, UI)
- The core event/compositor loop is strictly non-blocking (no synchronous disk/network/subprocess waits).
- Every dynamic hook or user-redefinable method (e.g., `layout-workspace`, `render-chrome`, `handle-key`) runs behind a **guarded dispatch / circuit breaker**:
  - Condition handlers catch unhandled errors immediately.
  - A frame-budget watchdog catches runaway loops or excessive stalls.
  - On fault, the core automatically swaps back to the **last-known-good** implementation and opens an Inspector/Debugger pane focused on the failed method.
- An emergency chord handled on the Tier 0 input path can always summon a minimal recovery listener or roll back the last hot reload.

### Layer 2 — Out-of-Core Worker SBCL Images (Heavy / Experimental / Untrusted Tasks)
- Long-running jobs, heavy parsers, background indexers, or experimental user extensions run in sibling SBCL worker processes connected via Unix sockets / shared-memory ring buffers.
- Remote objects are projected into the core as lightweight **proxy Presentations** so the desktop still feels like one unified Lisp environment, while a wedged or OOMing worker can be cleanly `SIGKILL`ed with zero impact on the desktop.

#### Keeping Multi-Image Isolation Memory-Efficient
Naively spawning 20 full SBCL processes with independent heaps would waste RAM. To keep the footprint tight:
1. **Shared read-only `.core` mapping:** SBCL `mmap`s read-only and static/immobile code spaces from the core file; Linux shares those clean pages automatically across every SBCL process launched from the same core (typically only a few MB of private dirty pages per idle worker).
2. **Small dynamic-space cap per worker:** Launch workers with bounded `--dynamic-space-size` (e.g., 128–256 MB by default, raised explicitly for heavy jobs) and compact on idle.
3. **Pool by trust/subsystem, not per-command:** Don't spawn a new OS process per command or widget. Use a small pool of long-lived worker domains (e.g., `core-de`, `io-workers`, `sandbox/experimental`, plus dedicated workers only for heavyweight apps).
4. **Zero-copy shared memory for payloads:** Pass large buffers (thumbnails, text buffers, search results) via `memfd` / shared-memory arenas rather than serializing huge S-expressions over pipes.

---

## 4. Documentation & Discovery as a First-Class Pillar

Discoverability is built into the defining macros from line one, not bolted on later:

- **Self-registering structural macros:** `define-protocol`, `define-command`, `define-presentation-type`, `define-hook`, `define-setting`, and `define-keymap` require/record structured metadata (docstrings, argument types, defaults, examples, and source locations via `sb-introspect`) as live CLOS objects in a central registry.
- **Hypertext Docs as Presentations:** Every symbol, command, class, protocol, or setting displayed in the Documentation Examiner is a live Presentation—click to inspect live state, jump to source, list callers/implementations, or edit and recompile in place.
- **Visual Probe ("Inspect Anything on Screen"):** A universal chord turns the pointer into an inspector probe; clicking any window, panel, border, or text region shows the underlying Lisp object, presentation type, layout node, applicable commands, and source definition.
- **Context-Aware Command Discovery:** Live overlay showing not only active key chords (`which-key`), but also *which commands accept the presentation type currently under the pointer or selection*.

---

## 5. Language Strategy: Common Lisp + Layered DSLs (Not a Custom Lisp)

**Decision:** Build directly in **Common Lisp (SBCL)** using clean package boundaries, CLOS/MOP protocols, and small targeted DSLs—do **not** build a custom Lisp dialect (thin or thick) on top of SBCL for the desktop environment.

### Rationale
- **Full SBCL performance & tooling for free:** A custom interpreter or bytecode VM layered on SBCL immediately throws away SBCL's native amd64 compiler, type inference, `sb-vm:with-arena`, `sb-sprof`, disassembler, and SLY/SLIME inspector/debugger ecosystem—and forces you to maintain two languages, two debuggers, and two mental models.
- **CL *is* a language-building substrate:** Everything you might want from a "desktop Lisp" (declarative UI trees, reactive CLOS slots via MOP, typed commands, clean user-facing namespace, sandboxing via restricted packages/macros) is better achieved as a **curated CL package + macro DSL** that compiles straight down to native SBCL code.
- **No impedance mismatch between core and extensions:** One of Symbolics Genera's greatest strengths was that there was *no wall* between "system language" and "scripting language" (unlike C + Elisp in Emacs, or C++ + JS in GNOME Shell). Inspecting a user command and stepping straight down into the compositor's layout engine in the same debugger is only seamless when both are Common Lisp.
- **Where a restricted surface *does* make sense:** A curated user package (e.g., `LISP-DE-USER`) that exports the clean desktop vocabulary (`define-command`, `define-layout`, `defsetting`, etc.) and hides raw Tier 1 `sap-ref-*` / FFI internals by default—giving beginners and scripts a clean, opinionated ergonomics layer without inventing a new language.

---

## 6. Target Platform & Optimization Stance

- **SBCL + amd64** only to start.
- **No inline ASM / custom VOPs in the DE phase:** Heavy pixel/compositing work belongs on the GPU (shaders, DMA-BUF), not hand-written CPU assembly. Typed `defstruct`s, off-heap `sap-ref-*`, arenas, and flat specialized arrays already put SBCL within ~1.5–3× of C. Revisit `sb-simd` or VOPs only when profiling proves a real CPU bottleneck (e.g., text shaping/rasterization) or when entering bare-metal kernel work.
