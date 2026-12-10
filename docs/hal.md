# Hardware Abstraction Layer (HAL) Sketch

The HAL is the **single hard seam** between the Lisp desktop environment and the host platform.

- **Linux backend (today):** A thin C shim (~500–1,500 LOC) wrapping `wlroots` (Wayland, DRM/KMS, libinput, XWayland, Vulkan/GLES2) and running the Tier 0 non-Lisp scanout thread.
- **Lisp kernel backend (future):** Direct hardware/virtio-gpu/framebuffer + HID drivers implementing the exact same protocol.

## Hard Boundary Rules

1. **Zero backend leakage:** No `wlroots` structs, `wl_listener`s, Wayland protocol types, or POSIX file descriptors leak above the HAL. Upper layers only see opaque integer IDs (`output-id`, `surface-id`, `texture-id`) and flat HAL structs/events.
2. **Flat, copy-free data exchange:** The HAL communicates through two lock-free / double-buffered memory regions rather than chatty per-primitive FFI callbacks:
   - **Upbound Event Ring (HAL → Lisp):** Fixed-size event records written by Tier 0, drained once per tick by Tier 1.
   - **Downbound Frame Packet (Lisp → HAL):** Double-buffered scene + draw-list commands built in Tier 1 (using off-heap buffers / arenas) and atomically swapped to Tier 0 for scanout.
3. **Tier 0 stays GC-immune:** The C shim never invokes Lisp callbacks from inside VSync or input threads. Lisp polls/waits on a single wakeup fd (e.g., `eventfd`) and drains the event ring on its own thread.

---

## 1. Core Opaque Handles

All handles are 64-bit generational IDs (`(unsigned-byte 64)`: 32-bit index + 32-bit generation) so stale references from Lisp are safely ignored rather than causing use-after-free crashes in Tier 0.

- `output-id` — Physical monitor or nested host window.
- `surface-id` — Foreign client surface (Wayland/XWayland toplevel or popup).
- `texture-id` — Native Lisp-uploaded GPU texture (glyph atlas, icon sheet, offscreen cache).
- `seat-id` — Logical input seat (keyboard + pointer + touch).

---

## 2. Upbound Stream: Events (HAL → Lisp)

Fixed-size tagged C struct (e.g., 64 bytes per record) in a single-producer/single-consumer ring buffer:

### Output & Frame Clock Events
| Event | Payload | Notes |
| --- | --- | --- |
| `EV-OUTPUT-ADDED` | `output-id`, `width`, `height`, `refresh-mhz`, `scale-fp`, `x`, `y` | Logical/physical geometry & HiDPI scale |
| `EV-OUTPUT-CHANGED` | `output-id`, updated geometry/scale/mode | Monitor hotplug or nested resize |
| `EV-OUTPUT-REMOVED` | `output-id` | Cleanly evacuate workspaces |
| `EV-FRAME-TICK` | `output-id`, `frame-seq`, `present-time-ns`, `next-deadline-ns` | Drives frame pacing & post-commit GC scheduling |

### Input Events
| Event | Payload | Notes |
| --- | --- | --- |
| `EV-KEY` | `seat-id`, `time-ns`, `keycode`, `keysym`, `modifiers`, `state` (`press`/`release`/`repeat`) | Hardware emergency chord intercepted in Tier 0 before forwarding |
| `EV-POINTER-MOTION` | `seat-id`, `time-ns`, `dx`, `dy`, `abs-x`, `abs-y` | Tier 0 updates hardware cursor immediately; Lisp receives coalesced motion |
| `EV-POINTER-BUTTON` | `seat-id`, `time-ns`, `button`, `state`, `modifiers` | Hit-testing happens in Tier 1/2 |
| `EV-POINTER-AXIS` | `seat-id`, `time-ns`, `source`, `dx`, `dy`, `discrete` | Scroll wheel / touchpad |

### Foreign Surface Lifecycle Events (Wayland/XWayland)
*(On a bare-metal Lisp kernel with only native apps, this group simply never fires—zero dead weight.)*

| Event | Payload | Notes |
| --- | --- | --- |
| `EV-SURFACE-MAP` | `surface-id`, `parent-id`, `kind` (`toplevel`/`popup`), `init-w`, `init-h`, `app-id-off`, `title-off` | String bytes placed in an auxiliary ring/arena |
| `EV-SURFACE-UNMAP` | `surface-id` | Window hidden or closed |
| `EV-SURFACE-COMMIT` | `surface-id`, `buf-w`, `buf-h`, `damage-x/y/w/h` | Client posted new DMA-BUF/SHM frame |
| `EV-SURFACE-META` | `surface-id`, `title-off`, `app-id-off`, `urgent-p` | Title/metadata updated |
| `EV-SURFACE-REQUEST` | `surface-id`, `request` (`move`/`resize`/`maximize`/`fullscreen`/`close`) | Client-initiated hint; Lisp policy decides |

---

## 3. Downbound Stream: Frame Packet & Commands (Lisp → HAL)

### A. Double-Buffered Scene & Draw List (Submitted Per Dirty Frame)
Lisp writes flat, packed 32/64-byte draw commands into the back buffer and performs one atomic pointer/index swap (`hal_commit_frame(output_id, frame_seq, cmd_count)`). If Lisp does not commit a new frame, Tier 0 keeps re-compositing the last committed scene (so foreign video/games still update at full refresh rate!).

| Draw Op | Payload | Purpose |
| --- | --- | --- |
| `OP-CLEAR` | `rgba` | Background clear |
| `OP-PUSH-CLIP` / `OP-POP-CLIP` | `x, y, w, h` | Scissor rect stack |
| `OP-RECT` | `x, y, w, h, radius, fill-rgba, border-rgba, border-w` | Panels, window frames, focus highlights, presentation boxes |
| `OP-TEXTURED-QUAD` | `texture-id, src-rect, dst-rect, tint-rgba` | Icons, cached surfaces, images |
| `OP-GLYPH-RUN` | `atlas-texture-id, instance-offset, glyph-count, rgba` | Batched GPU instanced text rendering (references a flat glyph-instance array in the same frame buffer) |
| `OP-FOREIGN-SURFACE` | `surface-id, dst-rect, clip-rect, opacity, corner-radius` | Zero-copy DMA-BUF composite of a Wayland/XWayland client |

> **Why keep draw ops this small?** Six primitives cover ~99% of a crisp, fast Genera-style desktop (panels, borders, highlights, instanced text, icons, foreign windows) and map trivially onto both Vulkan/GLES2 on Linux and a simple software/virtio-gpu renderer on a future Lisp kernel.

### B. Control & Resource Operations (Direct Thin FFI Calls)
Low-frequency calls made from Tier 1 outside the hot pixel path:

- **Foreign Surface Control:**
  - `hal-surface-configure(surface-id, width, height, flags)` (tiled, activated, fullscreen)
  - `hal-surface-focus(seat-id, surface-id)`
  - `hal-surface-close(surface-id)`
  - `hal-surface-send-key / pointer-motion / pointer-button / pointer-axis` (only for events Lisp chooses to forward rather than intercept as desktop commands)
- **Cursor Control:**
  - `hal-cursor-set-shape(seat-id, shape-enum)` (default, pointer, text, probe/inspect, resize-*)
  - `hal-cursor-set-texture(seat-id, texture-id, hotspot-x, hotspot-y)`
- **GPU Texture / Atlas Management:**
  - `hal-texture-create(width, height, format)` → `texture-id`
  - `hal-texture-upload-region(texture-id, x, y, w, h, sap-ptr, stride)` (for incremental glyph atlas / image uploads from off-heap memory)
  - `hal-texture-destroy(texture-id)`
- **Emergency Recovery Hook:**
  - `hal-set-emergency-chord(modifiers, keycode)` — handled directly in Tier 0; raises a high-priority `EV-EMERGENCY-RESET` (and optionally forces a minimal built-in fallback overlay if Lisp stops heartbeating).

---

## 4. Lisp-Side Protocol Sketch (`define-protocol`)

On the Lisp side, the HAL is formally described using the self-documenting protocol system so both the `wlroots` adapter and a future kernel backend satisfy the same inspectable contract:

```lisp
(define-protocol display-backend
  "Low-level display, input, and surface compositing interface.
   Implemented by the wlroots C shim on Linux and by native drivers
   on a future Lisp kernel."
  (:generic backend-start (backend &key nested-p width height)
   "Initialize the backend and start its scanout/input loop.")
  (:generic backend-stop (backend)
   "Cleanly tear down outputs, surfaces, and native resources.")
  (:generic backend-wait-events (backend timeout-ms)
   "Block until events are available in the upbound ring or timeout expires.")
  (:generic backend-drain-events (backend handler-fn)
   "Invoke HANDLER-FN with stack/arena-scoped event records. Must not cons.")
  (:generic backend-begin-frame (backend output-id)
   "Acquire the writable back-buffer draw list for OUTPUT-ID.")
  (:generic backend-commit-frame (backend output-id frame-buffer)
   "Atomically publish FRAME-BUFFER to Tier 0 for the next VSync scanout.")
  (:generic backend-upload-texture (backend texture-id rect sap stride)
   "Upload raw pixel bytes from foreign memory into a GPU/framebuffer texture.")
  (:generic backend-configure-surface (backend surface-id width height state-flags)
   "Notify a foreign client surface of its new geometry and activation state."))
```

---

## 5. Settled Decisions & Remaining Open Questions

### Settled (Slice 1)
- **C shim language:** Plain **C11** (`c/hal.h`, `c/hal_mock.c`) for zero friction with `wlroots` C macros/`pkg-config`. Zig remains an option later if we want to modernize the shim.
- **Event string transport:** Ring-backed 64 KiB UTF-8 string arena inside `hal_event_ring_t` (`off` + `len` pairs on events) so Tier 0 never `malloc`s per event.
- **Milestone 0 `wlroots` renderer:** Use `wlroots` 0.20 + `wlr_scene` behind `c/hal.h` first to get real foreign Wayland surfaces and native Lisp overlays on screen quickly, then upgrade the shim's internals to custom GLES2/Vulkan instanced shaders without changing Lisp above the HAL.
- **Interactive REPL:** Target SLIME first while keeping core protocols editor-agnostic.

### Remaining Open Questions (For Slice 2/3)
1. **Text shaping & rasterization ownership:**
   - *Leaning Option A:* Keep FreeType + HarfBuzz in Lisp via FFI (writing rasterized glyphs into off-heap memory and uploading sub-rects to a GPU glyph atlas via `hal-texture-upload-region`) so Lisp owns all font metrics, line breaking, and presentation hit-testing cleanly.
2. **Damage tracking granularity:**
   - Start with full-output draw-list rebuilds on dirty frames; add dirty-rect clipping later only if profiling or bare-metal software rendering calls for it.
3. **Worker-image IPC transport:**
   - Length-prefixed binary frames over Unix domain sockets + `SCM_RIGHTS` `memfd` descriptors for large buffers vs. shared-memory ring buffers matching the HAL pattern.
