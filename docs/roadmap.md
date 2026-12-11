# Roadmap & Standalone Launch Guide

## Standalone Bare-DRM/KMS Launch (Non-Nested)

When running directly from a Linux TTY or Display Manager (SDDM / GDM / greetd):

### Safety Escape Hatches Built Into Tier 0
- **`Ctrl+Alt+F1..F12`:** Handled directly inside the non-Lisp Tier 0 C thread (`wlr_session_change_vt`) — switches back to another Linux VT even if SBCL were paused or wedged.
- **`Super+Escape`:** Cleanly shuts down the compositor and returns to your TTY / login manager.
- **Session log:** `/tmp/generix-session.log` records full startup & runtime output.
- **Live remote REPL:** Bound on `127.0.0.1:4005` (`nc 127.0.0.1 4005` from VT2 or SSH, or Emacs SLIME if Swank is loaded).

### Option 1 — Quick Test from a Linux TTY (No System Files Touched)
1. Switch to a free VT (e.g., `Ctrl+Alt+F3`) and log in.
2. Run:
   ```bash
   cd ~/Repos/lilac/generix
   ./scripts/generix-session.sh
   ```
3. Inside `generix`:
   - `Super+Return` — launch Alacritty
   - `Super+Tab` — hot-swap Tiled ↔ Master-Stack
   - `Super+?` — toggle Visual Probe mode (click any window or HUD element to inspect)
   - Click `CL-USER>` prompt — type & evaluate live Lisp expressions (click any presentation pill while typing to splice the live object!)
   - Click `[INSPECTOR]` / `[DOCS]` / `[WORKERS]` tabs on the right pane
   - `Super+Escape` — exit cleanly back to VT3

### Option 2 — Install into Wayland Display Manager (SDDM / GDM / greetd)
```bash
sudo install -m 644 ~/Repos/lilac/generix/packaging/generix.desktop /usr/share/wayland-sessions/generix.desktop
```
Then pick **generix** from your session selector at the login screen.

---

## Next Track (Deferred Until Interactive Kernel Work): Option D — Pure-Lisp Software Framebuffer Backend

**Goal:** Validate the HAL seam independently of Linux/`wlroots` and create a reusable renderer for the concurrent bare-metal Lisp kernel effort.

### Planned Scope
1. Implement `lisp-framebuffer-backend` (100% Common Lisp, zero `wlroots`, zero C) satisfying the formal `display-backend` protocol (`protocol-compliance-report` = 100%).
2. Render `OP-CLEAR`, `OP-RECT`, `OP-PUSH/POP-CLIP`, and `OP-TEXTURED-QUAD` directly into a flat off-heap RGBA/BGRA linear framebuffer (`sap-ref-32` / `sb-simd` optional later).
3. Verify the exact same upper desktop stack (`tier1`, `overlay`, `protocol`, `session`, `worker`) renders identically without Linux/Wayland underneath—ready to drop straight onto a UEFI GOP / VESA / `virtio-gpu` framebuffer in a Lisp kernel.

## Other Future Ideas
- GPU-instanced `OP-GLYPH-RUN` + rounded borders shader pass inside `c/hal_wlroots.c` (replacing `wlr_scene` rect borders while keeping `c/hal.h` identical).
- Workspaces / Genera "Activities" as first-class Presentation objects.
- Multi-monitor independent output layouts (`wlr_output_layout` per-output frame packets).
- Interactive in-desktop source editor pane jumping directly to `sb-introspect` source locations from the Document Examiner.
