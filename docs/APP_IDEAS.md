# Generix App Ideas

Future native `generix.ui` desktop applications and utilities to build as Generix matures.

## Screenshot & Region Capture Utility
- **Goal:** First-class native screenshot tool integrated directly into the compositor (`wlr_output` / scene-graph readback, zero external `grim`/`slurp` dependency required).
- **Modes:** Full output, active window (by clicking a window presentation), interactive drag-select region overlay (rendered via `generix.ui` with live pixel coordinates and dimensions).
- **Lisp Machine Twist:** Every captured screenshot becomes a first-class typed presentation (`generix-screenshot`) that can be:
  - Copied straight to the Wayland clipboard (`image/png`)
  - Saved to `~/Pictures/Screenshots/`
  - Published directly as a Switchyard artifact
  - Sent straight to an AI coding agent via `present-to-agent`
  - Annotated lightly (arrows/boxes/text callouts) in place before saving or sharing
- **Keybinds:** `Print` / `Super+Shift+s` (region capture), `Super+Print` (active window).
