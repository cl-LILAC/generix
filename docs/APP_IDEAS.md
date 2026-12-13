# Generix App Ideas

Future native `generix.ui` desktop applications and utilities to build as Generix matures.
All desktop apps live under `apps/<name>/` as standalone ASDF subsystems (`generix/<name>`) so they share `generix.ui`, `generix.theme`, and `generix.protocol` cleanly on Linux today and inside `lilac-os` tomorrow.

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

## Native File Browser ("Finder / Dolphin × Dired")
- **Goal:** Daily-driver GUI file manager (`generix/file-browser`, evolved from the existing prototype) with Places/Bookmarks sidebar, clickable breadcrumbs, list/column views, inline file preview pane (text, images, metadata), copy/move/rename/delete/mkdir, open-with, and "Open Terminal / Workbench Here".
- **Lisp Machine Twist:**
  - Every file, folder, and archive is a typed presentation (`pathname`, `git-repo`, `lisp-source`, `image-file`).
  - Drag or splice any selected file straight into the Generix Super-Workbench REPL to insert `#P"/path/to/file"`.
  - Filter or batch-operate on the current view with live Lisp predicates (e.g. `(lambda (f) (> (file-size f) 1048576))`) or Dired-style mark-and-act commands.

## Lisp Calc ("Paper Tape × HP-48")
- **Goal:** Crisp Motif scientific & programmer desktop calculator with algebraic + RPN modes and a scrollable paper tape.
- **Lisp Machine Twist:**
  - Backed directly by Common Lisp numbers: exact rationals (`1/3 + 1/6 => 1/2`), arbitrary-precision bignums, complex numbers, hex/octal/binary bitfield inspector (handy for `lilac-os` kernel & driver work), and unit conversions.
  - Every result on the tape is a live presentation clickable/spliceable into the REPL or other apps, and custom buttons/formulas can be defined live in Lisp.

## Image Viewer & Pixel Loupe
- **Goal:** Fast, zero-bloat viewer for PNG/JPG/BMP/SVG with smooth zoom/pan, fit-to-window, directory filmstrip, and pixel-grid loupe mode.
- **Lisp Machine Twist:**
  - Pixel color picker produces live `#xAARRGGBB` color presentations you can drop directly into the Theme Engine or inspect in the Workbench.
  - Natural companion to the Screenshot Utility and pixel-art / UI mockup inspection.

## Hardware Rack / Control Center
- **Goal:** Unified Motif hardware control deck for PipeWire per-app audio mixer & output selection, display brightness, battery/power profiles, and Wi-Fi/Bluetooth quick toggles.
- **Lisp Machine Twist:**
  - Clean backend protocol (`hardware-control-protocol`) talking to Linux sysfs/PipeWire/NetworkManager today and native `lilac-os` device services tomorrow.

## Calendar, Clock & Agenda Popover
- **Goal:** Popover attached to the Front Panel Clock widget showing a crisp month grid, timezones, and daily agenda/reminders.
- **Lisp Machine Twist:**
  - Clicking any date opens or creates the linked SilverBullet / Switchyard daily note directly inside the Generix Super-Workbench.

## Deep System Monitor ("Activity Dashboard")
- **Goal:** Full-window companion to the Front Panel Host Activity widget with live CPU/GPU/RAM/Disk/Network sparklines, sortable process tree, signal/renice controls, and open file descriptors.
- **Lisp Machine Twist:**
  - Displays live SBCL heap/arena/GC/thread & hook-guard telemetry right alongside Linux kernel processes, with one-click Object Inspector access on Generix internal tasks.
