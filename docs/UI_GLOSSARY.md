# Generix UI Glossary

Canonical vocabulary for Generix desktop surfaces, chrome, widgets, and interaction concepts. Use these exact terms in UI copy, documentation, settings, and discussions so everyone (human and AI agents alike) refers to the same component by the same name.

## Top-Level Desktop Surfaces

| Canonical Name | Former / Informal Names | Lisp Symbol / File | Description |
| :--- | :--- | :--- | :--- |
| **Desktop Backdrop** | Root window, wallpaper | `lisp/theme.lisp`, `lisp/session-chrome.lisp` | Full-output procedural Motif/CDE canvas beneath all windows (`:weave`, `:grid`, `:stipple`, `:parens`, `:linen`, `:solid`). Right-clicking opens the **Desktop Context Menu**. |
| **Top Status Strip** | Top bar, HUD bar | `lisp/session-chrome.lisp` | Optional top bar on every display in `:front-panel+top-strip` mode. Set `:top-bar-outputs` to `:panel` to restrict it to the **Front Panel** display. Hosts arbitrary configurable **Bar Widgets** (left, center, right zones). |
| **Front Panel** | Bottom bar, dock, taskbar | `lisp/front-panel.lisp` | Primary Motif/CDE bottom dock spanning the output width (supports `:front-panel-auto-hide`). Hosts reorderable **Bar Widgets**, **Activity Rockers**, **Pop-Up Subpanels**, and the **Mouse-Doc Strip**. |
| **Mouse-Doc Strip** | Bottom hint bar, status line | `lisp/front-panel.lisp` | Genera-inspired contextual pointer documentation strip built into the **Front Panel**, showing live Left / Middle / Right mouse button actions for whatever presentation or UI surface is currently under the cursor. |
| **Pop-Up Subpanel** | Dock drawer, chevron menu | `lisp/front-panel.lisp` | Upward-expanding Motif drawer attached to a **Front Panel** launcher tile (triggered by its `^` chevron handle). |
| **Desktop Context Menu** | Right-click menu, Openbox menu | `lisp/desktop-menu.lisp` | Cascading Motif popup menu triggered by right-clicking the **Desktop Backdrop** or clicking the LILAC menu button on the **Front Panel**. Backed by the live introspectable `*desktop-menu*` tree. |

## Window Management & Layouts

| Canonical Name | Former / Informal Names | Lisp Symbol / File | Description |
| :--- | :--- | :--- | :--- |
| **Activity** | Desktop, workspace, virtual desktop | `desktop-activity` (`lisp/tier1.lisp`) | Named, user-renamable workspace (`:dev`, `:web`, `:kernel`, `:docs`, etc.) with its own independent **Layout Mode** and remembered last-focused window/tab. |
| **Shadow Realm** | Parked windows | `lisp/tier1.lisp`, `lisp/palette.lisp` | Live windows parked outside all Activities and displays. Press `Super+Shift+P` to park one. Search `#shadow realm` in **Meta-Run** to bring it back. |
| **Activity Rockers** | Workspace buttons | `lisp/front-panel.lisp` | Tactile Motif toggle switches on the **Front Panel** (or `Super+1..4`) for switching **Activities** or renaming them. |
| **Layout Mode** | Tiling mode | `:bsp`, `:tabbed`, `:floating` | A display follows its **Activity** or pins a layout in **Display Arranger**. Choose **BSP** (default binary space partitioning with directional move/swap), **Tabbed** (maximized stack with a **Tab Strip**), or **Floating** (free-floating with snap quarters/halves). |
| **Window Frame (SSD)** | Titlebar, window border, decorator | `lisp/tier1.lisp`, `lisp/windows.lisp` | Unified 5px chiseled Motif Server-Side Decoration frame with action menu `[-]`, title, shade/roll-up, maximize, close buttons, and corner resize grips. |
| **Window Shade** | Roll-up, fold | `toggle-window-shade` | Openbox-style collapsed window state showing only the **Window Frame** titlebar. |
| **Tab Strip** | Tab bar | `lisp/session-chrome.lisp` | Horizontal strip of clickable window tabs displayed at the top of an output when that output uses the `:tabbed` **Layout Mode**. |

## Core Integrated Interfaces

| Canonical Name | Former / Informal Names | Lisp Symbol / File | Description |
| :--- | :--- | :--- | :--- |
| **Meta-Run** | Command palette, run dialog, launcher | `lisp/palette.lisp` | Unified floating fuzzy launcher (`Super+Space`, `Super+p`, `Alt+x`, `Super+r`) searching Commands (`>`), Executables (`!`), Files (`@`), Open Windows (`#`), Nyxt Tabs/Bookmarks (`%`), and Lisp Docs/Settings (`?`). |
| **Generix Super-Workbench** | Genera Super-Workbench, Workbench, Lisp Editor | `apps/workbench/workbench.lisp` | Dockable 2-zone IDE (`Super+e` to show or hide, `Super+grave` for the drop-down) combining **Code**, **REPL**, **Notes** (hierarchical **SilverBullet** + **Switchyard Notes**), and **Docs**, plus a collapsible right **Inspector / Debugger / Buffers / System / Output** drawer. |
| **Inspection Mode** | Visual probe, object inspector trigger | `Super+?` / `Super+Right-Click` | Explicit modal pointer inspection state; clicking any live presentation opens it in the **Object Inspector** without accidental normal-click popups. |
| **Bar Widget** | Front panel instrument, top bar item | `bar-widget-protocol` (`lisp/ui/`, `lisp/front-panel.lisp`) | Independent, live-reconfigurable, reorderable `generix.ui` component that can be mounted in either the **Front Panel** or the **Top Status Strip** (e.g. Clock, Host Activity, Brightness, Volume, GC Scope, AI Quota, Switchyard). |
| **Toast Notification** | Popup alert | `lisp/session-chrome.lisp` | Transient corner status banner with click-to-dismiss and non-blocking hitboxes. |
| **Quit Confirmation Dialog** | Exit modal | `lisp/session-chrome.lisp` | Modal Motif confirmation dialog opened by `Super+Escape` so accidental presses never kill a live session. |

## Core Native Apps (`apps/<name>/`)

- **Generix Super-Workbench** (`apps/workbench/`) — Code, REPL, Notes, Docs, Debugger, Inspector.
- **Side2 Mission Control** (`apps/side2/`) — Live Side2 daemon workspace/session/terminal/diff client.
- **File Browser** (`apps/file-browser/`) — Native presentation-aware GUI file manager.
- **Display Arranger** (`apps/displays/`) — [Monitor placement and window layouts](window-management.md) with a 10-second rollback timer.
- **Browser Desk** (`apps/nyxt-bridge/`) — Live Nyxt Common Lisp bridge.
- **Agent Desk** (`apps/agentic/`) — Desktop agentic integration & unified Attention Queue.
- **Settings Studio** (`lisp/settings.lisp`) — Live keybind explorer/rebinder, theme and layout settings. Studio saves `settings.lisp` beside handwritten `config.lisp`.
- **[World](SAVE_WORLD.md)** — Workbench controls for editing, saving and trying LILAC desktop generations and reviewing LIVE definitions.
