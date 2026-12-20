# Generix App Ideas

Future native `generix.ui` desktop applications and utilities to build as Generix matures.
All desktop apps live under `apps/<name>/` as standalone ASDF subsystems (`generix/<name>`) so they share `generix.ui`, `generix.theme`, and `generix.protocol` cleanly on Linux today and inside `lilac-os` tomorrow.

## Guiding Principles

1. **Common Lisp First, Explicit Exceptions:** Built-in desktop apps should be almost exclusively Common Lisp and deeply integrated into Generix (Presentations, Object Inspector, Workbench/REPL splicing, `present-to-agent`, live redefinition). There are plenty of great standalone Linux apps already—only build a Generix-native app when the Lisp-machine angle adds real value. Whenever a non-Lisp dependency is warranted (thin C codec/media/compositor shims, audited security CLIs, system tools, non-Lisp mobile platforms, or ToS-gated web services), call the exception out explicitly.
2. **Promote Shared Patterns into `generix.ui`:** When a capability built for one app turns out to be useful in another, use good judgment to extract and generalize it into `generix.ui` instead of accumulating near-identical per-app widgets (see [Toolkit Promotion Candidates](#toolkit-promotion-candidates-generixui) below).
3. **Hacker Juice & Tactile Craft:** Apps should feel *alive*, flashy, and genuinely fun to operate for classic MIT-sense hackers—live oscilloscopes, tactile Motif/hardware gauges, crisp micro-feedback, instant drill-down, keyboard-first flow, and zero-dead-text presentations.

---

## Core Daily-Driver Apps

### Activity Monitor ("Activity Dashboard")
- **Status:** Evolves existing `generix/process-inspector` prototype (`apps/process-inspector/process-inspector.lisp`).
- **Goal:** Full-window companion to the Front Panel Host Activity widget:
  - Sortable `ps` process table with deep drill-down (ancestry tree, threads, open file descriptors/sockets, memory maps/PSS, cgroup, redacted env view, signal/renice controls).
  - `btop`/`htop`-style hardware telemetry (per-core CPU, RAM/swap/PSI, GPU/VRAM, disk I/O, network sparklines).
  - **Device Tree** explorer (`/sys/bus/{pci,usb}`, DRM outputs/GPUs, block/NVMe devices, network links) modeled as inspectable CLOS objects.
- **Lisp Machine Twist:** Displays live SBCL heap/arena/GC/thread, Layer 2 worker, and `guarded-hook` telemetry right alongside Linux kernel processes, with one-click Object Inspector and `M-.` jump-to-source on Generix internal tasks.
- **Explicit Exceptions:** None required on Linux (`/proc`, `/sys`, `pidfd` syscalls directly from SBCL; `lilac-init` control socket).

### Native File Browser ("Finder / Dolphin × Dired")
- **Status:** Evolves existing `generix/file-browser` prototype (`apps/file-browser/file-browser.lisp`).
- **Goal:** Daily-driver GUI file manager with Places/Bookmarks sidebar, clickable breadcrumbs, list/column views, inline file preview pane (text/code, images, git status, metadata), async copy/move/rename/trash/mkdir, open-with, and "Open Shell / Workbench Here".
- **Lisp Machine Twist:**
  - Every file, folder, and archive is a typed presentation (`fs-entry`, `fs-directory`, `fs-lisp-file`, `fs-image-file`, `git-repo`).
  - Drag or splice any selected file straight into the Generix Workbench REPL or Shell (`#P"/path/to/file"`), or send to an agent via `present-to-agent`.
  - Filter or batch-operate on the current view with live Lisp predicates (e.g., `(lambda (f) (> (entry-size f) 1048576))`) and Dired-style mark-and-act commands.
- **Explicit Exceptions:** Shares the thin image decode shim with Image Viewer for thumbnail/preview rendering.

### Screenshot & Region Capture Utility
- **Goal:** First-class native screenshot tool integrated directly into the compositor (`wlr_output` / scene-graph readback, zero external `grim`/`slurp` dependency required).
- **Modes:** Full output, active window (by clicking a window presentation), interactive drag-select region overlay (rendered via `generix.ui` with live pixel coordinates and dimensions).
- **Lisp Machine Twist:** Every captured screenshot becomes a first-class typed presentation (`generix-screenshot`) that can be:
  - Copied straight to the Wayland clipboard (`image/png`)
  - Saved to `~/Pictures/Screenshots/`
  - Published directly as a Switchyard artifact
  - Sent straight to an AI coding agent via `present-to-agent`
  - Annotated lightly (arrows/boxes/text callouts/crop) in place before saving or sharing
- **Keybinds:** `Print` / `Super+Shift+s` (region capture), `Super+Print` (active window).
- **Explicit Exceptions:** Compositor framebuffer readback lives in the thin C11 HAL shim (`c/hal_wlroots.c`).

### Image Viewer & Pixel Loupe
- **Goal:** Fast, zero-bloat viewer for PNG/JPG/BMP/WebP/SVG with smooth zoom/pan, fit-to-window, directory filmstrip, and pixel-grid loupe mode.
- **Lisp Machine Twist:**
  - Pixel color picker produces live `#xAARRGGBB` color presentations you can drop directly into `generix.theme` or inspect in the Workbench.
  - Natural companion to Screenshot (preview/annotate) and File Browser (inline image preview), plus pixel-art / UI mockup inspection.
- **Explicit Exceptions:** Thin C image decode shim (`stb_image` or `libpng`/`libjpeg`/`libwebp`) for fast decoding into BGRA surfaces.

### Lisp Calc ("Paper Tape × HP-48 × Symbolics")
- **Goal:** Crisp Motif scientific & programmer desktop calculator with algebraic + RPN modes and a scrollable paper tape.
- **Lisp Machine Twist:**
  - Backed directly by Common Lisp's numeric tower: exact rationals (`1/3 + 1/6 => 1/2`), arbitrary-precision bignums, complex numbers, hex/octal/binary bitfield/register inspector (handy for `lilac-os` kernel & driver work and retro dev), and unit conversions.
  - Every result on the tape is a live presentation clickable/spliceable into the REPL or other apps, and custom buttons/formulas can be `defun`'d live in Lisp.
- **Explicit Exceptions:** None (100% pure Common Lisp).

### Hardware Rack / Control Center
- **Goal:** Unified Motif hardware control deck for PipeWire per-app audio mixer & output selection, display brightness, battery/power profiles, and Wi-Fi/Bluetooth quick toggles.
- **Lisp Machine Twist:** Clean backend protocol (`hardware-control-protocol`) talking to Linux sysfs/PipeWire/`iwd`/BlueZ today and native `lilac-os` device services tomorrow.
- **Explicit Exceptions:** Talks to existing Linux hardware daemons/CLIs (`wpctl`/`pw-dump`, `iwd`, `bluetoothctl`, sysfs) behind the CLOS protocol.

---

## System, Media & Everyday Utilities

### System Agent Bus, Global Generix MCP & Merge Master (`generix/agent-bus`)
- **Goal:** Always-on desktop-level MCP bus, SIDE2-independent agent session discovery, and serialized **Merge Master** worktree train for multi-agent repos, paired with a distinct **`Agent Bus`** mode inside Super-Workbench (separate from Side2 so it works for users who don't use Side2).
- **Lisp Machine Twist:**
  - Any loaded Generix subsystem or app dynamically registers tools via `register-bus-tool` on ONE system-wide Unix-socket MCP daemon (`scripts/generix-mcp`), federating compositor (`sys_*`), agent registry (`bus_*`), Merge Master (`merge_*`), and Workbench (`wb_*`) tools.
  - Passive `/proc` agent discovery + explicit MCP registration tracks live `claude`/`codex`/`agy`/`opencode` sessions, worktrees, branches, and dirty files.
  - **Merge Master** scans all repo worktrees, renders a live File-Overlap Conflict Radar (clicking a file jumps straight to Workbench Editor), and coordinates a persistent per-repo serialized merge queue (`[Claim Next]`, `[Promote]`, `[Hold]`, `[Rebase main]`, `[Merge -> main]`).
- **Explicit Exceptions:** Invokes `git` CLI via `generix.async:run-bounded-command` for worktree inspection, rebase, and fast-forward merge; thin Python stdio<->Unix-socket bridge (`scripts/generix-mcp`).

### Generix Epoch (Snapshot Manager & World Timeline — Btrfs GUI)
- **Goal:** Native GUI for Btrfs (the planned default filesystem for `lilac-os`) covering subvolumes, scheduled/manual snapshots, read-only diff inspection, `btrfs send/receive` backups, scrub/balance status, and bootable rollback.
- **Lisp Machine Twist:** Directly realizes `lilac-os` Pillar 2 (*Persistent, Rollbackable World*) by pairing **Btrfs filesystem snapshots** with **Generix config states and SBCL world generations** into one unified **World Timeline**. Users can inspect snapshot diffs as live `fs-entry` presentations, open historical files side-by-side in Workbench, and annotate/tag generations before risky changes.
- **Explicit Exceptions:** Invokes `btrfs` tooling (and/or Snapper/privilege-escalation boundary) behind a `snapshot-protocol` CLOS seam rather than reimplementing filesystem management in Lisp.

### Calendar, Clock & Agenda
- **Goal:** Popover attached to the Front Panel Clock widget (plus expandable full-window calendar/agenda view) showing a crisp month grid, timezones, and daily agenda/reminders.
- **Backends:** **Portable calendar formats only** — local `.ics` (iCalendar) files and standard CalDAV behind a `calendar-backend-protocol`. Intentionally skips proprietary OAuth flows (no Google Calendar OAuth integration).
- **Lisp Machine Twist:** Dates and events are live presentations; clicking any date opens or creates the linked SilverBullet / Switchyard daily note directly inside the Generix Workbench, and upcoming events can fire desktop hooks or Front Panel indicators.
- **Explicit Exceptions:** None beyond standard HTTP/TLS if/when CalDAV sync is enabled.

### Winamp-Style Music Player (Dual-Mode Audio Deck)
- **Goal:** Tactile Motif/Winamp-inspired music deck (compact faceplate, LCD scroll ticker, transport, EQ, playlist editor, shade mode, live spectrum analyzer / oscilloscope) built around two **100% ToS-clean** modes:
  1. **Native Player Mode:** Plays local libraries (FLAC, MP3, OGG, Opus, plus chiptune formats like VGM/GBS/NSF), Internet radio (Icecast/SomaFM), and self-hosted **OpenSubsonic / Navidrome / Jellyfin / MPD** servers.
  2. **"Winamp Cockpit" Mode (for YouTube Music & web players):** Controls the official YouTube Music web player running in a pinned Nyxt buffer (via `generix/nyxt-bridge`) or any MPRIS2-enabled browser/PWA, while tapping **PipeWire's audio output** to drive a real-time FFT spectrum analyzer / oscilloscope. Keeps YouTube Music completely ToS-compliant (zero `yt-dlp` scraping or unofficial stream extraction) while delivering the full Winamp desktop experience.
- **Lisp Machine Twist:** Tracks, playlists, and radio stations are typed presentations (`audio-track`, `playlist`) usable from the Command Palette, Front Panel mini-transport, or Lisp hooks (e.g., auto-pause or activity-linked playlists).
- **Explicit Exceptions:** Thin native audio playback/decode shim (`libmpv` or PipeWire + decoders) and PipeWire monitor tap for FFT visualization; official web playback stays inside Nyxt/browser for streaming services.

### Hacker News Desktop Reader (`generix/hacker-news`)
- **Goal:** Tactile Motif/CDE split-pane Hacker News reader with feed tabs (`Top`, `Best`, `New`, `Ask`, `Show`, `Saved`), Algolia live search (`/`), persistent read/saved state with `+N new` comment deltas, and a keyboard-driven foldable comment tree (`j`/`k`, `n`/`p` top-level jumps, `Space`/`z`/`Z` subtree folding).
- **APIs:** Talks directly to the official public **Firebase HN API** (`hacker-news.firebaseio.com/v0/`) and **Algolia HN Search/Items API** (`hn.algolia.com/api/v1/` — single-request full comment trees and search) behind a CLOS `hn-backend-protocol`, paired with a deterministic `mock-hn-backend` for offline/headless tests.
- **Lisp Machine Twist:**
  - Every story (`hn-story`), comment (`hn-comment`), and user (`hn-user`) is a first-class typed presentation with Object Inspector drill-down, `present-to-agent` context serialization, and one-key access to **SilverBullet Notes** clippings in Super-Workbench. Open the article (`o`) or discussion (`Shift+o`) in your default browser.
  - Live Lisp filter/boost predicates (`*hn-mute-domains*`, `*hn-boost-predicates*`) can be edited interactively from the Workbench REPL to mute domains or highlight/filter stories matching custom Lisp predicates.
- **Explicit Exceptions:** Invokes `curl` via `generix.async:run-bounded-command` (strict argument vector, no shell interpolation) on background worker threads for HTTPS JSON fetches.

### LLM Studio (`generix/llm-chat`)
- **Goal:** Native Motif/CDE + Chroma Lithograph desktop studio for local and LAN LLMs with a unified multi-backend CLOS protocol (`Avalon / llama.cpp`, `Ollama`, `Open WebUI` API, localhost OpenAI-compatible servers, and an offline `mock-llm-backend`), incremental SSE/NDJSON token streaming with clean mid-stream cancellation, live VRAM / context / `tok/s` telemetry, collapsible `<think>` reasoning cards, and local branchable S-exp/Markdown conversations (`~/.local/share/generix/chats/`).
- **Lisp Machine Twist:**
  - Endpoints (`llm-endpoint`), messages (`llm-message`), conversations (`llm-conversation`), and extracted fenced code blocks (`llm-code-block`) are first-class typed presentations with Object Inspector drill-down and secret-safe `serialize-for-agent` context packets.
  - Live REPL-editable presets (`*llm-presets*`, `defchat-preset`) and endpoint registry (`*default-llm-endpoints*`) can be tuned without restarting the window.
  - Deep cross-app Generix splicing: attach the active Super-Workbench Editor buffer, local text/image files, or the latest `generix-screenshot` (base64 vision multimodal payloads), evaluate fenced Lisp code blocks directly in a bounded sandbox or open them in a Workbench scratch buffer, clip conversations to SilverBullet Notes, hand off prompts to Diffusion Studio (`llm-illustrate-turn`), and optionally read replies aloud via Kokoro TTS (`bc250-1:8880`).
- **Explicit Exceptions:** Invokes `curl` via `generix.async:run-bounded-command` for metadata/telemetry fetches and streaming `uiop:launch-program` (`curl -sS -N --no-buffer`) for HTTP SSE/NDJSON streaming and optional Kokoro TTS playback (`pw-play`/`aplay`).

### Diffusion Studio (`generix/diffusion-studio`)
- **Goal:** Native Motif/CDE × Chroma Lithograph darkroom & persistent render queue/gallery inspired by `bc250-1:8190`'s Playground UI, supporting `txt2img` and `img2img`, clickable Style/Anchor/LoRA prompt chips, batch queueing (1–12), seed reuse, live queue controls, and one-click handoff to Image Viewer & Pixel Loupe.
- **Backends (`image-gen-backend-protocol`):** Clean three-backend CLOS seam (plus deterministic offline `mock-diffusion-backend` for zero-network tests):
  1. **BC-250 Playground (`:bc250-playground`, `:8190`):** Talks directly to `playground_server.py`'s persistent server-side queue, gallery history, and LoRA discovery (`/api/sd-info`, `/api/state`, `/api/jobs`, `/api/images/<file>`).
  2. **Direct `sd-server` / A1111 (`:sd-a1111`, `:8189`):** Talks directly to `/sdapi/v1/{sd-models,loras,txt2img,img2img}` with local PNG cache & history.
  3. **ComfyUI Saved Workflow Runner (`:comfyui`, `:8188`):** Parameterized runner for saved API workflow templates (`01-z-image-turbo`, `02-z-image-gguf`, `03-sdxl-lora`, `04-qwen-image-lora`, plus `~/.config/generix/comfy-workflows/`) via `/prompt`, `/queue`, `/history`, and `/view` — intentionally **NOT** cloning ComfyUI's visual node-graph editor.
- **Lisp Machine Twist:**
  - Every endpoint (`diffusion-endpoint`), queued/finished job (`diffusion-job`), finished render (`generated-image`), and LoRA (`lora-spec`) is a first-class typed presentation with Object Inspector drill-down, `present-to-agent` serialization, SilverBullet Notes clipping (prompt/seed/settings + local PNG link), and background completion toasts.
  - Style chips (`*diffusion-style-chips*`), character anchor chips (`*diffusion-anchor-chips*`), endpoints (`*default-diffusion-endpoints*`), and parameter-sweep scripts (`diffusion-batch-sweep`) are live REPL-editable in Common Lisp; Screenshot Studio, File Browser, and Image Viewer hand off images straight into `img2img` via `send-image-to-diffusion-img2img`.
- **Explicit Exceptions:** Invokes `curl` via `generix.async:run-bounded-command` (strict argument vector, stdin JSON, binary PNG fetch) on background worker threads and shares the `generix.image-studio` / `generix.image` codec shim for PNG/JPEG/WebP decoding.

### Service & System Manager (`generix/service-manager`)
- **Goal:** Native Motif/CDE × Chroma Lithograph service supervisor, log tailer, and safe system power console supporting both `lilac-init` and `systemd` behind a single pluggable CLOS `service-manager-protocol` (`:lilac-init`, `:systemd-user`, `:systemd-system`, and deterministic offline `:mock`).
- **Backends & Capabilities:**
  - **`lilac-init` (`/run/cl-init/control.sock` + `lilac-ctl` fallback):** Speaks the live newline-delimited s-expression v0 control protocol (`*read-eval*` strictly `NIL`) for service start/stop/restart, `:recent-logs` tailing, interactive **Faults & Restarts** resolution (`:retry-service`, `:disable-service`, `:mark-failed`), and per-slot **Generations** management (`:activate-generation`, `:confirm-generation-healthy`, `:rollback-generation`).
  - **`systemd` (`:user` / `:system`):** Wraps `systemctl`, `journalctl`, and `loginctl` via bounded argument-vector subprocesses with strict unit-name validation, mapping failed units into actionable retry fault records.
  - **Safe 2-Step System Power Controls:** `Lock`, `Suspend`, `Reboot`, and `Poweroff` controls with an inline 2-click confirmation banner (`Confirm` / `Cancel`) for destructive transitions.
- **Lisp Machine Twist:** Every service (`managed-service`), pending fault (`service-fault-record`), system generation (`system-generation`), and log record (`service-log-line`) is a first-class typed CLOS presentation with Object Inspector drill-down, `serialize-for-agent` context packets, and one-click handoff to Super-Workbench Logs.
- **Explicit Exceptions:** Invokes `systemctl`, `journalctl`, `loginctl`, and optional `lilac-ctl` via `generix.async:run-bounded-command` (strict arg vectors, zero shell interpolation); direct `lilac-init` control uses SBCL `sb-bsd-sockets:local-socket` natively.

### Weather App
- **Goal:** Lightweight Front Panel weather instrument (current temp + condition icon) that opens a clean Motif forecast card (hourly, 7-day, severe weather alerts, optional radar image) over keyless/open feeds (Open-Meteo, NWS).
- **Lisp Machine Twist:** Forecast and alert objects are presentations polled on the same zero-cons async worker pattern as `generix/ai-quota`, hookable into Front Panel alert lamps or daily notes.
- **Explicit Exceptions:** None (HTTP JSON client + optional radar image via shared image decoder).

### Phone Companion / KDE Connect Equivalent (*Working names: Generix Relay / Generix Courier*)
- **Goal:** Lightweight personal bridge between an Android phone and Generix: bidirectional clipboard sync, phone notifications forwarded as Generix toasts, quick file/URL share, media remote, battery/status indicator, and "Ring My Phone". Deliberately distinct from Switchyard's infrastructure/ADB fleet-ops tooling.
- **Lisp Machine Twist:** Incoming notifications, links, and shared files become live Generix presentations, and any Generix presentation (`fs-entry`, URL, `generix-screenshot`) can implement a `send-to-phone` command.
- **Explicit Exceptions:** The Android companion app is written in **Kotlin** (non-Lisp platform exception) speaking a small, authenticated LAN/Tailscale protocol to the Common Lisp desktop daemon.

---

## Deferred (Recorded for Later)

### Passwords App (`generix/passwords` — Bitwarden First)
- **Status:** Implemented (read-only v1 in `apps/passwords/`).
- **Goal:** Fast Motif vault browser and palette quick-picker for looking up credentials, TOTP codes, and secure notes without leaving Generix.
- **Lisp Machine Twist:** Clean `vault-protocol` CLOS interface so **Bitwarden** is the first backend and KeePassXC / `pass` / others can plug in cleanly later; integrates into the Command Palette (`Super+p`) and Meta-Run with auto-expiring Wayland clipboard copy.
- **Explicit Exceptions & Security Boundaries:**
  - Wraps the **official `bw` CLI binary** behind `vault-protocol` (100% read-only; never invokes `bw serve` or write subcommands; never reimplements vault cryptography, KDF, or sync protocol in Common Lisp).
  - Only opaque `vault-entry` metadata (title, username, folder, ID) enters presentations. Secret material is fetched strictly on demand and never exposed to `serialize-for-agent`, presentation print strings, REPL history, or debug logs.
  - Clipboard copies auto-clear after a short timer (verifying clipboard ownership via FNV-1a fingerprint first), revealed secrets auto-hide after 15 s, and vault sessions lock on idle, Generix session lock, or window close.

---

## Toolkit Promotion Candidates (`generix.ui`)

As these apps are built, prefer promoting recurring UI mechanics into `generix.ui` (typically when a second app needs the same pattern) rather than duplicating custom controls:

- **`ui-image-viewport`**: Pan/zoom/fit/pixel-grid BGRA canvas view (Image Viewer, Screenshot preview/annotation, File Browser preview, Weather radar, Music Player album art).
- **Sortable/filterable `ui-table` headers**: Column sorting, widths, and filter bars (Activity Monitor, File Browser, Snapshot Manager, Switchyard, Passwords).
- **`ui-breadcrumb-bar`**: Clickable path/hierarchy bar (File Browser, Snapshot Manager, Docs).
- **`ui-bar-meter` / multi-series `ui-sparkline`**: Telemetry bars, VU meters, and FFT spectrum strips (Activity Monitor, Winamp Player, Hardware Rack, Weather).
- **`ui-calendar-grid`**: Reusable month grid with clickable date presentations (Calendar/Agenda, Snapshot Manager timeline, Workbench Notes).
- **Inline confirmation / countdown banner**: Shared destructive-action / revert guard (File Browser, Snapshot Manager, Activity Monitor, Displays KEEP/REVERT).
- **`ui-secret-input`**: Masked text entry that skips history/serialization (Passwords, pairing/unlock prompts).
