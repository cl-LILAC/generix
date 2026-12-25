# Voyager — Native Lisp-Driven WPE WebKit Browser for Generix

Voyager is Generix's fast, zero-Wayland-capable daily browser powered by **WPE WebKit 2.54+** (`wpe-webkit-2.0` + `wpe-platform-2.0`), with 100% native Generix chrome (`generix.ui` + Litho Stone / Motif / Classic themes), **vertical persistent tab groups**, a **MNT Reform resource diet**, **modeless chords + Spacemacs-style leader key**, and **120 Hz `:gpu-ui` link-hint badges & Which-Key HUD** composited directly over the live web viewport.

## Zero HAL / Kernel Entanglement Boundary

Voyager is strictly separated into three isolated layers so `generix-desktop` and `libhal_*.so` stay 100% browser-free (preserving the bare-metal LILAC kernel roadmap):

1. **Layer 1 — Generic Embedded Foreign Surface (`lisp/tier1.lisp`, `lisp/session-input.lisp`)**
   - Adds 5 unboxed slots on `surface-entry` (`embedded-foreign-id`, `embedded-x/y/w/h`) and a generic `*embedded-surface-claimers*` hook.
   - Zero changes to `c/hal.h` (`HAL_ABI_VERSION = 1u`) or `libhal_*.so`.
   - Emits `HAL_OP_FOREIGN_SURFACE` between native window chrome and `%emit-window-gpu-quads`, allowing `:gpu-ui` overlays (link-hint badges, leader HUD) to composite cleanly on top of any embedded surface.
2. **Layer 2 — Out-of-Process C Daemon (`apps/voyager/c/voyager-wpe`)**
   - Standalone ~84 KiB C11 binary linking only `wpe-webkit-2.0`, `wpe-platform-2.0`, and `wayland-client` (zero GTK, zero `libhal_*`).
   - Speaks length-prefixed **`VYGR` v1** S-expr RPC over `AF_UNIX SOCK_STREAM`.
   - Presents live page pixels either directly over **zero-Wayland `GXBR` v2** (`KMS_B2K_SURFACE_COMMIT_DMABUF` with persistent `memfd` `KMS_B2K_SURFACE_COMMIT_SHM` fallback via `--shm` / `VOYAGER_GXBR_SHM=1`) into `libhal_kms.so`, or over Wayland / Headless.
   - `SIGKILL` of `voyager-wpe` causes zero Generix faults; the host window auto-detaches and can respawn the daemon on demand.
3. **Layer 3 — Native Common Lisp Browser (`apps/voyager/*.lisp`)**
   - All chrome, vertical tab groups, URL/policy rules, history/session persistence, link-hint solver, Spacemacs leader tree, and Generix integrations live in Common Lisp (`generix.voyager`).

## Building `voyager-wpe`

Dependencies:
- **Arch Linux (`x86_64` / `z13-lilac`):** `wpewebkit` (2.54.6+), `pkgconf`, `gst-plugins-base`, `gst-plugins-good`, `gst-plugins-bad`
- **Debian Unstable (`aarch64` / MNT Reform 2):** `libwpewebkit-2.0-dev` (2.54.6+), `pkgconf`, `libwayland-dev`, `libdrm-dev`, `gstreamer1.0-plugins-{base,good,bad}`

```sh
make voyager          # builds apps/voyager/c/voyager-wpe and copies to build/voyager-wpe
```

## Launching in Generix

- Via **Meta-Run** or Front Panel: launch **Voyager** (`open-voyager`).
- From Super-Workbench REPL:
  ```lisp
  (generix.voyager:voyager-open-window)
  ;; Or open a URL directly:
  (generix.voyager:web-open "https://old.reddit.com")
  ```
- CLI / Reform auto-detection: Voyager selects the `:reform` policy automatically when `*minimal-mode*` is true or `*voyager-profile-mode*` is set to `:reform`.

## Keybindings & Spacemacs Leader Tree

Voyager uses **modeless chords** so bare keys pass directly to web apps (Gmail `j/k/c/e`, Reddit, GitHub):

| Binding | Action |
|---|---|
| `Ctrl+L` | Focus address bar / enter URL or search |
| `Ctrl+T` / `Ctrl+W` | New tab / Close active tab |
| `Ctrl+Tab` / `Ctrl+Shift+Tab` | Next / Previous tab |
| `Alt+Left` / `Alt+Right` | Back / Forward |
| `Ctrl+R` | Reload |
| `Ctrl+F` | Find in page |
| `Ctrl+B` | Toggle vertical tab rail |
| `Ctrl+Space` (configurable via `*voyager-leader-key*`) | Open **Spacemacs Which-Key Leader HUD** |

Default leader tree (`*voyager-leader-tree*`):

- `SPC f` — **Follow link** (triggers isolated `"voyager-chrome"` DOM scan → 120 Hz `:gpu-ui` prefix-free home-row badges `A S D F G H J K L`)
- `SPC t n / w / d / a / h / u` — New tab / Close / Detach tab → BSP tile / Absorb detached tile / Hibernate inactive / Reopen closed
- `SPC g n / r / c` — New tab group / Rename group / Collapse or expand group
- `SPC j` — Toggle JavaScript for current host (`enable-javascript-markup` — keeps `"voyager-chrome"` world active)
- `SPC p` — Toggle Desktop / Reform policy profile
- `SPC z` — Toggle `:zen` distraction-free chrome
- `SPC s c / f / p / o` — Clip selection to Object Shelf / Send page to Folio Reader / Fill credentials via `apps/passwords` / Open current URL in Firefox escape hatch
- `SPC r` — Reload active tab

## Persistent Vertical Tab Groups & Reform Diet

- Tab groups (group name, color, collapsed state, tab URLs/titles/pinned flags/profile) persist as human-readable S-exprs to `~/.local/state/generix/voyager/session.sexp`.
- Across reboots, every restored tab comes back **`:hibernated`** (0 MB WebKit RAM) and wakes lazily when selected.
- **Desktop profile:** JS ON + compiled Safari JSON content-blocker (`WebKitUserContentFilterStore`) + `max-live-tabs 12`.
- **Reform (`--minimal`) profile:** JS OFF by default with host allowlist (`mail.google.com`, `*.reddit.com`, `github.com`, `*.watson.lan`), `www.reddit.com → old.reddit.com` rewrite, third-party webfonts blocked, `WEBKIT_CACHE_MODEL_DOCUMENT_VIEWER`, tight `WebKitMemoryPressureSettings`, and `max-live-tabs 2` LRU hibernation (pinned tabs like Gmail are never evicted).

## Verification

```sh
sbcl --non-interactive --load tests/test-voyager.lisp
```
