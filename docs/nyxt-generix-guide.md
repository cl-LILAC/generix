# Nyxt on Generix (Evil + SPC Leader + Doom Modeline Preset)

Generix ships a **first-class Nyxt 5 preset** (`apps/nyxt-bridge/nyxt-preset.lisp`) that replaces Nyxt's default bindings and chrome with a **Hybrid Evil + qutebrowser + Doom `SPC` leader** experience, a **two-tier Doom modeline + compact mono tab strip** synced to Generix's active theme, and a **bidirectional bridge** that keeps **Meta-Run** live with your open Nyxt tabs.

## Install & Activate

1. Open **Super+Space** (Meta-Run) → `open-nyxt-bridge`.
2. In the Browser Desk press **`[G] Install`** (or copy with **Copy config**). This atomically writes `~/.config/nyxt/generix.lisp` and ensures `~/.config/nyxt/config.lisp` loads it.
3. Restart Nyxt. Generix's interactive session automatically listens on `$XDG_RUNTIME_DIR/generix/nyxt-events.sock` for live tab pushes and `SPC g ...` commands, while Nyxt listens on `$XDG_RUNTIME_DIR/generix/nyxt-bridge.sock` for outbound Generix actions.

> **Tip:** If you previously toggled Emacs mode in Nyxt's GUI settings (`~/.config/nyxt/auto-config.5.lisp`), the preset defensively strips `emacs-mode` from web/prompt buffers and enforces `vi-normal-mode` + `generix-evil-mode` on pages and `vi-insert-mode` + `generix-prompt-mode` in prompts.

## Live Meta-Run Tab Surfacing & Jump-to-Tab

- Whenever you open, switch, load, or close a tab in Nyxt, Nyxt debounces (150 ms) and pushes a snapshot to Generix's passive event socket — **no Browser Desk required, zero polling, 0 B idle allocation**.
- Press **Super+Space** (or `%` in Meta-Run) and type any tab title or URL fragment. Selecting a Nyxt tab or bookmark switches to Nyxt's Activity (including `:WEB` `:TABBED`), raises and focuses Nyxt, and activates that exact tab.

## Keys That Matter

### Normal Mode (qutebrowser + Evil)

| Keys | Action |
| --- | --- |
| `j` / `k` / `h` / `l` | Scroll down / up / left / right |
| `d` / `u` (or `C-d` / `C-u`) | Half-page down / up |
| `gg` / `G` | Scroll to top / bottom |
| `H` / `L` / `r` | History back / forward / reload |
| `f` / `F` / `gf` | Link hints (current / new focused tab / background tab) |
| `/` / `n` / `N` | Search page / next match / previous match |
| `o` / `O` / `go` | Open URL or search (current / new tab / edit URL) |
| `J` / `K` (or `gT` / `gt`) | Previous / next tab |
| `x` / `X` | Close current tab / reopen closed tab |
| `yy` / `yt` / `p` / `P` | Copy URL / copy title; open clipboard URL (current / new tab) |
| `i` / `Esc` / `C-z` | Insert mode / blur & return to Normal / toggle Passthrough |

### `SPC` Leader Menu (with live inline which-key in the modeline)

| Keys | Action |
| --- | --- |
| `SPC SPC` | Nyxt `execute-command` (no `Alt+x` collision with Generix) |
| `SPC ?` / `SPC h k` | Open the styled in-browser Generix Evil Cheat-Sheet |
| `SPC z` | Toggle Passthrough mode for keyboard-heavy web apps |
| `SPC b b` / `d` / `n` / `p` / `u` / `r` | Buffer switch / kill / next / prev / reopen / reload |
| `SPC f f` / `F` / `b` / `B` / `h` | Open URL / new tab / bookmarks / add bookmark / history |
| `SPC g w` | Splice page (or highlighted selection) → Generix Workbench |
| `SPC g n` | Clip page/selection as Markdown → Generix Notes + clipboard |
| `SPC g a` | Present current page → Generix Agent Desk |
| `SPC g d` | Open/focus Generix Browser Desk |
| `SPC g i` | Inspect current Nyxt buffer → Generix Object Inspector |
| `SPC g t` | Cycle Generix desktop theme & repaint Nyxt chrome live |
| `SPC g s` | Force sync live tabs → Generix Meta-Run |

### Prompt Buffer (Always Insert Mode)

| Keys | Action |
| --- | --- |
| `C-n` / `C-p` or `Down` / `Up` | Next / previous suggestion |
| `C-j` / `C-k` | Next / previous source |
| `Tab` | Insert highlighted suggestion into input |
| `Return` / `Alt+Return` | Run default action / choose action |
| `Esc` / `C-g` | Cancel prompt immediately (never traps you in prompt Vi-Normal) |

### Search Engine Prefixes (in `o` / `O`)

- **Default:** DuckDuckGo (`ddg`)
- **Prefixes:** `g` (Google), `k` (Kagi), `w` (Wikipedia), `gh` (GitHub), `cl` (Common Lisp CLHS/Quickdocs)

## HiDPI Display Scaling (Crisp Nyxt via `:xwayland-scaling :native`)

Nyxt 5.2.0's embedded CEF layer runs over XWayland (not Ozone Wayland). On HiDPI / fractionally scaled outputs (such as `1.5x` or `2x`), Generix defaults to `:xwayland-scaling :scaled` so legacy DPI-unaware X11 apps remain at normal size. To render Nyxt and other DPI-aware XWayland apps at crisp 1:1 physical pixels:

1. Open **Super+,** (Settings Studio) → **Live Settings** → set **`:xwayland-scaling`** to **`:native`** (or evaluate `(setf (setting-value :xwayland-scaling) :native)` in the Listener).
2. Generix immediately configures XWayland in physical pixels, downscales XWayland buffers 1:1 onto logical layout geometry without upscale blur, scales XWayland pointer coordinates to match, merges `Xft.dpi` into `RESOURCE_MANAGER`, and exports `GENERIX_NYXT_SCALE=<scale>` to launched apps/terminals.
3. Restart Nyxt (from Meta-Run or a newly spawned terminal) so CEF picks up `--force-device-scale-factor=<scale>`. Switch `:xwayland-scaling` back to `:scaled` at any time if a legacy X11 app renders too small.

## Socket Paths & Security

- Outbound Generix → Nyxt eval: `$XDG_RUNTIME_DIR/generix/nyxt-bridge.sock` (override: `GENERIX_NYXT_SOCKET`), `#o600` in `#o700` dir.
- Inbound Nyxt → Generix events use `$XDG_RUNTIME_DIR/generix/nyxt-events.sock`. Override this with `GENERIX_NYXT_EVENTS_SOCKET`. The desktop creates a private socket (`0600`) and leaves the permissions of an existing parent directory alone. Choose a private directory. With two sessions, give each browser and its desktop a matching pair of distinct paths before launch. A second desktop cannot take over the first desktop's listener.
- [`decode-event`](../apps/nyxt-bridge/nyxt-bridge.lisp) validates incoming data without evaluating code. It accepts `snapshot`, `splice-workbench`, `splice-notes`, `present-agent`, `inspect-buffer`, `set-clipboard`, `open-desk` and `cycle-theme`.
