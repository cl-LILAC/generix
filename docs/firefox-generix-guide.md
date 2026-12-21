# Firefox on Generix (Minimal Single-Bar + Vimium+ + Meta-Run Vomnibar)

Generix ships a **zero-eval bidirectional Firefox bridge** (`apps/firefox-bridge/`) combining:

- **Minimal Vim-modeline tab strip** (`apps/firefox-bridge/firefox-modeline.lisp`): attaches a razor-thin **20 px** single-line Vim-modeline tab bar directly to the bottom of every Firefox window (both SSD and CSD) inside Generix—showing `FF 3/7`, numbered tabs (`1:… 2:…`), pinned/audio/muted/loading cues, clickable/scroll switching, `Super+Right` tab inspection, and live theming across all 10 Generix themes. Toggleable live via `:firefox-tab-bar-mode` (`:modeline`, `:full`, `:hidden`), `firefox-cycle-tab-bar-mode`, or `SPC b t` inside Firefox.
- **Built-in Vimium+ content script** (`extension/content.js`): Generix-themed Shadow DOM link hints, smooth Vim navigation (`g1..g9` jumps straight to numbered tabs), Passthrough mode, and `SPC` leader chords.
- **Generix Meta-Run as Vomnibar** (`lisp/palette.lisp` + `apps/firefox-bridge/firefox-bridge.lisp`): Pressing `o`, `O`, `go`, `T`, or `b` inside Firefox summons Generix's native **Meta-Run** overlay directly—blending open tabs, bookmarks, history, search prefixes (`ddg`, `g`, `k`, `gh`, `cl`, `w`), and direct URLs.
- **Very minimal single-bar chrome** (`chrome/userChrome.css` + `chrome/userChrome-modeline.css` + `userContent.css` + `extension/newtab.html`): hides Firefox's chunky horizontal tab bar by default so Generix's 20 px compositor modeline owns tab display without duplication, keeps one flat ink-ruled bar in `Generix CADR`, and live-tints everything via `browser.theme.update()`.

## Install & Activate

1. Install the Native Messaging host and manifests (writes both `~/.config/mozilla/native-messaging-hosts/` and `~/.mozilla/native-messaging-hosts/`):
   ```bash
   apps/firefox-bridge/install.sh --userchrome
   ```
   *(Pass `--modeline-tabs` / `--tab-mode modeline` if you prefer a 20 px Vim-modeline CSS tab strip inside Firefox itself alongside `:firefox-tab-bar-mode :hidden`, or `--keep-tabs` / `--tab-mode full` to keep Firefox's standard horizontal tab strip.)*
2. Sign and install the permanent unlisted `.xpi` (reads `~/.firefox-addon-creds` automatically):
   ```bash
   apps/firefox-bridge/install.sh --sign
   ```
   Then install the signed `.xpi` from `apps/firefox-bridge/dist/` via `about:addons` → **Install Add-on From File…** (or load `apps/firefox-bridge/extension/manifest.json` temporarily in `about:debugging` while iterating).

## Keybindings (Built-in Vimium+)

### Navigation & Hints
| Keys | Action |
| --- | --- |
| `j` / `k` / `h` / `l` | Scroll down / up / left / right |
| `d` / `u` | Half-page down / up |
| `gg` / `G` / `gi` | Scroll top / bottom / focus first visible input |
| `f` / `F` / `gf` / `yf` | Link hints (current tab / new tab / background tab / yank link URL) |
| `H` / `L` / `r` / `R` | History back / forward / reload / hard reload |
| `J` / `K` (or `gT` / `gt`) | Previous / next tab |
| `g1`..`g9` | Jump directly to 1-based tab number shown in the Vim modeline |
| `x` / `X` | Close current tab / reopen last closed tab |
| `yy` / `yt` | Copy URL / title (syncs to Generix Wayland clipboard) |
| `Esc` | Blur input / cancel hints or prefix |
| `Alt+Z` (or `SPC z`) | Toggle Passthrough mode for keyboard-heavy web apps |
| `?` (or `SPC ?`) | Toggle inline Vimium+ cheat-sheet overlay |

### Meta-Run Vomnibar & Tab Control
| Keys | Action |
| --- | --- |
| `o` / `O` / `go` | Summon Generix Meta-Run to open URL/search (current tab / new tab / edit current URL) |
| `T` / `b` / `SPC SPC` | Summon Generix Meta-Run Web mode (`%`) for open tabs & bookmarks |
| Inside Meta-Run on a tab | `Enter` focus tab (jumps Activity & raises exact window) · `Shift+Enter` detach tab to new window · `Ctrl+Enter` close tab |
| Inside Meta-Run `%` Web | Type any URL (`github.com/cl-LILAC/generix`, `localhost:8712`) or prefix (`g `, `k `, `gh `, `cl `, `w `, default `ddg`) and hit `Enter` |

### `SPC` Leader Chords (with inline which-key pill)
| Keys | Action |
| --- | --- |
| `SPC g w` / `n` / `a` / `i` | Splice to Workbench / Clip Markdown to Notes / Present to Agent Desk / Inspect Tab |
| `SPC g d` / `t` | Open Firefox Browser Desk / Cycle Generix Theme |
| `SPC b t` / `p` / `m` / `c` / `w` / `d` / `u` | Cycle tab bar mode (`:modeline`/`:full`/`:hidden`) / pin / mute / duplicate / detach to new window / close / reopen tab |

### Modeline Tab Bar Mouse & Setting Controls
- **Setting:** `:firefox-tab-bar-mode` — `:modeline` (default, 20 px Vim modeline), `:full` (26 px roomier strip), or `:hidden` (0 px).
- **Command:** `firefox-cycle-tab-bar-mode` (also `SPC b t` in Firefox or the `Tab Bar:` button in Firefox Browser Desk).
- **Mouse on the strip:** Left-click a tab to focus · Middle-click (or active tab `×`) to close · Right-click to toggle pin · `Super+Right` to inspect the live `firefox-tab` object · Scroll wheel to step prev/next tab · Click `FF n/N` for Meta-Run tabs · Click `+` for a new tab.

## Note on Mozilla Privileged Pages
Firefox's security sandbox blocks WebExtension content scripts on `about:config`, `about:addons`, and `addons.mozilla.org`. On those pages, Generix compositor shortcuts (`Super+Space`, `open-firefox-bridge`, and all `firefox-*` commands) still control Firefox directly through the background script. Our custom Generix New Tab page (`newtab.html`) supports full Vimium+ bindings immediately.
