# Firefox on Generix (Meta-Run Tab Surfacing + Live Theme Sync)

Generix ships a **zero-eval bidirectional Firefox bridge** (`apps/firefox-bridge/`) that surfaces all live Firefox tabs and bookmarks inside **Meta-Run** (`Super+Space` / `%`), focuses and raises the exact Firefox window across Generix Activities, pushes Generix's active theme palette directly to Firefox via `browser.theme.update()`, and splices pages/selections into Workbench, Notes, Agent Desk, and the Object Inspector.

## Architecture

- **WebExtension (`apps/firefox-bridge/extension/`):** Persistent MV2 background script that listens to `browser.tabs.*`, `browser.windows.*`, and `browser.bookmarks.*`, pushes debounced (120 ms) snapshots over Native Messaging, executes tab focus/open/close/splice requests, and applies live theme updates.
- **Native Messaging Host (`apps/firefox-bridge/host/generix-firefox-host.py`):** Zero-dependency Python 3 bridge translating Firefox's length-prefixed JSON frames to and from Generix's strict pure-data S-expression Unix sockets (zero Lisp `eval` on either side).
- **Generix Subsystem (`apps/firefox-bridge/firefox-bridge.lisp`):** Passive event listener (`$XDG_RUNTIME_DIR/generix/firefox-events.sock`) and non-blocking command client (`$XDG_RUNTIME_DIR/generix/firefox-bridge.sock`) with **0 B steady-state idle allocation**.

## Install & Activate

1. Install the Native Messaging host and manifests (writes both `~/.config/mozilla/native-messaging-hosts/` for Firefox 147+ XDG and `~/.mozilla/native-messaging-hosts/`):
   ```bash
   apps/firefox-bridge/install.sh
   ```
2. Optional: install the flat ink-ruled Chroma Lithograph `userChrome.css` preset (backs up any existing file and enables `toolkit.legacyUserProfileCustomizations.stylesheets`):
   ```bash
   apps/firefox-bridge/install.sh --userchrome
   ```
3. Load the WebExtension in Firefox:
   - **Immediate test on standard Arch Firefox:** open `about:debugging#/runtime/this-firefox` → **Load Temporary Add-on…** → select `apps/firefox-bridge/extension/manifest.json`.
   - **Permanent install on standard Firefox:** generate an unlisted self-distributed `.xpi` using your free Mozilla AMO API credentials:
     ```bash
     AMO_JWT_ISSUER=... AMO_JWT_SECRET=... apps/firefox-bridge/install.sh --sign
     ```
     Then drag the signed `.xpi` from `apps/firefox-bridge/dist/` onto `about:addons` (or install via Firefox Developer Edition / LibreWolf with `xpinstall.signatures.required = false` after `install.sh --package-xpi`).

## Using It in Generix

- **Surface & jump to any tab in Meta-Run:** Press `Super+Space` (or type `%` for the **Web** filter) and match any Firefox tab title or URL. Selecting a tab tells Firefox to activate it and focus its window, while Generix switches to the matching Activity and raises that exact Firefox window (even when multiple Firefox windows are open).
- **Firefox Browser Desk:** Open via Meta-Run → `open-firefox-bridge` to filter Tabs / Bookmarks / History, preview excerpts and theme swatches, focus/close tabs, open URLs, or splice to Workbench.
- **Live Theme Sync:** Switching themes in Generix (Settings Studio or `switch-theme`) automatically repaints Firefox's frame, tab bar, toolbar, address bar, popups, and sidebar to match all 8 Generix themes.
- **Firefox → Generix Shortcuts** (also available from the toolbar popup):
  - `Alt+Shift+W` — Splice active page or highlighted selection → **Generix Workbench**
  - `Alt+Shift+N` — Clip active page or selection as Markdown → **Generix Notes + clipboard**
  - `Alt+Shift+A` — Present active page → **Generix Agent Desk**
  - `Alt+Shift+I` — Inspect active tab → **Generix Object Inspector**

## Socket Paths & Security

- Outbound Generix → Firefox commands: `$XDG_RUNTIME_DIR/generix/firefox-bridge.sock` (`0600` in `0700` dir, override: `GENERIX_FIREFOX_SOCKET`).
- Inbound Firefox → Generix events: `$XDG_RUNTIME_DIR/generix/firefox-events.sock` (`0600` in `0700` dir, override: `GENERIX_FIREFOX_EVENTS_SOCKET`).
- Both directions accept only strict, bounded, pure-data allowlisted S-expressions (`*read-eval* nil`); no arbitrary code execution is exposed on either socket.
