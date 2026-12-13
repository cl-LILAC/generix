# Nyxt on Generix

**Open a page.** Focus Nyxt and press **Ctrl+L**. Replace the prefilled address with `https://example.org/`. When its suggestion appears, press **Return**. The status bar displays the current location. Nyxt edits the address in a separate **Open URL** prompt.

## Set up Emacs keys and the bridge

Open **Super+p → open-nyxt-bridge**. In the offline Browser Desk press **G** or click **[G] Install**. This writes `~/.config/nyxt/generix.lisp` and appends one load form to `~/.config/nyxt/config.lisp` (under `XDG_CONFIG_HOME` if set). Restart Nyxt, then click **Refresh**. The install key works while the offline desk has button focus, so typing in the filter is safe. For manual installation, **Copy config** copies the generated Lisp. The Listener command `(generix.nyxt-bridge:nyxt-generate-generix-config :no-theme)` keeps the browser's existing colors.

The config enables Emacs bindings and starts a private SBCL Unix stream server. Each request and its reply travel over one connection at `$XDG_RUNTIME_DIR/generix/nyxt-bridge.sock`. A process with access to this socket can evaluate Lisp as your user. Keep its directory private. Nyxt's ordinary URL-opening socket and its remote execution setting are independent.

For a custom location, set `GENERIX_NYXT_SOCKET` to an absolute path in a private directory in **both** processes. Generix also accepts `*nyxt-socket-path*` or `*nyxt-endpoint*`. A sandboxed Nyxt needs access to the shared directory. If the desk stays offline, check Nyxt's startup warnings and refresh after the socket appears. Opening the desktop palette only reads previously fetched buffers and bookmarks.

## Keys that matter

`C-` means Ctrl, `M-` means Alt. Release Ctrl before the second letter of `C-x b` or `C-x k`.

| Where | Keys | Effect |
| --- | --- | --- |
| Page | `C-l` | Run `set-url` in the current buffer. |
| Page | `C-x b` / `C-x k` | Choose a buffer to switch to / delete. |
| Page | `M-x` | Run a Nyxt command. See the Generix conflict below. |
| Prompt | `C-n` / `C-p` | Highlight the next / previous suggestion. |
| Prompt | Tab | Insert the highlighted suggestion into the input for editing. |
| Prompt | Return / keypad Enter | Run the default action on marked rows, or the highlighted row if none are marked. |
| Prompt | Alt+Return | Choose what Return does. For a URL, choose the load action. |
| Prompt | `C-j` | Run the source's current-suggestion action if enabled. The prompt stays open. |
| Prompt | `C-g` | Cancel the prompt. |

**If Return appears to do nothing**, wait for the desired row to highlight and try again. Both [3.x](https://github.com/atlas-engineer/nyxt/blob/3.12.0/source/mode/prompt-buffer.lisp) and [4.x](https://github.com/atlas-engineer/nyxt/blob/4.0.0/source/mode/prompt-buffer.lisp) bind it to `run-action-on-return`. [Prompter](https://github.com/atlas-engineer/prompter/blob/fb0302dd94c5be20674e07038419e27eac79f406/prompter.lisp#L449) needs a suggestion or marks to run the action. If a highlighted URL only opens by mouse, check focus below.

**If Alt+x opens Generix**, both programs use that chord. To leave it to Nyxt for this session, press **Super+l** and evaluate `(generix.protocol:unbind-key :global-wm #x08 #x78)` in the Generix Listener. Keep using **Super+p** for the desktop palette.

## Use the desk

- **Super+p** fuzzy-searches cached Nyxt buffers and bookmarks. Pick a buffer to focus it or a bookmark to open it. Reopen the palette after the first refresh.
- **Sync theme** pushes the current colors. Generix's `switch-theme` also pushes changes while connected.
- Select a buffer and click **Splice to Workbench**. Super-Workbench opens a new buffer with a quoted title, URL and excerpt. **Super+e** returns to the Workbench.

## Isolate a focus problem on Bazzite

1. Click the page and try `C-h b` to inspect bindings. In a prompt use `C-h m`. Check for passthrough mode, which sends keys to the page. Compare physical Ctrl with Caps Lock mapped by `ctrl:nocaps` on the same keyboard.
2. For XWayland, focus an `xev -event keyboard` window and compare the modifier state on **L** and the keysym on **Return**. If the failures follow hover or resizing, watch `xprop -root -spy _NET_ACTIVE_WINDOW` while reproducing. A tooltip should never become active.
3. With Nyxt closed, try `GDK_BACKEND=wayland nyxt` on a GTK build with Wayland support. Compare the same URL and hover target. This bypasses XWayland for that launch.

<details>
<summary>Compositor checks for F1 (audited at bbe75cf)</summary>

- **Keys.** In `c/hal_wlroots.c:1811–1956`, XKB applies the seat options per device. [wlroots](https://gitlab.freedesktop.org/wlroots/wlroots/-/blob/0.20.0/types/wlr_keyboard.c#L100) emits the key before updating that key's modifiers. The HAL queues a WM event and separately forwards raw keycodes to the focused client outside grabs and reserved chords. The WM combines modifiers across keyboards, but the seat sends the emitting keyboard's state. Check split-device Ctrl separately. `lisp/session.lisp:1250–1321,2261–2322` binds Alt+x globally and leaves Ctrl+L, Ctrl+X and bare Return alone.
- **GTK.** Both versions translate GDK's Control mask. [Nyxt 3](https://github.com/atlas-engineer/nyxt/blob/3.12.0/source/renderer/gtk.lisp#L721) dispatches from the window to the current prompt or active buffer. [Nyxt 4](https://github.com/atlas-engineer/nyxt/blob/4.0.0/source/renderer/gtk.lisp#L503) dispatches from the receiving web view. Check which view owns focus when the prompt opens.
- **Focus.** Click, sloppy hover and activation requests reach `%sync-focus-to-backend` in `lisp/session.lisp:283`. The focus handler at `c/hal_wlroots.c:2217` activates X and sends keyboard enter. Independently, `lisp/tier1.lisp:635–692` sets the active bit on every layout configure. The HAL at `c/hal_wlroots.c:2213` then [activates X](https://gitlab.freedesktop.org/wlroots/wlroots/-/blob/0.20.0/xwayland/xwm.c#L474) without moving seat focus. Resize with two X clients and verify that only the focused client stays active.
- **X11.** Clearing seat focus leaves X activation unchanged in the HAL. Scene raises at line 623 have no corresponding X restack. [wlroots handles input hints](https://gitlab.freedesktop.org/wlroots/wlroots/-/blob/0.20.0/xwayland/xwm.c#L387), but the HAL never checks the ICCCM input model before selecting a target. Compare `WM_HINTS` and `WM_TAKE_FOCUS` for Nyxt and the popup.
- **Hover.** Check the hover XID with `xwininfo -id ID` and `xprop -id ID _NET_WM_WINDOW_TYPE WM_HINTS WM_PROTOCOLS`. At `c/hal_wlroots.c:1513–1554,1597–1613` only `override_redirect` selects the popup layer. A tooltip lacking that flag follows the managed toplevel path. Conversely, pointer hit-testing at line 2011 searches only the window layer. Verify tooltips stay out of the task list and interactive popup menus receive pointer input.

</details>
