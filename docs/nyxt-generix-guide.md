# Nyxt on Generix

**Open a page.** Focus Nyxt and press **Ctrl+L**. Replace the prefilled address with `https://example.org/`. When its suggestion appears, press **Return**. The status bar displays the current location. Nyxt edits the address in a separate **Open URL** prompt.

## Set up Emacs keys and the bridge

Press **Super+p**, run `open-nyxt-bridge` and choose **Copy config**. This works offline and copies the current Generix colors too. Review the text and merge it into `~/.config/nyxt/config.lisp` yourself. The desk never writes that file.

**Only enable remote execution on a private Unix socket.** Any process able to connect can run Lisp as your user. For Emacs keys alone, omit the browser form. The Generix Listener command `(generix.nyxt-bridge:nyxt-generate-generix-config nil)` returns the themed snippet. Pass `:no-theme` to keep Nyxt's startup colors as shown below.

```lisp
(in-package #:nyxt-user)

(define-configuration (buffer web-buffer prompt-buffer)
  ((default-modes (adjoin 'nyxt/mode/emacs:emacs-mode %slot-value%))))

(define-configuration browser
  ((remote-execution-p t)))
```

Both [Nyxt 3](https://github.com/atlas-engineer/nyxt/blob/3.12.0/source/mode/emacs.lisp) and [Nyxt 4](https://github.com/atlas-engineer/nyxt/blob/4.0.0/source/mode/emacs.lisp) use this mode class. It selects `keyscheme:emacs`. Keep the other default modes, including the prompt's own bindings. Remove any competing Vi or CUA mode from your custom startup rules.

Quit all Nyxt instances and start a fresh one in the same user session. To make the [Nyxt socket](https://github.com/atlas-engineer/nyxt/blob/4.0.0/source/start.lisp) match the bridge explicitly, run

```sh
nyxt --socket "$XDG_RUNTIME_DIR/nyxt/nyxt.socket"
```

Click **Refresh** in the desk. If it stays offline, check Nyxt's startup errors and socket path. For a custom path, set `generix.nyxt-bridge:*nyxt-socket-path*` to that absolute path in Generix. A sandboxed browser also needs access to the private reply socket in the same runtime directory.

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
