# Save World in Generix

Open **Generix Epoch** from the desktop menu or run `OPEN-EPOCH`. The
four fields across the top identify the running desktop, the next login,
the running OS and the next boot. Choose **Refresh** to reread the local
selection. A trial banner shows the fallback. See [the Epoch guide](EPOCH.md)
for transfers, approval, storage and recovery.

Save World builds a new generation from the saved files of a private working
tree. The next session starts with fresh compositor, client and device state.
Save any documents in other applications before logging out. Home files,
personal settings and plugins remain independent of the generation.

## Try a source change

1. Use **Fork World** as the signed-in desktop user. This creates or resumes a
   writable copy of the running generation. Reopen any original source buffers
   you already had open. The editor protects the installed files.
2. In Workbench's Editor, put the cursor on
   `generix.protocol:format-key-chord` and press **M-.**. The definition in
   `lisp/protocol.lisp` should open. **Docs → OPEN SOURCE** and cross-references
   use the same working tree. Before a fork, they use the installed generation.
3. In the keysym case, immediately above `(#xFF0D "Return")`, insert
   `(#xFFBE "F1")`. Save the file with **Ctrl+S**.
4. Press **Super+Shift+R** or **Reload** in the working copy. Wait for the completion
   message. In the Workbench REPL, evaluate
   `(generix.protocol:format-key-chord 0 #xffbe)` and check for `"F1"`.

The desktop compares the saved source bytes with the installed or last loaded
files and loads changed files in the order captured by ASDF at build time.
ASDF stays frozen. Missing files, redirects and changed system definitions
stop the reload. A file that fails during loading can leave earlier definitions
live. Correct it and retry, or log in again for a clean start. Use a fresh
build and trial for deleted definitions, new dependencies, changed macros,
inline callers or startup-only code. Only Generix and its loaded dependencies
are in the reload order. Changes to OS libraries or service definitions need
a separate build and deployment. Reload leaves running system services alone.

## Include an intentional LIVE definition

1. Submit one `DEFUN` or `DEFMACRO` in the Workbench REPL, or evaluate one
   form in the Editor with **LIVE** selected. For example, try
   `(defun world-answer () 42)` in the REPL.
2. Choose **EPOCH** in Workbench to open the review. Check the package and complete source. Keep secrets
   and session-specific references out of the definition. Review and record
   each definition before submitting another one.
3. Choose **Record** to append the reviewed form to `.lilac/changes.lisp`, or
   **Keep transient** to leave the file unchanged. **Open journal** shows the
   ordered Lisp source. Resolve any unsaved edits or newer versions first.
   **Back to working copy** leaves the decision pending. Use
   **Review LIVE definition…** on that fork to resolve it before saving. Keeping a proposal transient leaves the evaluation live.

Unrecorded evaluations, results, scratch buffers and sandbox jobs are excluded.
The journal runs as trusted user code after the system loads during a new build.
Each entry carries its package. Later definitions take precedence, including
over functions in ordinary source files. Reload leaves the journal alone.
Edit or remove an obsolete override before building. Use ordinary source for
multiple forms, new packages and anything needed while compiling callers.

## Build, try and restore

1. Save modified buffers. In **Epoch → Local** open the working copy and
   choose **Save World**. Check the base and path, then choose **Build saved
   desktop**. Closing either window leaves the session job running.
2. Inspect the child in Epoch. Choose **Try at next login**, review the
   fallback and select **Schedule trial**. After logging out and back in,
   check the running ID and repeat the F1 evaluation. The REPL example
   should also return 42 from `(generix.session::world-answer)`.
3. For a trial running here, **Confirm running trial…** appears once
   the host reports it as running and ready. [Check for other logins](EPOCH.md#compare-two-logins)
   if the host and this session disagree. The normal
   stability check also confirms automatically. To return to the previous
   known-good desktop, select it in **Local** and choose **Return at next
   login**. A returned parent starts with the installed code. The previous
   working tree stays available for editing or an explicit reload.

In a terminal, read `BASE` as the generation you edited. Check it against
the working directory first. Without an explicit base, the host can select
a different login's generation. Inspect the parent of the returned child
before scheduling a trial. [Trace the choice](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/SYSTEM.md#chapter-next-login).

| Operation | Command |
| --- | --- |
| Inspect the current selection | `lilac-ctl world status` |
| Create or resume the fork and print its path | `lilac-ctl world fork --id BASE` |
| Build a child and print its ID | `lilac-ctl world save --base BASE` |
| Inspect the saved generation, including its parent | `lilac-ctl world epoch ID` |
| Select the next trial | `lilac-ctl world trial ID` |
| Keep the running trial | `lilac-ctl world confirm` |
| Restore the previous or named generation | `lilac-ctl world rollback [ID]` |

For source navigation Generix follows
`$XDG_DATA_HOME/lilac/worlds/<running-id>/`, defaulting to
`~/.local/share/lilac/worlds/<running-id>/`. A mismatched base or digest must
be resolved before using that tree.

## Startup Lisp and standalone development

Use `$XDG_CONFIG_HOME/generix/config.lisp` for handwritten startup Lisp.
Settings Studio writes `settings.lisp` beside it. Both files load at
startup and on reload, in that order, followed by trusted external plugins.
The config directory defaults to `~/.config`. Earlier `config.lisp` files stay
in place. Later Studio overrides take precedence.

One settings change can rewrite the generated file, including a readable
lock passphrase. New exports are owner-only. Check permissions on earlier
files and backups before sharing anything. If an older export changes DEV's
layout after you saved on WEB, [check the final layout command](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/DESKTOP.md#chapter-window-policy-layout).

A standalone Generix checkout uses the usual ASDF development reload and
needs no LILAC services. `make test-world` and `make test-world-workbench`
exercise disposable generations, the mock desktop and a private CLI stub.
