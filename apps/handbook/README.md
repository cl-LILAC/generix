# Handbook

Choose **Applications → Handbook**, type `>open-handbook` in Meta-Run, or select **Workbench → Docs → Handbook**. Each host remembers its own place while open. Reopening the standalone reader follows it to its Activity.

## Try a question

1. Press **Ctrl+F**, type `Super+Space` and choose **Keys**. Search matches the current global map and the published defaults. Select a command to compare them. **Find in Settings** shows its rows without changing a binding. Watch the argument on each row.
2. Choose **Find** to search all volumes and the published declarations as well. If a term like `open` matches many declarations, use **Show all** for the full list. Follow a result into a chapter. **User**, **Lisp hacker** and **System designer** show progressively more of the same explanation. A link can reveal a deeper section. **Alt+Left** and **Alt+Right** return to previous locations.
3. Select an underlined command to inspect its live object or visit its definition in Editor. In Inspector, **Find in Handbook** looks up a command, app, setting or protocol. A definition missing from the index falls back to a text search. File links that only have an edition line number can move with later edits.
4. Choose **Index → Settings → ui-font-mode** to see the type and default from the book, inspect the live descriptor and open one of the linked chapters at its first citation. Selecting **Read in context** links can reveal a deeper layer. **Index** lists published names. **Keys** also finds custom entries from this session.
5. Open **All volumes** above the chapter list. Choose **Read by question** to follow a problem across volumes in editions with a reading guide. You can also pick a volume to browse its chapters. Your current article stays put until you select one. Use **Contents** to reveal the list on a narrow tile. **Quick guides** keeps the built-in reference handy.
6. Click a figure to see it in Image Viewer. **Copy example** copies the original text, including line breaks. Review examples before running them.

You can also start in **Workbench → Docs → Examiner**. Select **Commands**, filter for `open-workbench-docs` and click the row. **HANDBOOK** beside **OPEN SOURCE** takes this descriptor to the book in the same Workbench. Follow **Read in context** to see how the command chooses a pane. Filtering out the row clears both buttons. The two buttons can have different answers when a registration has changed since publication.

The edition stays local. **Reload** rereads it and the keymap. A failed reload keeps the previous book open. A successful reload starts a fresh navigation history and keeps the current chapter, search, shortcut or index entry when available. **Needs review** means an author’s preview has changed since verification or the chapter has no recorded check. Even a reviewed edition can differ from the running image. Quick guides and the live key list work without a book.

## Supply the edition

A source checkout looks for [generix-handbook](https://github.com/cl-LILAC/generix-handbook) beside `generix`. The published `examples/handbook.json` and `examples/figures/*.png` are ready to read. Set `GENERIX_HANDBOOK_DIR` to select another Handbook checkout or a directory containing `handbook.json` and `figures/`.

To include the book in a LILAC desktop generation, run this in Generix before assembling the desktop tree.

```sh
make stage-handbook HANDBOOK_DIR=../generix-handbook
```

This stages the data in the ignored `handbook/edition/` directory. The desktop builder already includes that tree. A packaged reader uses its own generation, so switching the current generation cannot move an open book to a different source tree.

## Lisp entry points

```lisp
(generix.handbook:open-handbook "bindings#move")
(generix.handbook:open-handbook "setting:ui-font-mode")
(generix.handbook:open-handbook "cmd:snap-window")
(generix.handbook:open-handbook (generix.protocol:find-setting :window-gap))
(generix.handbook:open-handbook (generix.hacker-news:make-hn-story :id 5))
(generix.workbench:open-workbench-handbook "studio-anatomy")
(generix.workbench:open-workbench-handbook :quickstart)
(generix.handbook:handbook-path)
```

`generix/handbook` installs the reader in the aggregate desktop. A core-only image keeps the six Workbench quick guides. Both reader hosts use the same retained UI. The session owns the reveal operation. The data reader accepts JSON and PNGs, never evaluates markup or examples, and resolves registered commands, protocols, applications and settings against the running image. An edition can omit the optional `catalog` array. In that case **Index** stays hidden. The `kind:name` form supports package qualification, and `mcp:server/tool` disambiguates tool names. Passing a presented object such as the story above looks up its presentation type without copying its label into the query. The book repository owns the prose, examples, figures and pinned source evidence.

`make test-handbook` exercises a small local fixture in headless wlroots. When the published book is available it also lays out every chapter, verifies links and captures both hosts under `build/handbook-*.png`.
