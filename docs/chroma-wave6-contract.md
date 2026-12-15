# CHROMA Wave 6 Parallel Contract — `HACK` Deck (Disassembly / ROM-Hacking Workflows) & Embedded Workbench Editor

Layout: **Always-Split IDE Deck (`[LAB | MAKE | HACK]`)** — permanent live LCD + Budget HUD on the left; `LAB` (7 hardware debugger tabs), `MAKE` (6 creation tabs), and **`HACK`** (4 ROM-hacking & CHROMA code tabs: `CODE | LIFT | PATCH | DIFF`) on the right.

Every worker owns strictly disjoint NEW files. **No worker** may edit `generix.asd`, `Makefile`, `apps/chroma/package.lisp`, `apps/gbc-studio/package.lisp`, `apps/gbc-studio/studio-ui.lisp`, `lisp/editor.lisp`, or `lisp/syntax-engine.lisp`. Source-only workers: do NOT run `sbcl`/`make`/`switchyard` (Integrator verifies all suites on Switchyard).

---

## Track 1 (`feat/w6-code-editor`) — Embedded Workbench CHROMA Code Editor (`CODE`)
- **Owned files (ONLY):**
  - `apps/chroma/code-editor.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w6-code-editor.lisp` (NEW)
- **Contract:**
  1. `ui-chroma-code-editor` (`generix.ui:ui-vstack` subclass, `:initarg :app` optional, `:initarg :machine` optional, `:initarg :text` optional, `:initarg :name` default `"*chroma*"`):
     - Embeds a real editable `generix.editor:ui-editor-view` (`:read-only-p nil`) via `code-editor-view` / `code-editor-buffer` — reuses Workbench's `editor-core` (Evil Normal/Insert/Visual modes, `/search`, `:w` save, Wayland clipboard yank, CHROMA Lisp syntax highlighting) without reinventing an editor!
     - Top Motif action strip with buttons: `DEMO` / `QUEST` / `LIFT ROM` / `EVAL FORM` / `BUILD & RUN` / `SAVE` / `WORKBENCH` + status strip at the bottom.
     - `code-editor-load-text (ed text &key (name "*chroma*") pathname)`: replaces the embedded buffer text, resets cursor cleanly, invalidates view.
     - `code-editor-load-file (ed path)`: loads a `.lisp` / `.chroma.lisp` file into the embedded buffer (recording `:pathname` so `:w` / `SAVE` writes back!).
     - `code-editor-lift-active-rom (ed &key (stage 2))`: lifts the attached/active machine's ROM via `gbc:lift-rom-to-chroma` (Stage 1 or Stage 2 symbolic) directly into the embedded editor buffer so the user can inspect, annotate, and hack it in CHROMA Lisp!
     - `code-editor-extract-top-level-form (buffer)`: returns the balanced top-level S-expression string enclosing `(generix.editor:buffer-cursor-line buffer)` (skipping comments/strings safely), or `NIL`.
     - `code-editor-eval-form-at-cursor (ed)`: extracts the top-level form at cursor and calls `chroma-workbench-eval-and-patch` against the attached machine (zero-reset live hot-patch for `defpalette`/`deftile`/`defscene`/`defproc`!), returning the result plist and updating status.
     - `code-editor-build-and-run (ed)`: evaluates the full buffer text in `:generix.chroma` (compiles any `defchroma-program` and loads it into the live machine via `chroma-compile-and-load` / `chroma-eval-form`), returning the compiled program or result plist and updating status.
     - Strictly **0 B idle allocation**!
  2. `tests/test-chroma-w6-code-editor.lisp`: standalone `with-checks` suite (loads `:generix/chroma` + conditional load via `find-symbol`) testing buffer creation/load/file-save, `code-editor-extract-top-level-form`, `code-editor-eval-form-at-cursor` live zero-reset palette/tile hot-patch on mock & SameBoy, `code-editor-build-and-run` full CHROMA program compilation onto live machine, `code-editor-lift-active-rom` Stage-2 lifting into the embedded editor, UI render/layout + 0-B idle gate.

---

## Track 2 (`feat/w6-hack-lifter`) — Interactive ROM Disassembler, Bank Heatmap & CHROMA Lifter (`LIFT`)
- **Owned files (ONLY):**
  - `apps/chroma/hack-lifter.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w6-hack-lifter.lisp` (NEW)
- **Contract:**
  1. `chroma-discover-routines (machine &key cdl-flags (max-routines 64))`:
     - Inspects live `machine`'s ROM, `cdl-flags` (or `(gbc:gbc-cdl-snapshot machine)`), interrupt vectors (`$0040..$0060`, `$0100`), and `(gbc:gbc-symbol-table machine)`.
     - Returns a list of routine descriptor plists: `(:name S :address A :bank B :rom-offset OFF :size N :kind K :source-tag TAG :preview-sm83 LIST-OF-STRINGS :preview-chroma LIST-OF-STRINGS)` where `:kind` is `:vector`, `:entry`, `:symbol`, or `:cdl-target`.
  2. `chroma-annotate-symbol (machine address name &key (bank -1) (kind :code))`:
     - Adds or updates a `gbc:gbc-symbol` directly in `machine`'s live `gbc-symbol-table` (creating a fresh table via `gbc:make-symbol-table` if none exists), returning the symbol so subsequent disassemblies and Stage-2 CHROMA lifts immediately use the hacker's custom routine names!
  3. `chroma-verify-lift-roundtrip (machine &key (stage 2) cdl-flags program-name)`:
     - Lifts the active ROM via `gbc:lift-rom-to-chroma` (`:stage stage`, `:symbol-table (gbc:gbc-symbol-table machine)`), evaluates & assembles the lifted `defchroma-program` in memory (restoring `*active-chroma-program*` / `*current-program*` cleanly!), and compares byte-for-byte `EQUALP` against the live ROM octets.
     - Returns plist `(:equal-p BOOL :rom-bytes N :diff-count D :first-diff-offset OFF :stage stage :source SRC)`.
  4. `ui-chroma-hack-lifter` (`generix.ui:ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Renders per-bank CDL coverage heatmap (`Code` emerald, `Data` amber, `Unknown` slate), clickable controls (`CDL ON/OFF`, `RESET`, `LIFT S1`, `LIFT S2`, `SEND->CODE`, `VERIFY 1:1`), discovered routine list (click to select), and side-by-side SM83 disassembly + lifted CHROMA Layer 1 Lisp preview!
     - Clicking `SEND->CODE` calls `gbc:gbc-studio-send-to-code` (when `app` is attached and fboundp) to pipe the lifted CHROMA source straight into the `HACK -> CODE` embedded editor!
     - Strictly **0 B idle allocation**!
  5. `tests/test-chroma-w6-hack-lifter.lisp`: standalone `with-checks` suite testing `chroma-discover-routines`, `chroma-annotate-symbol` feeding straight into Stage-2 lifted source, `chroma-verify-lift-roundtrip` proving bit-for-bit `EQUALP` on `chroma-demo` & `chroma-quest` (mock & SameBoy), `ui-chroma-hack-lifter` render/clicks + `SEND->CODE` callback + 0-B idle gate.

---

## Track 3 (`feat/w6-rom-patcher`) — Live SM83/Hex ROM Patcher & Standard IPS Codec (`PATCH`)
- **Owned files (ONLY):**
  - `apps/chroma/rom-patcher.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w6-rom-patcher.lisp` (NEW)
- **Contract:**
  1. `chroma-assemble-patch-spec (spec &key (org #x0100))`:
     - Assembles EITHER hex byte string (`"00 00 3E 63"`, `"$AF,$EA,$00,$C0"`) OR CHROMA SM83 Lisp instruction string/list (`"(nop) (ld :a 99) (ret)"` or `'((nop) (ld :a #x63) (ret))`) using CHROMA's real SM83 assembler into a `(simple-array (unsigned-byte 8) (*))` octet vector!
  2. `chroma-patch-ledger` + `make-chroma-patch-ledger (&key (rom-name ""))` + `patch-ledger-entries (ledger)`:
     - Tracks revertible patches as plists `(:id N :label S :address A :bank B :rom-offset OFF :region R :original-bytes U8 :patched-bytes U8 :enabled-p T :asm-text S)`.
  3. `chroma-apply-rom-patch (ledger machine address spec &key label (bank -1))`:
     - Computes ROM offset (`< #x4000` -> `address`; `#x4000..#x7FFF` -> `(+ (* (max 1 bank) #x4000) (- address #x4000))`; `>= #x8000` -> `:bus` live write).
     - Reads & saves `original-bytes`, writes `patched-bytes` directly to live `machine` (`:rom` region for `< #x8000`, `:bus` for `>= #x8000`), appends entry to `ledger`, and returns the entry plist.
  4. `chroma-toggle-rom-patch (ledger machine patch-id)` & `chroma-revert-all-patches (ledger machine)`:
     - Cleanly restores original bytes on disable/revert and re-applies patched bytes on enable!
  5. Standard IPS Codec:
     - `encode-ips-patch (entries)`: encodes enabled `:rom` patch entries into a standard IPS `(simple-array (unsigned-byte 8) (*))` (`"PATCH"` + 3-byte BE offset + 2-byte BE len + payload + `"EOF"`, safely backing up offset `#x454F46` by 1 byte if ever hit!).
     - `decode-ips-patch (octets)`: parses standard IPS (both normal records and RLE records!) into `((:offset OFF :bytes U8) ...)`.
     - `write-ips-patch-file (ledger output-path)`: writes `.ips` file to disk and returns `(values path byte-count)`.
  6. `export-patch-ledger-chroma (ledger)`: emits clean, readable CHROMA Lisp code applying every enabled patch in `ledger`.
  7. `ui-chroma-rom-patcher` (`generix.ui:ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Interactive Motif patch workbench with quick-hack preset buttons (`NOP 1B`, `NOP 3B`, `RET`, `LD A,$63`, `REVERT ALL`, `EXPORT IPS`, `SEND->CODE`), live target address display (tracks current PC or user-set address), and clickable patch ledger rows (click row to toggle on/off live!) — **0 B idle**!
  8. `tests/test-chroma-w6-rom-patcher.lisp`: standalone `with-checks` suite testing `chroma-assemble-patch-spec` (hex & CHROMA SM83 Lisp), `chroma-apply-rom-patch` + `chroma-toggle-rom-patch` + `chroma-revert-all-patches` on mock & SameBoy, IPS encode/decode round-trip (including RLE & `#x454F46` edge case) + `write-ips-patch-file`, `export-patch-ledger-chroma`, `ui-chroma-rom-patcher` render/clicks + 0-B idle gate.

---

## Track 4 (`feat/w6-lockstep-diff`) — Lockstep ROM Diff Workbench (`DIFF`) & 2 ROM-Hacking MCP Tools (40 Total)
- **Owned files (ONLY):**
  - `apps/chroma/lockstep-view.lisp` (NEW, `in-package #:generix.chroma`)
  - `tests/test-chroma-w6-lockstep-diff.lisp` (NEW)
- **Contract:**
  1. `chroma-diff-rom-vs-source (machine chroma-source &key (frames 30) input-schedule (model nil))`:
     - Dumps `machine`'s current ROM to a temp `.gbc`, compiles `chroma-source` into a second temp `.gbc` (without clobbering `*active-chroma-program*`!), runs `gbc:gbc-lockstep-diff` across `frames` frames (cleaning up temp files in `unwind-protect`), and returns the full diff plist!
  2. `ui-chroma-lockstep-view` (`generix.ui:ui-node` subclass, `:initarg :app` optional, `:initarg :machine` optional):
     - Buttons: frame presets (`30F`, `60F`, `120F`, `240F`), `SNAP BASE` (captures current ROM bytes as baseline A), `RUN DIFF` (compares baseline A vs live current ROM B via `gbc:gbc-lockstep-diff`), `DIFF LIFTED` (lifts active ROM at Stage 2, re-assembles, and lockstep-diffs against original!).
     - Displays color-coded verdict badge (`IDENTICAL` emerald / `DIVERGED @ F<N>` crimson / `IDLE` slate), framebuffer hash A vs B, ROM byte diff count, CPU register diff summary, and WRAM diff list — **0 B idle**!
  3. 2 New ROM-Hacking MCP Tools (`register-chroma-hack-mcp-tools` / `unregister-chroma-hack-mcp-tools`, auto-registered when `gbc:register-gbc-mcp-tool` is fboundp -> **40 total MCP tools**!):
     - **`chroma_patch_rom`**: args `address` (int or hex/symbol string), `patch` (hex bytes or CHROMA SM83 Lisp), optional `bank`, `label`, `revert_all` (bool), `export_ips_path` (string); delegates to `chroma-apply-rom-patch` / `chroma-revert-all-patches` / `write-ips-patch-file` on a per-machine ledger!
     - **`chroma_verify_lift`**: args optional `stage` (`1` or `2`, default `2`), `lockstep_frames` (int, default `0`; if `> 0`, also runs `chroma-diff-rom-vs-source`!), `include_source` (bool, default `false`); delegates to `chroma-verify-lift-roundtrip` and returns `equal`, `rom_bytes`, `diff_count`, `stage`, plus optional lockstep verification fields!
  4. `tests/test-chroma-w6-lockstep-diff.lisp`: standalone `with-checks` suite testing `chroma-diff-rom-vs-source` (identical & intentionally patched ROM diverging), `ui-chroma-lockstep-view` (`SNAP BASE` -> patch -> `RUN DIFF` detecting divergence, `DIFF LIFTED` proving `IDENTICAL`), `chroma_patch_rom` & `chroma_verify_lift` MCP tools (total tool count = 40!), and 0-B idle gate.
