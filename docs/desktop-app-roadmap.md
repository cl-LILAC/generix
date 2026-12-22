# Generix desktop app roadmap

**Proposal · 2026-12-21** · [App ideas and design principles](APP_IDEAS.md)

These are [eight ideas worth pursuing](#eight-favorites-and-what-to-try-next).
The order, names and experiments are open for discussion. Each experiment
should leave something useful on the desktop even if the next one takes a while.

## Start with a color you want to keep

Pick a color in Pixel Loupe. Choose **Keep on Shelf**, close the viewer and
copy something else. Open Meta-Run and type part of the color's hex value.
Choose **Inspect Motif Ramp**. The five shades should come from the original
swatch. The clipboard should still contain whatever you copied last.

This tiny experiment answers two questions. Can a useful object outlive its
window? Can you find it again with the launcher you already know?

### Three small changes to try in order

1. **Keep one swatch.** Give a picked [color swatch](../apps/image-studio/presentations.lisp)
   a **Keep on Shelf** action. Store its value in a bounded, session-only
   collection. Keep the chosen color even as the pointer moves. Release the
   source window and image. Offer **Remove** and **Clear**.
2. **Find it in Meta-Run.** Add a cached Shelf source using the existing
   [provider registry](../lisp/protocol.lisp). Show a color chip and hex label.
   Reuse the [presentation menu](../lisp/presentation-menu.lisp) for the
   swatch's existing copy, splice and ramp actions. A result keeps its type
   through selection. Avoid a second command list.
3. **Try a file.** Keep a PNG from [File Browser](../apps/file-browser/file-browser.lisp),
   close the browser, find it by name and reopen it in Image Viewer.
   Move the file away and try again. Offer to locate or forget a missing
   target. Recheck a replaced file before acting on it.

**Stop here for a usability check.** Can someone recall and use both objects
with just the keyboard? Are removed objects gone from the next search?
Does an unrelated clipboard copy stay private? Check the idle allocation
gate with a populated Shelf. Leave automatic capture, disk persistence and
whole-disk indexing for separate decisions.

The [ergonomics proposal](ergonomics-wave-rfc.md) deferred Shelf and
Conductor. Its suggested `Super+V` already changes the [BSP split axis](../lisp/session.lisp).
Keep that shortcut working. Start with Meta-Run and the action menu.

## Eight favorites and what to try next

| Idea | First useful result | Where it could grow |
| --- | --- | --- |
| **Object Shelf** | Keep a swatch and a file across windows. | Named collections, screenshot previews and optional history. Keep secrets out. Choose explicitly what survives logout. |
| **Atlas inside Meta-Run** | Find kept objects in the same search box as commands and files. | Expand in place for previews, source filters and saved searches. Preserve query, selection and keyboard controls when collapsing. Add opt-in content search across Notes, Handbook, definitions and eventually Mail. |
| **File Browser** | Move a file to Trash and restore it without overwriting a new file at the old path. | Preview bulk renames and collisions, show progress and cancellation for long copies, browse archives and network locations. |
| **Paint** | Draw a tiny transparent sprite with a pencil, fill, eraser, undo and a Shelf swatch. Save a PNG and reopen it at exact pixel size. | Selections, indexed palettes, dithering, layers and sprite strips. Share images and swatches with Screenshot Studio and CHROMA Asset Editors. |
| **Desktop Pets** | Give a hand-drawn sprite an idle pose and a wave. Let it perch on a window edge, stay out of the way and go to sleep. | Editable behaviors, multiple poses and reactions to desktop events. Make pause and dismissal easy. |
| **Generix Conductor** | Wire a desktop event through a condition to one visible action. Preview the result, enable the rule and see why it ran. | Branches, delays, reusable subgraphs, inspectable Lisp, execution history and per-rule permissions. |
| **Generix Mail** | Open a local sample mailbox, read a thread, inspect an attachment and save a reply as a draft offline. | Choose account support from real mailbox needs. Add sync, explicit sending, contacts, Calendar invitations, task links and optional search. |
| **Audiovisual synth** | Patch a sound source into an envelope follower and use it to move a glisp shader parameter. | Video synthesis, texture feedback, camera or movie inputs, MIDI, audio synthesis and live projection. Working name **Phosphor**. |

### How Atlas fits inside Meta-Run

Type `fern` to see a kept `fern.png`, a note and a command. If the answer is
obvious, press Enter as usual. Otherwise expand the same panel, narrow the
results to images and compare previews. Collapse it and keep the same query
and highlighted file. Give a file that appears in both Files and Shelf one
row with both source badges.

Start with cached results. Let a background worker prepare content matches
for opted-in sources. Discard late answers to old queries and keep the
highlight on the selected object when more results arrive.

## Three demos that connect the work

### Draw a pet and teach it one trick

Use the Shelf color in Paint. Draw two frames, save them and put the pet on
a window sill. Give Conductor three nodes to connect.

```text
Shelf item added  -->  Is it a color?  -->  Pet waves in that color
```

Test with a file and a swatch. A dry run should show which wire carried
which object and why the file stopped. Turning the rule off should stop
the wave. Start with a small set of allowed actions and prevent a rule
from retriggering itself. A notification can stand in for the pet while
the sprite work is underway. Then try a practical rule with the same three
nodes. When a build finishes on another workspace, offer to open its log.

### Make the mail arrive

Open a sample mailbox in three panes for folders, threads and the selected
message. Navigate by keyboard, search locally, draft a plain-text reply
and reopen the draft after restarting. Then give Conductor a new rule.
On new mail, the pet raises a little envelope. Clicking it opens the thread
in Mail. Pass a thread reference so the pet never needs the message body.
Try a burst of messages and a locked desktop before enabling live delivery.

### Play the picture

**Phosphor** is a name to try alongside **Afterimage** and **Scanline**.
The instrument should make light as playable as sound. Feed it music from
an existing tracker or modular rig. A kick drum opens a bright ring, a
slow oscillator bends it and the previous frame leaves a fading trail.

```text
Audio input --> Envelope follower -> Ring radius  ┐
Slow oscillator -------------------> Warp amount  ├--> glisp shader --> Preview
Shelf swatch ----------------------> Ink color    ┘
```

Start with a repeatable audio clip and one reflected parameter in the
[Shader Playground](../apps/workbench/workbench-shaders.lisp). Try a live
input and feedback after the simple patch feels good. Keep the last
working picture visible through a bad shader edit.

Conductor and Phosphor could share how you connect ports, pan, zoom and
inspect a wire. Let each implement its own timing. A mail event happens
once, audio runs in blocks and video needs a frame clock. Wait for both
prototypes before extracting shared graph widgets.

## How to pace it

Finish the swatch and file experiment first. Then pair **one daily need**
with **one playful demo**. Trash and restore can progress alongside the
sprite. Mail can start locally while Conductor learns its first trick.
Try the sound-to-shader patch whenever the creative tools need a turn.
None of these needs a universal index or graph editor to get started.

## Keep for later

- **Files and media.** Document Viewer for PDF, EPUB and CBZ with annotation
  and Notes clipping. Archive Manager with selective extraction. Video Player
  with subtitles and frame stepping. Sound Recorder with waveform trimming.
  Disk Usage Analyzer with an interactive treemap.
- **Everyday tools.** TextPad using the Workbench editor, Clocks and Timers,
  Character Map, Font Book, and a Notification Center with background jobs.
- **Personal organization.** Contacts, Tasks linked to desktop objects,
  workspace Stickies, Writer with Markdown and PDF export, and a private
  activity timeline for resuming earlier work.
- **Exploration.** Planetarium, Plotter and Logic Lab. Games Box and Virtual
  Aquarium have a separate effort. Keep the Music Box idea on file while
  existing trackers and modular tools cover music composition.
