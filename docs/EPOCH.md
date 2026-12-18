# Generix Epoch

Open **Generix Epoch** from the desktop menu or invoke `OPEN-EPOCH`. Start
with the four selections across the top. **Running desktop** and **Running
OS** describe the current session. **Next login** is per account and **Next
boot** affects everyone. Selecting an object opens its inspector. Changing a
selection requires a separate review. Closing the window leaves a job or
trial running.

| Key | View | Use it for |
| --- | --- | --- |
| 1 | Epoch map | Follow a parent, working copy, saved child or recorded OS base. |
| 2 | Local | Inspect installed desktops, forks and service slots. Verify files, compare, save, try or return. |
| 3 | Herbarium | Check a signed channel, ABI, size and digest before installing a personal desktop. |
| 4 | OS & Btrfs | Distinguish a sealed restore point from a writable boot clone. Inspect separate mounts. |
| 5 | Transfer | Publish a desktop or exchange a private, encrypted system replica. |
| 6 | Activity | Read the latest outcome and recent session events. |

Press **R** to refresh, **?** for the guide and **Esc** to dismiss a review.
When a field has focus, type normally and press **Esc** to leave it. **Tab**
and **Enter** navigate and activate controls. Scroll the browser and inspector
independently on small screens.

## Compare two logins

On a packaged desktop, **Running desktop** identifies the image in this
session. A second line such as **Host reports gen-010** can refer to another
login under the same account. Compare the number at the top with
`(generix.world:generation-id)` in this window's Listener. On a source
checkout there is no local generation ID. A host report then describes the
host's lookup.

Under **Local**, select the working copy for this session to find
**Reload** and **LIVE DEFINITIONS**. A different base can still be built.
Check the parent and directory in the **Save World** review. A new child
number alone cannot identify the edited tree.
[Compare three working copies in the Handbook](https://github.com/cl-LILAC/generix-handbook/blob/main/examples/SYSTEM.md#chapter-next-login-button).

Only a trial the host reports as running and ready can be confirmed here.
**Confirm trial on host…** can refer to a trial outside this window. Check
the target session before approving it.

## Edit the running desktop

Select the running desktop and choose **Fork World**. Reopen any old source
buffers, edit in Workbench and reload with **Super+Shift+R**. In the Editor
or REPL choose **EPOCH** to review and record a single LIVE definition.
**Save World** builds a new child and keeps the parent. Review its files and
choose **Try at next login** when ready. [Save World](SAVE_WORLD.md) has a
complete example and recovery commands.

A check mark on the map means known good. Origin describes how the desktop
arrived. **Verify files** compares its contents with the installed record.
These are independent checks. An OS link refers to a particular sealed base.
An identical OS name on another computer cannot establish a match. Later
edits to the running system need a fresh capture.

## Send work to a second machine

For a new feature on a development machine, use **Transfer → Send desktop**.
Choose a trusted checkout, a fresh generation ID and a destination channel.
The local `lilac-build` needs the same dependencies and native shims as a
command-line build. An installed saved child instead uses the exact retained
archive. Check source, journal and assets for sensitive content before
publishing. Existing signed releases can be shared with **Copy pull command**.

Epoch asks Herbarium to keep the existing channel default and checks the
signed entry after publishing. A new channel's first entry can become its
default. On the receiver, open **Herbarium**, select the same registry,
channel and ID, compare the digest and choose **Pull for me**. An installed
ID with different contents requires a new ID. The receiver keeps its OS,
home, settings and plugins. Its login choice stays unchanged until a trial.

For a specific filesystem state, choose **Replicate system**. Use a paired,
trusted administrator as the recipient. Choose a saved desktop and either
the running root or a sealed point. Including home captures **all users**
at a separate instant. It is off by default. Stop applications that write
related data before capture. Move only the encrypted `.epoch` file from
the sender's outbox to the receiver's inbox. On the receiver, refresh, select
the expected peer and verify the incoming file. Preparing a boot clone
preserves the archived files and uses local machine settings in the clone.
Try the OS first, confirm it, then try the desktop. The captured home stays
in private storage. Preparation never replaces the receiver's home.

The **Source changes** tool compares a fork with its base for review.
Cross-architecture builds still need the appropriate sources and toolchain
on the target. Neither transfer resumes windows, devices, connections,
threads or arbitrary REPL state.

## Approve a system action

On a managed LILAC installation, review the request, switch with
**Ctrl+Alt+F12** and check the account, request code, operation and target
on the OS console. Type your login password there and press **Enter** once.
Use **Esc** to cancel or **Ctrl+U** to clear input. Never type an administrator
password into the desktop. If the console is unavailable, check the host
installation or policy. If contact is lost, refresh the actual selections
and stored copies before doing anything again.

## Development

`asdf:load-system` accepts `"generix/epoch"`. A standalone checkout can browse
configured signed channels and build from source. Personal trials need
the World service. OS actions and replicas need matching LILAC host tools.
Service Manager opens Epoch for generation work. Workbench handles editing
and evaluation. The session owns readiness and worker completions even when
both applications are closed.

Run `make test-epoch test-world-workbench test-herbarium test-service-manager`.
The offline Epoch test writes actual widget renders under `build/epoch-*.png`
using sample data. The LILAC OS tree has the host setup instructions and a
disposable, two-installation test in `docs/epoch.md`.
