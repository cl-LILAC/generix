# Service Manager and Generix Epoch

Use **1** for services, status and logs, or **2** for faults and restarts.
Press **Esc** to leave search before using a shortcut.

| Open in [Generix Epoch](../../docs/EPOCH.md) | What opens |
| --- | --- |
| **3 · Generations…** | Local, with the selected service or the fault's service as context. A matching service slot opens in the inspector. |
| **4 · OS & Btrfs…** | OS snapshots, restore points and boot clones. This view applies to the machine and ignores the service selection. |

Both links open or focus the same Epoch window. Opening a view leaves Service
Manager on its current tab and never confirms a trial or creates a snapshot.

## Who authorizes an action?

- **Service Manager** sends lifecycle and restart requests to the selected
  supervisor. Lock uses the desktop session. On LILAC, Suspend and Hibernate
  require the desktop sleep bridge to reach hostd. The shared service backend
  never forwards sleep to the supervisor. Power actions require a
  second click and still depend on the backend's permissions. Hover over a
  clipped error in the status bar to read the full message. A denial ends the
  request. No action retries through sudo.
- **Epoch** reviews generation and recovery changes. Personal desktop trials
  use the World service. On a managed LILAC host, Epoch requests single-operation
  OS approval for system changes such as a service slot confirmation or a
  Btrfs snapshot. When prompted, press **Ctrl+Alt+F12** and check the account,
  request code, operation and target on the OS console before authenticating.
  If approval is unavailable, check host policy and installation.
- **The OS console** owns password entry. Never enter a login password in
  Service Manager or Epoch. The toolkit's `ui-confirm-banner` records intent
  and `ui-secret-input` masks application text in the Lisp image. Neither
  authorizes a system operation.

## Shared code

`generix/service-protocol` loads `protocol.lisp` and `backends.lisp` for both
apps. Epoch uses their generation records and RPCs for supervisor-backed
slots, including legacy and mock providers. The lilac-ctl fallback only
retries supported read-only listings. Service Manager's `:snapshot` mailbox
message carries a ping, services and faults for a UI refresh. It has no
filesystem effect.
