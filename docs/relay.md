# Generix Relay

Open **Generix Relay** from Applications or run **Open Relay** in Meta-Run. **Try demo** loads the sample inbox. You can switch tabs, reply, mute, discard and confirm a sample link without connecting to a device. The lake preview belongs to the demo. Live incoming files show their name and size and stay closed.

## Connect one phone

This is an experimental KDE Connect v8 peer. The interoperability tests use an independent loopback implementation. A stock Android device, cellular Tailscale, sleep and network handoff still need verification.

1. Install SBCL, the OpenSSL command and development headers, and the usual Generix build dependencies. Run `make -j1 relay` in the checkout. The normal build includes the helper when pkg-config finds OpenSSL. Relay can run its demo without it.
2. Open KDE Connect on Android on a trusted network. Enter the phone’s private Wi-Fi or Tailscale IPv4 address in Relay and choose **Connect**. Discovery goes to that address. Check for another local KDE Connect service if UDP 1716 is busy.
3. Select **Generix Relay** on the phone and request pairing. Compare the eight characters on both screens before clicking **Codes match**. Cancel if they differ. A different device or certificate is rejected on reconnect.
4. Use **Permissions** to change what is accepted. Closing the window while connected keeps Relay parked in the **Relay** bar widget (showing battery and inbox count) so phone and forwarded desktop notifications keep flowing; clicking the bar widget reopens the desk. Disconnecting or locking the desktop stops the worker and clears pending items and grants. Reconnect explicitly. **Forget saved phone** also works offline. Remove the pairing on Android separately.

Keep the network rules limited to the two peers. Discovery uses UDP 1716. The control socket uses TCP 1716–1764. Receiving a file requires a return connection to TCP 1739–1764 on the sender. A working control connection alone does not establish that file transfers work. Do not expose these ports to the public internet.

## Share and receive

- Use **Send to phone** for a short message, web link or absolute file path. Check the preview before sending. Query strings and fragments are removed. A web link may open on Android and shared text may replace the phone clipboard.
- **Send to Phone** accepts a File Browser entry, a Generix image or screenshot, a Firefox tab or a Nyxt buffer. The **Phone** button in Screenshot Studio includes current annotations. Images are limited to four million pixels. Relay encodes a private copy to PNG without writing the screenshot to disk.
- Incoming shares are enabled initially. The worker holds files in memory for up to ten minutes, with a 16 MiB per-file limit and a 32 MiB inbox limit. **Save to Files** publishes a complete file under `~/Downloads/Relay/` without replacing an existing path. **Sent** means the local write completed. The protocol supplies no save receipt.
- Notifications, rich desktop toasts, desktop alert forwarding, phone clipboard viewing and control of the active LispAmp deck start off. Android permissions and plugin settings still apply. Configure Android notification filters before pairing. Enabling **Notifications** asks KDE Connect for active phone alerts and surfaces any action buttons offered by the phone alongside inline reply and dismissal. Enabling **Rich desktop toasts** shows the app name and title on desktop toasts instead of generic alerts. Enabling **Forward desktop alerts** sends new Generix and SIDE2 desktop notifications to the phone (skipping Relay and Passwords toasts; requires Android's Receive Notifications plugin). Turning off a desktop permission drops that content locally, while the phone may continue transmitting it. Relay never requests desktop clipboard contents or automatically overwrites the desktop selection. Desktop clipboard export stays disabled pending trustworthy source information.
- By default, notification toasts are generic. Reveal a message to use the reply, action or dismissal controls offered by the phone. Muting uses the application display name and lasts until resumed or disconnected. The optional **Relay** widget is available in the bar customizer and keeps live connections running when the window is closed.

## Implementation and checks

The compositor owns the desk and opaque presentation handles. An isolated SBCL worker owns the sockets, JSON packets, pairing and file staging. Its OpenSSL helper binds listeners to the local address selected for the peer. Both payload and control sockets check the certificate pin. Only the identity, key and trusted peer record persist under `~/.local/state/generix/relay/`. Protect that directory. The worker runs as the desktop user. Process separation keeps network work off the compositor thread and does not constitute a filesystem sandbox.

Run `make -j1 test-relay` from a configured checkout. The tests use disposable homes, generated certificates and synthetic data. They exercise both discovery directions, failure cases, byte comparisons, private actions, an annotated Screenshot Studio capture, lock teardown, and warmed idle and rendering costs. No physical phone, ADB or Switchyard device service is involved.

Before daily use, compare pairing codes on the actual phone, send a known PNG each way and compare bytes. Repeat after a restart, on cellular over Tailscale, and after sleep. Verify that the phone’s plugin permissions match the expected capability set and that disconnecting during a transfer leaves no published partial file.

The wire implementation follows the [KDE Connect protocol](https://github.com/KDE/kdeconnect-meta/blob/4be26c318610e4e0c00670da031b965af78fe02e/protocol.md) and [Android pairing logic](https://github.com/KDE/kdeconnect-android/blob/38550ecd976dd6afcdd976728e7c9dec92fff5ac/src/main/java/org/kde/kdeconnect/PairingHandler.kt).
