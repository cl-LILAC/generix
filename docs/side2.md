# SIDE2 Integration

Generix Super-Workbench integrates with `side2d` over the `side2.v2` protocol via the shared `cl-side2` Lisp client.

## Setup

Generix loads `cl-side2` through ASDF. Place the checkout in `../cl-side2` next to `generix`, or set `CL_SIDE2_DIR` to its absolute path before starting SBCL.

- Default daemon socket: `$XDG_RUNTIME_DIR/side2/ws.sock`
- Custom socket override: `SIDE2_WS_SOCKET`
- Layout edits, review, and fleet management require a `side2d` daemon advertising `desktop` in its welcome message. Update both `side2d` and `cl-side2` before restarting Workbench in a fresh Lisp image.
- Use a `cl-side2` revision that supports `session-question-pending` (`a56e76a` or later).

## Runtime Behavior

- **Event-loop integration:** The `wlroots` and mock HAL backends wait for display input and WebSocket readiness in the same poll loop. Rebuild the HAL with `make mock wlroots` when upgrading from older timer-based builds.
- **Reconnects & probes:** The shared client supplies handshake and keepalive deadlines; Workbench tracks reconnects and SSH probes automatically.
- **Inline question markers & alerts:**
  - A `?` before a terminal or branch indicates an agent has an inline question waiting; the spinner continues to show whether it is actively working.
  - A new question emits one clickable alert. Viewing the terminal dismisses the alert and keeps the `?` marker until the question clears (answer or skip it in the terminal).
  - Older servers and hidden question controls may not display a marker. Workbench restores existing alerts silently on reconnect.
  - A finished badge requires a full minute of unseen idle without a pending question.

## Building & Testing

```bash
make side2              # Check cl-side2 dependency and build the native grid/painter (when C++ is available)
make test-side2         # Run offline suite + integration tests when ../side2d/build/side2d exists
make test-side2 SIDE2D=/absolute/path/to/side2d   # Require real daemon integration coverage
make test-side2-capture # Render headless wlroots Workbench capture to build/side2-workbench.png
```
