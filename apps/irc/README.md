# IRC

Open **Applications → IRC** or run `OPEN-IRC`. IRC starts on the connection
form with no active networks or conversations. Choose a saved profile or
enter new settings. Only **Connect** opens a connection.

## Connect to a server

Enter the host, port, nickname and username, and list any channels to join
after registration, separated by commas. Use a DNS name with an IPv4 address
or an IPv4 literal. The default is **Verified TLS** on port 6697. It uses the
`cl-side2` OpenSSL adapter, which requires TLS 1.3 and validates the server
against the system trust roots. Plain TCP is available for unauthenticated
connections.

- For SASL, enable **SASL PLAIN** and use the account name as the username.
  A failed login ends the connection.
- For NickServ, leave SASL off and enter the password in the masked field.
  The client sends IDENTIFY after the welcome and before auto-join.
- For an unauthenticated connection, leave the password blank and SASL off.

Both password options require TLS. **Save profile** writes connection
settings to `$XDG_CONFIG_HOME/generix/irc.tsv` (normally
`~/.config/generix/irc.tsv`). Passwords, drafts and transcripts stay out of
the file. Choose **Reconnect** after disconnecting to review the settings
and reenter credentials. Use **Add server** to connect to another network
while keeping the current one open.

## Conversations

Use `/join #room` to join a channel. Click a member to start a direct
conversation or right-click to inspect their channel and rank.
**Networks** and **Members** toggle the side panes. Drag a divider to resize
a pane. Each buffer keeps its own draft and up to 1,000 entries while the
window is open. A number marks unread messages and `@N` counts mentions or
direct messages. Turn off **Alerts** to silence desktop notifications.

Press **Enter** to send or **Tab** to complete a nickname at the end of the
draft. Use **Commands** or `/help` for the command list.

| Command | Action |
| --- | --- |
| `/join #room` | Join a channel or select it if already joined |
| `/part [#room] [reason]` | Leave a channel |
| `/nick name` | Request a new nickname |
| `/msg nick message` | Send a direct message and select that conversation |
| `/me action` | Send a CTCP action |
| `/topic [text]` | Query or change the channel topic |
| `/whois nick` | Request user information |
| `/clear` | Clear the current transcript |
| `/quit [reason]` | Disconnect the selected network |

## Verification

Run `make test-irc` from the repository root. Tests use explicit protocol
fixtures and ephemeral loopback sockets. Run `GENERIX_IRC_CAPTURE=1 make test-irc`
to keep headless screenshots under `build/irc-*.png`.
