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

Both password options require **Verified TLS**. Paste with **Ctrl+V** or
**Shift+Insert**. The field shows bullets, accepts one password of up to 128
characters and ignores trailing line endings. **Ctrl+U** clears the field.
Pasting leaves the system clipboard alone.

**Save profile** stores connection settings in
`$XDG_CONFIG_HOME/generix/irc.tsv` (normally `~/.config/generix/irc.tsv`).
When the server confirms that you joined, left or were kicked from a
channel, IRC updates the list for that login. Disconnecting preserves the
list. Review **Channels** before connecting to change what gets rejoined
after welcome. Unsaved profiles retain this list only in the open window.

**Remember password** also saves the profile. Passwords are stored
**unencrypted** in a separate owner-only file named `irc.credentials`
(mode `0600`) beside `irc.tsv`. Anyone with access to your account or its
backups may be able to read them. Neither file includes drafts or history.
Select the profile or choose **Reconnect**. Leave the masked field empty
and keep **Remember password** checked to use the saved login. A change to
the host, port, nickname, username or authentication method requires a new
password. Uncheck the option to skip the stored login this time, or choose
**Forget password** to remove it immediately. Use **Add server** to connect
to another network while keeping the current one open.

## Conversations

Use `/join #room` to join a channel. Click a member to start a direct
conversation or right-click to inspect their channel and rank.
**Networks** and **Members** toggle the side panes. Drag a divider to resize
a pane. Each buffer keeps its own draft and up to 1,000 entries while the
window is open. A number marks unread messages and `@N` counts mentions or
direct messages. Turn off **Alerts** to silence desktop notifications.

The draft wraps and grows to six lines, then scrolls. Select with the mouse,
**Shift+Arrow** or **Ctrl+A**, then use **Ctrl+C**, **Ctrl+X** or **Ctrl+V**.
Pasting multiple lines joins them with spaces in one draft. Use **Tab** to
complete a nickname and **Enter** to send.

The counter measures the UTF-8 message body in bytes. It reserves the
command, target, sender prefix and CRLF within the 512-byte IRC limit,
including the action delimiters for `/me`. Until IRC sees your server mask
it estimates the user and host overhead. The counter warns with 40 bytes
left. Over-limit messages stay editable without sending or truncation.
Use **Commands** or `/help` for the command list.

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
