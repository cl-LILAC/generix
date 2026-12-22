# Folio reading study

[Open the interactive mockup](../concepts/folio-reading.html). The demo uses local examples, including Folio’s own Pine Ridge artwork. It simulates accounts and external requests in memory. No service receives data.

## What to try

- **Reading** — Compare **Inline**, **Ask first** and **Text only** without losing the thread. Toggle **Load thumbnail** to see the destination. Try the storm post while offline, then go online, reveal it and load the image once.
- **Accounts** — Simulate approving Mastodon, switch between **Home** and **Public**, then disconnect. Compare Lemmy, Hacker News and Lobsters. On narrow screens use **Services** to change the selection.
- **Gopher** — Compare **ANSI**, **Plain** and **Escapes** on the same fictional ring. Follow the links to another station and a text log. **Fit** preserves the grid. **80 cols** keeps a readable cell size and lets you pan.

## Proposed order for native work

### 1. Gopher art

Separate Gopher menu fields before interpreting any styling. Decode display text in [pages.lisp](../apps/smallweb/pages.lisp) before the current control-character cleanup. Never reinterpret selectors, menu types, hosts or ports as display instructions. Respect the [Gopher wire format](https://www.rfc-editor.org/rfc/rfc1436.html).

Use a bounded, off-screen grid for art and styled spans for menu labels. Start with SGR emphasis, foregrounds and backgrounds, carriage returns, tabs, basic cursor placement, erase and saved positions. Try 16 and 256 colors first. Keep a plain fallback and test legacy CP437 art separately from UTF-8. Plain copy and clipping should contain the rendered text without escape bytes.

The mockup exercises a display subset using fixed samples. For untrusted pages, consume unsupported control strings without acting on them, including title changes, hyperlinks, terminal queries and clipboard commands. Cap sequence length, cell count and cursor coordinates. The [xterm control reference](https://invisible-island.net/xterm/ctlseqs/ctlseqs.html) describes operations that belong outside a document reader. Compare [the shell’s color parser](../lisp/shell.lisp) and share reusable display code through the toolkit. Do not start a terminal process.

### 2. Inline previews

Default to metadata already supplied by the feed or server and images already available locally. Reuse the [article image widget](../lisp/ui-rich-text.lisp) used by [Folio’s sample](../apps/smallweb/reader.lisp). Preserve full-width replies and the current reading position as images appear. Show alt text on demand and when offline.

A new request needs a visible destination and explicit consent. Retrieve only bounded public metadata or a single image, with no account credentials, cookies or referrer. Check redirects and address policy at each hop. Bound bytes, decoded pixels and elapsed time. Never run scripts or embed remote HTML. Keep sensitive media behind its warning and separate reveal from download.

### 3. Account-aware reading

Keep **Guest** available everywhere. Make the server and current identity visible. Open personal timelines separately from the existing opt-in Inbox. Start with sessions that expire when Folio closes. Later, evaluate durable storage separately. [Generix Passwords](../apps/passwords/README.md) currently provides a read-only vault interface.

| Source | Connection | First benefit |
| --- | --- | --- |
| Mastodon | [Browser authorization](https://docs.joinmastodon.org/client/authorized/) with [minimal scopes](https://docs.joinmastodon.org/api/oauth-scopes/) | Read Home with `read:statuses`. Request `profile` for identity when available, falling back to `read:accounts` on older servers. |
| Lemmy | [Instance login and optional second factor](https://docs.rs/lemmy_api_common/0.19.20/lemmy_api_common/person/struct.Login.html) on supported v3 servers | Read Subscribed. Treat the resulting session as potentially write-capable. |
| Hacker News | [Public API](https://github.com/HackerNews/API) with browser handoff | Keep the thread open in Folio while replying or voting on the website. |
| Lobsters | [Personal RSS](https://lobste.rs/about) and browser handoff | Honor tag filters. Keep the entire feed address secret. |
| RSS and Atom | Protected subscription address | Read a members-only feed without showing its address in history. |
| Gemini | [Client certificates](https://geminiprotocol.net/docs/protocol-specification.gmi) | Choose an identity for a capsule and path when prompted. |
| Gopher and NomadNet | Keep current anonymous browsing | Treat any future Reticulum identity support as a separate opt-in. |

Store session state separately from public history, article matches, caches and search. Exclude private items from automatic saves, Notes, Inspector and Agent Desk. On sign-out, cancel in-flight work, discard late results and clear private navigation entries. Keep passwords, private URLs and tokens out of command arguments, logs, printed objects and crash reports. Review posting, voting and server-side follows separately.

## Before shipping

Test clock expiry, rejected authorization, switching accounts on the same server, redirects, image failures, truncated escape sequences and narrow layouts. Verify zero steady-state allocation after rendering and scrolling. Use offline fixtures for the Handbook and package checks.
