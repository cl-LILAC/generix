# Folio reading study

[Open the interactive mockup](../concepts/folio-reading.html). The demo uses local examples, including Folio’s own Pine Ridge artwork. It simulates accounts and external requests in memory. No service receives data.

## What to try

- **Reading** — Compare **Inline**, **Ask first** and **Text only** without losing the thread. Toggle **Load thumbnail** to see the destination. Try the storm post while offline, then go online, reveal it and load the image once.
- **Accounts** — Simulate approving Mastodon, switch between **Home** and **Public**, then disconnect. Compare Lemmy, Hacker News and Lobsters. On narrow screens use **Services** to change the selection.
- **Gopher** — Compare **ANSI**, **Plain** and **Escapes** on the same fictional ring. Follow the links to another station and a text log. **Fit** preserves the grid. **80 cols** keeps a readable cell size and lets you pan.

## Native work

### Phase 5. Gopher art

Try **Samples → chate.io** in Folio. The native reader implements the five display controls from the study. See the [reader guide](../apps/smallweb/README.md#gopher-art) for supported sequences and limits.

Following the [Gopher wire format](https://www.rfc-editor.org/rfc/rfc1436.html), [the decoder](../apps/smallweb/pages.lisp) separates selectors, hosts and ports before it interprets display text. [The parser](../apps/smallweb/gopher-art.lisp) uses a bounded grid and accepts a display subset of the [xterm controls](https://invisible-island.net/xterm/ctlseqs/ctlseqs.html). [The native widget](../apps/smallweb/gopher-view.lisp) draws the cells with the desktop palette. It never starts a terminal process.

### Phase 6. Images and links

In the native reader choose **Previews**. [Inline, Ask first and Text only](../apps/smallweb/README.md#images-and-links) share the existing [article image widget](../lisp/ui-rich-text.lisp). Try the Pine Ridge sample with the network off. The [feed parser](../apps/smallweb/feeds.lisp) preserves descriptions and image positions. Mastodon and Lemmy can supply a link summary.

[Preview requests](../apps/smallweb/previews.lisp) require a destination check and a click on **Load once**. A thumbnail is another decision. Each request uses the public feed transport and checks the address again on same-origin redirects. Sensitive posts stay folded until revealed. Discussion rows still use the full reader width.

### Phase 7. Reading accounts

[Accounts](../apps/smallweb/accounts.lisp) lives in the footer. The private list overlays the current public document. **Public** restores that document and **Disconnect** clears the local session. See the [connection guide](../apps/smallweb/README.md#reading-accounts) for credentials, limits and recovery.

| Source | Connection | First benefit |
| --- | --- | --- |
| Mastodon | [Browser authorization](https://docs.joinmastodon.org/client/authorized/) with [minimal scopes](https://docs.joinmastodon.org/api/oauth-scopes/) | Read Home with `read:statuses`. Request `profile` for identity when available, falling back to `read:accounts` on older servers. |
| Lemmy | [Instance login and optional second factor](https://docs.rs/lemmy_api_common/0.19.20/lemmy_api_common/person/struct.Login.html) on supported v3 servers | Read Subscribed. Treat the resulting session as potentially write-capable. |
| Hacker News | [Public API](https://github.com/HackerNews/API) with browser handoff | Keep the thread open in Folio while replying or voting on the website. |
| Lobsters | [Personal RSS](https://lobste.rs/about) and browser handoff | Honor tag filters. Keep the entire feed address secret. |
| RSS and Atom | Protected subscription address | Read a members-only feed without showing its address in history. |
| Gemini | [Client certificates](https://geminiprotocol.net/docs/protocol-specification.gmi) | Choose an identity for a capsule and path when prompted. |
| Gopher and NomadNet | Keep current anonymous browsing | Treat any future Reticulum identity support as a separate opt-in. |

The [account transport](../apps/smallweb/accounts.lisp) uses [curl’s stdin configuration](https://curl.se/docs/manpage.html) for credentials. Mastodon uses [S256 PKCE](https://docs.joinmastodon.org/methods/oauth/). The [Gemini helper](../c/folio_tls.c) checks the capsule’s pinned key [during the TLS handshake](https://docs.openssl.org/3.0/man3/SSL_CTX_set_cert_verify_callback/) before sending the chosen identity. Personal entries stay in memory, outside public article matching, storage and agent context. Durable accounts, posting and voting inside Folio remain outside these phases.

## Verification

Run `make test-smallweb test-folio-packages`. [Offline account and preview scenarios](../tests/folio-reading.lisp) exercise approval, rejection, account changes, late results, expiration and the compact reader. [Local transport fixtures](../tests/test-folio-transports.py) check Gemini key changes and client certificate handling. The desktop generation must include both the updated helper and the [masked input widget](../lisp/ui-secret.lisp).
