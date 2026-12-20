# Folio — a small-web and feed reader for Generix

**Design investigation · 2026-12-20 · Generix `6c6146d` · no implementation**

The [native Folio guide](../apps/smallweb/README.md) covers the subsequent implementation and its current limits. The proposals below record the original investigation.

Give the reader **one inbox for subscriptions and one reading pane for all four protocols**. RSS and Atom create unread entries. Gopher menus, Gemini capsules and NomadNet nodes are places to visit. A bookmark never schedules a fetch. That distinction keeps browsing predictable on a slow radio link and gives “unread” a useful meaning.

Start with **Gopher and RSS/Atom**. They exercise both browsing and subscriptions without new Lisp dependencies. Add Gemini once the client can check a peer key before sending the URL. Add NomadNet as an optional local Reticulum client. Keep HTML browsing in Firefox or Nyxt.

## A reading session

Open Folio to the last local view. In **Unread**, press `j` to highlight a feed entry, then **Enter** to read the publisher’s text. Suppose the entry contains a link to `gopher://gopher.example/1notes`. Press `f` and type the hint beside it. Folio sends the selector `notes`, displays a menu and leaves the inbox selection in place. Follow a text item, save it, and go back twice. The same feed entry is open at the same paragraph. Tomorrow **Saved** can display that exact text offline even if the menu changed.

| In the window | Behavior |
| --- | --- |
| Toolbar | Back, Forward, address, Refresh, Offline. Show the actual protocol, destination and cache age beside the title. Show a cleartext label on Gopher and HTTP. |
| Left pane | Switch among Unread, Sources, Bookmarks and Saved. Choose a subscription to see its entries. Narrow tiles collapse this pane and preserve selection. |
| Reading pane | Display the current document. Its links, source and focused block are inspectable. A status line previews the real destination of the focused link, including a change of host or protocol. |
| Keyboard | `Tab` switches panes. `j`/`k` move by row or link, Space pages down, `/` searches locally, `Enter` opens, `Alt+Left`/`Alt+Right` traverse history. `f` numbers visible targets once per link, including wrapped links. Escape cancels hints or prompts. Pause these shortcuts while typing in a field. |
| Actions | `u` toggles read, `b` saves an offline copy, `B` bookmarks a destination, `r` refreshes, `c` clips, `i` inspects, `o` opens the selected web URL externally. |

Moving the cursor never marks an item read or sends a request. Mark it read when its local content opens successfully. In Unread, keep the current item visible until the next move. Feed entries show what the publisher supplied, including a clear **Summary only** label where appropriate. Saving a summary does not retrieve the linked website.

## What Generix already provides

| Evidence in this checkout | Design consequence |
| --- | --- |
| [Hacker News protocol](../apps/hacker-news/protocol.lisp#L226) and [backends](../apps/hacker-news/backends.lisp#L496) | Use CLOS presentations and `define-protocol`. Let tests inject a transport and return fresh copies of mock data. Replace numeric story IDs with source-specific keys. |
| [HN requests](../apps/hacker-news/hacker-news.lisp#L886), [inbox and close](../apps/hacker-news/hacker-news.lisp#L1147), [split and registration](../apps/hacker-news/hacker-news.lisp#L1338) | Keep separate generations for list refresh and page navigation. Register one session poller while open. Let only the UI thread publish results to widgets. |
| [Handbook article](../apps/handbook/article.lisp#L5), [reader](../apps/handbook/handbook.lisp#L101) and [edition](../apps/handbook/edition.lisp#L1) | `passage` measures once and uses the same spans for painting and pointer hits. `place` remembers a destination and scroll offset. Keep the reader independent of Handbook’s edition format and live command links. |
| [UI widgets](../lisp/ui-widgets.lisp#L89), [tables](../lisp/ui-widgets.lisp#L1088) and [public UI package](../lisp/package.lisp#L810) | Use `ui-split-pane`, a viewport-sized `ui-table` in a scroll view, `ui-presentation-chip`, `ui-text-input` and `ui-scroll-to`. The toolkit can virtualize rows. It has no exported `ui-rich-text` here. |

Following the [app conventions](APP_IDEAS.md#guiding-principles), add `apps/smallweb/` and `generix/smallweb` with `generix/base` and `generix/agentic` like [HN](../generix.asd#L352). Register one `ui-window-app` and `OPEN-SMALLWEB` in Meta-Run and [Applications](../lisp/desktop-menu.lisp#L561). “Folio” is a working display name. If curl, a browser bridge, the TLS helper or Python is missing, disable just the affected operation and show how to enable it. Cached and saved pages remain readable.

## One document, several kinds of object

A **target** identifies a resource in its own protocol. A **document** records the requested and effective targets, title, media type, fetch time, revision, trust and cache policy, plus an ordered vector of blocks. Each block has a stable local anchor, kind and runs of literal text with semantic styles and optional typed targets. Choose actions from the validated target, regardless of the displayed label.

| CLOS presentation | Identity | Useful actions |
| --- | --- | --- |
| `feed-source` | Persistent local subscription ID, with original and current feed URLs stored separately | Refresh, pause, inspect validators |
| `feed-entry` | Subscription ID and publisher ID or fallback key | Read, mark unread, save this revision, open original |
| `gopher-item` | Host, port, type, exact selector bytes and optional search bytes | Follow menu, read text, search, inspect selector |
| `gemini-page` | Effective Gemini URI excluding fragment | Follow, inspect status and key, bookmark |
| `nomadnet-node` | Reticulum destination hash, with optional local alias | Open index, copy address, inspect path status |
| `micron-page` | Node destination and exact page path | Read, jump to anchor, inspect cache policy |

Register each type with `define-presentation-type` and provide `present-object`, `inspect-object` and a redacted `serialize-for-agent`. Let the user splice a safe presentation into the Workbench or explicitly share it. Keep secrets, raw transport handles and remote action descriptions out of these objects. Remote text never becomes Lisp, a command name or an automatic agent request.

**Rendering.** Extract the reusable layout and hit testing from Handbook into a small `generix.ui` component accepting runs and an activation callback. Keep parsing in each app. Use headings, paragraphs, lists, quotes, preformatted blocks, menu rows, links and notices. Preserve whitespace and horizontal scrolling for art. Cache geometry by document revision, width, font and theme generation. Use semantic theme colors, `with-widget-clip` and the same link IDs for clicks, focus and hints. A reflow cancels outdated hints. Keep Handbook’s behavior covered during extraction.

**History.** Store up to 100 places per window with target, revision, left selection, focused link, anchor and pixel offset. Back and Forward restore local content after layout, preferring the anchor after reflow. A new visit clears Forward. An evicted page offers Reload. Traversal never silently replays a query or transmits over radio.

## How a request reaches the screen

Use [`define-protocol`](../lisp/protocol.lisp#L71) for an inspectable `smallweb-backend-protocol`. These are proposed operations. Dispatch by both intent and scheme. The same HTTPS address can be a subscription request for the feed backend or a browser handoff. The Gopher, feed, Gemini and NomadNet backends each own one transport and its decoder. The controller owns navigation, persistence, prompt decisions and dispatch.

| Generic | Responsibility |
| --- | --- |
| `sw-capabilities` | Report supported target kinds and local availability without connecting. |
| `sw-resolve` | Resolve a reference against a typed base without I/O. Preserve opaque Gopher selectors and NomadNet paths. Use [RFC 3986 section 5](https://www.rfc-editor.org/rfc/rfc3986.html#section-5) for web and Gemini references. |
| `sw-fetch` | Perform one worker-side transaction with target, optional validators or expected pin, cancellation flag, deadline and byte budget. Return bytes and metadata, unchanged, redirect, input required, trust required, cancelled or a categorized failure. |
| `sw-decode` | Turn bounded bytes into a document or feed batch. No network, file access, UI mutation or follow-up requests. |
| `sw-cancel` | Signal the active job to stop. The owning worker closes sockets and releases resources. A cancelled result can never commit. |

A `mock-smallweb-backend` maps targets to scripted outcomes and records requests. Support both synchronous fixtures and controlled, out-of-order completions. Route wire fixtures through the real decoders. Inject the clock, paths, browser and clip hooks so tests need no desktop profile or network.

[`submit-async-job`](../lisp/async-jobs.lisp#L22) starts a thread per call. Cap work at two Internet jobs and one mesh job, coalesce identical requests, and prioritize the visible page. Create a mailbox per window with `make-async-channel`. Workers use `channel-post` for immutable replies. When the session poller calls `channel-drain`, check window lifetime, operation, source or target and generation on **errors as well as successes**. A slow refresh may update its subscription while a different page stays open. Enable Clip only when the visible title and body belong to the same revision. On close, invalidate requests and unregister the poller.

[`run-bounded-command`](../lisp/async-jobs.lisp#L87) takes literal argv, UTF-8 stdin and optional binary stdout. Check exit status and both truncation flags. It continues draining excess output and offers no immediate cancel handle. Discard superseded completions and let the bounded process exit. Use explicit deadlines for socket I/O and a limited resolver queue because blocking DNS can outlive a UI timeout.

These proposed limits are starting points for testing. Exceeding a limit should produce a visible error and preserve the previous good revision.

| Request | Total deadline | Maximum response | Additional limit |
| --- | --- | --- | --- |
| Gopher | 15 s | 1 MiB | 16 KiB per menu row |
| Feed | 20 s across redirects | 4 MiB body | 64 KiB headers, 64 XML levels, 2,000 entries |
| Gemini | 20 s across redirects | 1 MiB body | 1,024 bytes of status metadata |
| NomadNet | 120 s | 64 KiB page | Bound the JSON envelope separately to allow escaping |

Treat every destination as untrusted. Reject invalid authorities, control characters, userinfo and unknown active schemes. Recheck each redirect. Restrict automatic requests to approved public endpoints, validate resolved addresses and connect to the checked address. Require a deliberate per-origin opt-in for private sources. Never fetch embedded content on display. See [OWASP destination validation](https://cheatsheetseries.owasp.org/cheatsheets/Server_Side_Request_Forgery_Prevention_Cheat_Sheet.html).

## Phase 1 — Gopher and feeds

### Gopher

Use [`sb-bsd-sockets`](https://www.sbcl.org/manual/#Networking) with the [IRC worker’s nonblocking connect and partial writes](../apps/irc/client.lisp#L18). No external tool is needed. Default to port 70. After the initial slash, read the type byte and decode the selector once. For example, `/1/notes` sends `/notes`, while `/1notes` sends `notes`. An empty path means a type 1 menu with an empty selector. Preserve leading slashes and byte case. Reject CR, LF, NUL and unexpected tabs after decoding. Send only selector plus CRLF. Type 7 adds a tab and search terms before CRLF. In a URI the search separator is `%09`. See [RFC 4266](https://www.rfc-editor.org/rfc/rfc4266.html) and [RFC 1436](https://www.rfc-editor.org/rfc/rfc1436.html).

- Types `1` and `7` return menu lines with a type byte, label, selector, host and port separated after the label by tabs. Keep selectors as octets even if a label needs replacement characters. Show malformed lines, `i` information and `3` errors as inert text.
- Type `0` preserves text layout. Read menus and text to a lone period line. Unstuff doubled leading periods in text. Flag early EOF as incomplete and keep the last good copy. Binary transfers end at EOF and stay disabled initially.
- A [Gophernicus gophermap](https://raw.githubusercontent.com/gophernicus/gophernicus/master/README.gophermap) is server input. Parse the emitted menu. Recognize the common `h` plus `URL:` convention only for validated browser links. Never execute map directives.

### RSS 2.0 and Atom 1.0

**Transport.** Run [curl](https://curl.se/docs/manpage.html) with `-q` first, `--globoff`, `--proto =http,https` and `--resolve` for the approved address. Disable proxies and automatic redirects, keep TLS verification enabled and pass the URL after `--`. Start with public feeds, no cookies or credentials. Bound connect and total time, set `--max-filesize` and request identity encoding. Capture headers and body together as octets with `-i`, consume any interim headers, then split the final status and body. Reject unexpected encodings, partial transfers and oversized headers. Resolve redirects individually, at most five, with no HTTPS downgrade.

**Refresh.** Keep ETag and Last-Modified with the cached representation and its exact effective URL. Replay validated single-line values as `If-None-Match` and `If-Modified-Since` only for that representation. A matching 304 updates metadata and reuses entries. With no usable body, retry once unconditionally. On 200, replace validators and entries together only after a successful parse. Preserve local flags across edits. Obey `no-store` and revalidation restrictions, respect `Retry-After` and back off on repeated failures. See [HTTP validation](https://www.rfc-editor.org/rfc/rfc9111.html#section-4.3) and [conditional requests](https://www.rfc-editor.org/rfc/rfc9110.html#section-13).

**Parsing.** Build a bounded, streaming Common Lisp reader for a documented [XML subset](https://www.w3.org/TR/xml/). Start with UTF-8, namespaced names, attributes, comments, CDATA, numeric references and the five predefined entities. Report unsupported encodings. Reject malformed nesting, DTDs and custom entities. Never process external resources, XInclude or stylesheets. Bound text, depth, element count and entry count before allocation. Convert HTML or XHTML to inert text and validated links, dropping active content. No remote images or enclosure downloads. See [OWASP XML guidance](https://cheatsheetseries.owasp.org/cheatsheets/XML_External_Entity_Prevention_Cheat_Sheet.html).

- [RSS](https://www.rssboard.org/rss-specification) — accept a title or description, prefer full `content:encoded` when available, keep `guid` opaque for identity and prefer `link` for navigation. Use a GUID as a fallback URL only if permalink semantics and validation allow it.
- [Atom](https://www.rfc-editor.org/rfc/rfc4287.html) — match namespace URI plus local name, inherit `xml:base`, resolve alternate links including missing `rel`, prefer inline content over summary, and compare `atom:id` exactly. Do not retrieve external `src`.
- For missing IDs fall back to the resolved article URL, then a stable tuple of title, author and published date. Track collisions and flag weak matches. A revision updates the same entry without overwriting a saved copy. Never use list position or fetch time as identity.

## Phase 2 — Gemini and trust on first use

The [Gemini protocol](https://geminiprotocol.net/docs/protocol-specification.gmi) requires TLS. The client needs to **check the server key before sending a path or query**.

| Option | Assessment |
| --- | --- |
| Bounded curl | The [supported schemes](https://curl.se/docs/url-syntax.html) and local `curl -q --version` (8.24.0) include Gopher and HTTPS, with no Gemini handler. Sending HTTP over TLS produces the wrong request. |
| Bounded `openssl s_client` | Useful for fixture diagnostics. [OpenSSL documents](https://docs.openssl.org/master/man1/openssl-s_client/) that this test tool normally continues on verification errors. The current command runner supplies stdin up front. A separate probe cannot authenticate the next connection. |
| Existing SBCL FFI | [IRC](../apps/irc/client.lisp#L152) uses `cl-side2:open-verified-tls-io`. In `cl-side2` revision `a56e76a`, `src/tls.lisp` lines 129–216 require TLS 1.3 and a trusted chain, with optional custom roots. The public API exposes no peer approval step. Preserve those guarantees for IRC and WSS. |
| **Small optional C11 helper using system OpenSSL** | Recommended. Keep TLS calls and certificate inspection together. Expose only a bounded handshake, peer details, approved write, read and close. Lisp owns all trust decisions and parsing. A separate SBCL binding could implement the same interface if avoiding a new build target outweighs maintaining another set of foreign declarations. |

**Proposed trust policy.** Negotiate TLS 1.2 or newer, prefer 1.3 and send SNI for DNS names. Check certificate validity and [host or IP identity](https://docs.openssl.org/3.5/man3/X509_check_host/). For self-signed peers, trust rests on explicit key continuity. [Obtaining a certificate alone](https://docs.openssl.org/3.5/man3/SSL_get_peer_certificate/) says nothing about verification.

1. On first contact, close without sending a request. Show host, port, validity and SHA-256 fingerprint of the public key’s DER SubjectPublicKeyInfo. Offer **Cancel** or **Trust and remember**. First contact can be intercepted, so allow comparison out of band.
2. Persist the approved pin by canonical host and effective port in `~/.local/share/generix/smallweb/gemini-pins.json` by default. On retry, check the pin **on the connection used for the request**. A renewed certificate with the same key still needs valid dates and identity.
3. Block a changed key, display old and new fingerprints and require explicit replacement from trust settings. Never silently forget a pin at expiry. Invalid names, dates or an unreadable pin file fail closed. This policy is a design choice, informed by [gmni’s TOFU design](https://drewdevault.com/blog/Gemini-TOFU/).

Send one absolute URI of at most 1,024 bytes, without fragment, followed by CRLF on port 1965 by default. Parse a bounded UTF-8 status line ending in CRLF. Reject codes outside 10–69. Handle 1x by replacing the query with percent-encoded input. For status 11, use [`ui-secret-input`](../lisp/ui-secret.lisp#L5), clear buffers and exclude the transaction and response from history, cache, logs, clips and presentations. Never forward input on redirect.

On 2x, parse the MIME type and read to a clean TLS close, treating an incomplete response as failed. Render `text/plain` or [Gemtext](https://geminiprotocol.net/docs/gemtext-specification.gmi) with paragraphs, `=>` links, headings, bullets, quotes and fenced literal blocks. A link inside a fence is text. Resolve 3x references against the effective URI, follow at most five redirects and ask before changing origin or scheme. Show 4x as temporary, back off on 44, show 5x as permanent and explain that 6x client certificates are deferred.

## Phase 3 — NomadNet over local Reticulum

[`rnsd` shares interfaces and `rnstatus` reports them](https://reticulum.network/manual/using.html). Neither is a page browser. Use one optional **Python RNS subprocess per explicit page request**. This keeps Python out of the desktop image and leaves radio configuration with the existing shared instance. A persistent local bridge could reuse links and listen for announces later, at the cost of lifecycle, permissions and background traffic.

1. Start the configured helper by literal argv with one versioned JSON request on stdin containing request ID, destination hash, page path, deadline and maximum bytes. Require an interface-free client configuration pointing at the existing local instance. Request `require_shared_instance=True` and check `is_connected_to_shared_instance`. [RNS initialization](https://raw.githubusercontent.com/markqvist/Reticulum/1.6.2/RNS/Reticulum.py) has standalone paths. If disconnected, fail visibly without starting a daemon or opening a radio.
2. Follow the [NomadNet browser](https://raw.githubusercontent.com/markqvist/NomadNet/1.5.2/nomadnet/ui/textui/Browser.py) and [node](https://raw.githubusercontent.com/markqvist/NomadNet/1.5.2/nomadnet/Node.py). Accept a destination hash alone for `/page/index.mu`, `hash:/page/name.mu` or `:/page/name.mu` on the current node. Use `Transport.has_path` and, if needed, `Transport.request_path`. Once a route exists, use `Identity.recall`, construct the outgoing `SINGLE` destination for `nomadnetwork.node` and verify its hash. Establish an `RNS.Link`, then [request the page](https://reticulum.network/manual/reference.html) with no form data, a timeout and `max_response_size`. Avoid disclosing a client identity by omitting `Link.identify`. Tear down the link on every exit.
3. Bound both bytes and file-like responses before decoding UTF-8. Return one ID-matched JSON result with page text or a typed error. Keep diagnostics off stdout. Reject malformed, oversized or mismatched replies. Show elapsed time and Cancel while waiting. The one-shot runner provides final status only. On cancellation, discard late replies and let the helper exit at its deadline. Start with manual opens and no speculative retries. Test against [NomadNet 1.5.2 and RNS 1.6.2](https://github.com/markqvist/NomadNet/releases/tag/1.5.2), including file responses and network stamps.

**Micron.** Parse the [documented syntax](https://raw.githubusercontent.com/markqvist/NomadNet/1.5.2/nomadnet/ui/textui/Guide.py) in Lisp using [the upstream parser](https://raw.githubusercontent.com/markqvist/NomadNet/1.5.2/nomadnet/ui/textui/MicronParser.py) for fixtures. Map heading depth, literal mode, emphasis, alignment, dividers, anchors and labeled links to blocks and runs. Map author colors to readable theme roles. Honor the initial `#!c=` lifetime in seconds. A zero disables caching. Show unsupported markup as text. Do not request images, partials or files.

Render fields as disabled controls. A link carrying fields or variables must stay disabled even if it resembles a normal link. Later, a form preview could enumerate the target node and exact `field_` and `var_` values before an explicit submission. Treat `lxmf@` and `lxmf.delivery@` destinations as contacts with a copy action. Keep LXMF identities, sending and inboxes in an existing messaging client.

## Local state and desktop actions

**Storage.** Use `$XDG_DATA_HOME/generix/smallweb/` (default `~/.local/share/generix/smallweb/`) for versioned subscriptions, read IDs, bookmarks, saved document revisions and a separate pin file. Use `$XDG_CACHE_HOME/generix/smallweb/` for disposable content and validators. Start with a 64 MiB least-recently-used cache. Store each feed body and its validators as one unit. An eviction can require an unconditional fetch but never erases a read flag. Keep saved copies until explicitly removed.

Use private directories and files (0700 and 0600), opaque local filenames, a single writer and [HN’s same-directory atomic rename pattern](../apps/hacker-news/state.lisp#L93). Reuse `cl-side2:json-parse` with an explicit depth limit and `cl-side2:json-stringify` from [the base system](../generix.asd#L22). Validate sizes and schema on reload. Preserve corrupt files for recovery. Never read remote content as Lisp. Offline mode blocks all network requests, including DNS, and disables browser and helper launches. Label permitted stale copies with the fetch time and last failure. Exclude no-store, sensitive and submitted content from automatic persistence.

**Live rules.** Model `*smallweb-mute-predicates*` and `*smallweb-boost-predicates*` on [HN’s live rules](../apps/hacker-news/protocol.lisp#L355). For example, hide entries by domain and tag titles containing “SBCL” or “Reticulum”. Run trusted local functions over immutable metadata on a worker when the list changes or the user chooses Reapply. Discard results for older rule or list versions. Resolve named functions afresh, mute first, then keep the first matching boost tag. Offer Boosted only and Show muted. Report predicate failures without losing entries. Filtering never marks items read.

**Clip.** Adapt [HN’s Notes integration](../apps/hacker-news/state.lisp#L200) to the configured Workbench Notes directory under `Clippings/Smallweb/`. Preview the exact selection, title, safe source, date and protocol before copying into a potentially synced space. Generate fixed frontmatter with safely encoded values. Escape remote Markdown, wiki links, query fences and live Lua delimiters in every field. Use a local ID plus a sanitized slug and publish atomically without replacing an edited note. Offer Open in Notes only after success.

**Browser.** Follow [HN’s actual dispatch order](../apps/hacker-news/hacker-news.lisp#L660). Despite the helper’s name, it tries [Firefox](../apps/firefox-bridge/firefox-bridge.lisp#L939) before [Nyxt](../apps/nyxt-bridge/nyxt-bridge.lisp#L844). Allow a preferred bridge. Route only a user-activated, validated absolute HTTP(S) link. If disconnected, offer Copy URL or an explicit bounded `xdg-open` action. Use Add subscription and Refresh for feed retrieval.

## What would prove each phase works?

These are proposed checks. This investigation covered source, protocol documentation and local tool capabilities. It did not connect to a reader service or radio.

| Phase | Demonstration before advancing |
| --- | --- |
| 1 · Local reader, Gopher, RSS and Atom | Replay the opening journey offline with fixtures. Split CRLF across reads, test dot stuffing and type 7, then exercise a feed through 200 → 304 → malformed 200 → restart. Verify read flags and snapshots, hostile XML rejection, safe clips, browser hooks, late errors, cancellation and window close. |
| 2 · Gemini | A local TLS fixture observes **zero request bytes** before approval and on mismatched keys. Exercise renewal, rotation, expiry, status 11 redaction, redirect loops, split headers, unclean EOF and a fake link inside preformatted text. |
| 3 · NomadNet | Replay a fake helper first. Cover missing shared instance, no route, excessive response, cancelled request, zero cache lifetime, anchors and a disabled form. Prove a read-only local node fetch over LAN separately from any radio test. Confirm a radio route and interface traffic counters before claiming LoRa delivery. |

At every phase follow the [HN race tests](../tests/test-hacker-news.lisp#L247) and [Handbook performance checks](../tests/test-handbook.lisp#L28). Require 0 B allocated across 4,096 idle steps with no repaints or uploads, and 0 B over 60 warmed full paints. Inspect narrow and wide layouts in light and dark themes. Check wrapped link activation after resizing, scrolling and changing fonts.

## Open design questions

| Decision | Suggested starting point |
| --- | --- |
| Should the opening screen favor unread entries or a shelf of favorite places? | Resume the last view. Start new profiles in Sources with Add feed and Open address. |
| Should feeds refresh while Folio is closed? | Start with manual refresh and an optional schedule while open. Keep mesh traffic manual. |
| Should Save keep the published excerpt or fetch the linked article too? | Save exactly what is displayed. Leave full web articles to the browser. |
| Should Gemini remember the first valid key automatically? | Ask once per host and port. Require review on replacement. |
| Which NomadNet interaction matters first after reading? | Start with copying a contact for Sideband or RetTUI. Add form submission only for a concrete use case. |
