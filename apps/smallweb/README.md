# Folio

Choose **Folio** in the desktop menu, run `OPEN-SMALLWEB`, or evaluate
`(generix.smallweb:open-smallweb nil)` in a running Generix desktop.
The first launch opens the Pine Ridge sample collection. Its links stay local.
Choose **My library** to leave the samples. Opening Folio never starts a fetch.

## Reading

- Press **Ctrl+L** to select the address. Open `gopher://chate.io/1` for the live site. A type 7 search prompts for terms.
- Paste a public HTTP(S) feed URL and choose **Subscribe**. **Open** on a web URL hands it to a connected Firefox or Nyxt bridge, falling back to the clipboard. Folio displays the publisher’s feed text and never downloads embedded media.
- Choose a subscription under **All** to refresh or remove it. Feed entries have read flags. **Bookmark** keeps an address. **Save** keeps the displayed revision, even after a refresh or unsubscribe.
- Click **Online** to work offline. New requests and browser launches are blocked. A cancelled subprocess can run to its deadline, but its reply is discarded.
- **Clip** previews the Markdown that **Write to Notes** publishes under `Clippings/Smallweb/` in the configured Workbench Notes directory. The default is `~/Documents/SilverBulletAiMemory/`. Each clip has a new filename.
- **Inspect** opens the native object inspector on the current document. The articles use the same retained text layout and link hit testing as Handbook.

| Key | Action |
| --- | --- |
| `/` | Filter the library |
| `j` / `k`, then Enter | Select and open |
| `f`, number, Enter | Follow a numbered link |
| Alt+Left / Alt+Right | Back / forward with scroll position |
| `u` / `b` | Toggle read / saved |
| `c` / `i` | Preview a clip / inspect |
| `?` / Escape | Help / dismiss or cancel |

## Runtime

The `generix/smallweb` ASDF system is included in `generix`. Gopher uses SBCL TCP sockets. Feed retrieval requires `curl`. These clients and Gemini accept public IPv4 endpoints with ASCII hostnames. Use public addresses without credentials or secret query strings. Feed URLs and links can appear in history and state. Gopher traffic is plaintext.

**Gemini** uses the optional `build/folio-tls` program. `make all` includes it when `pkg-config` detects OpenSSL 3 or newer. Build it separately with `make folio-tls`. On first contact Folio compares certificate dates and identity and displays the SHA-256 public-key fingerprint. Verify it independently before trusting it. A changed key requires explicit replacement. The helper sends the request only on a connection with an approved key. Status 11 uses masked input. Prompt replies are excluded from stored history, clips and saved copies. Client certificates and cross-capsule redirects are unsupported.

**NomadNet** requires a running local shared Reticulum instance. Set `GENERIX_FOLIO_PYTHON` to the absolute Python interpreter with RNS installed before starting Generix. `GENERIX_FOLIO_INSTANCE` selects a local instance name (default `default`). If the instance has a configured RPC key, `GENERIX_FOLIO_RPC_KEY_FILE` can point to a private file containing its 64 hex digits. The one-shot helper creates an interface-free temporary configuration. It never reads the daemon’s identity or configures a radio. Enter a 32-hex-digit destination hash or `hash:/page/name.mu`. Micron support covers headings, anchors, emphasis, literals and page links. Contact links copy an address. Forms, attachments and sending messages are disabled.

## Local state and limits

`$XDG_DATA_HOME/generix/smallweb/` contains `library.json` and `gemini-pins.json`.
`$XDG_CACHE_HOME/generix/smallweb/cache.json` contains disposable decoded documents with validators, bounded to 64 MiB in most-recently-fetched order. There is one writer per desktop. JSON files use private permissions and same-directory replacement. Recover an unreadable library or pin file before making durable changes.

Refresh is manual. One worker handles requests per window and coalesces new navigation to the last pending destination. The feed reader supports UTF-8 RSS 2.0 and Atom with bounded XML, a limited HTML text extractor and XHTML links. It rejects DTDs, custom entities and oversized documents. The reader accepts Gopher types 0, 1 and 7 and browser links in type h. Binary documents, arbitrary HTML rendering and private-network origins are unsupported. These are the current limits of the [design investigation](../../docs/smallweb-reader-design.md).

Trusted local predicates run on the desktop when rebuilding the list. Keep them fast. Set `generix.smallweb:*smallweb-mute-predicates*` to a list of functions or names and `generix.smallweb:*smallweb-boost-predicates*` to an alist of labels and predicates. Each receives a document. Choose **Reapply** after editing a rule.

## Verification

`make test-smallweb` runs the headless Lisp suite and the Python transport fixtures. The tests use temporary profile directories and loopback connections. The Gemini fixture is skipped if the optional helper is unavailable. `make test-handbook` covers the shared widgets.

For optional Linux integration, run `python -IB tests/folio-mesh.py` with RNS 1.6.2 installed. This starts an isolated, randomly named local instance without radio interfaces and requests a Micron page anonymously. The test covers local routing only.
