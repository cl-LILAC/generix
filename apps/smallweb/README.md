# Folio

Choose **Folio** in the desktop menu, run `OPEN-SMALLWEB`, or evaluate
`(generix.smallweb:open-smallweb nil)` in a running Generix desktop.
The first launch opens the Pine Ridge sample collection. Its links stay local.
Choose **Menu → Samples** to leave them. Opening Folio never starts a fetch.

## Finding your way

A list opens as an index across the window, one post per line. Open a post and the list moves beside it, leaving the rest of the window to the article and its replies. Press `h` or Escape for the index, `l` for the reader and `w` to hide or show the list beside the reader.

**Sources** down the left side leads to the library, the networks, your subscriptions and your bookmarks. Communities and accounts in your local Inbox appear under their network. Press `s` to hide or show it. In a window narrower than about 990 pixels it starts hidden, and below about 870 it opens over the page. Below about 690 pixels the list and the reader take turns. These widths follow the interface font size.

The address field shows where you are and takes you elsewhere. Press **Ctrl+L**, type one of these and press Enter:

| Type | To open |
| --- | --- |
| `gopher://chate.io/1`, a Gemini address or a NomadNet destination | That page |
| `!technology` or `!technology@lemmy.world` | A Lemmy community |
| `@user` or `@user@server` | A Mastodon account |
| `#tag` | A Mastodon tag, or a Lobsters tag while reading Lobsters |
| A server name while reading Lemmy or Mastodon | That server |
| `Lemmy / lemmy.world / All` | A location copied from the field |
| An `https://` address | A choice between **Subscribe** and **Open in browser**. Nothing is sent before you choose. |
| Other words | A Hacker News search, or the filter in the library |

**Menu** holds **Accounts**, **Previews**, **Samples** and **Shortcuts**.

## Reading

- Try `gopher://chate.io/1` for the live site. A type 7 search prompts for terms.
- Type a public HTTP(S) feed address and choose **Subscribe**. **Open in browser** hands it to a connected Firefox or Nyxt bridge, falling back to the clipboard. Folio shows the publisher’s text and offers [previews](#images-and-links) where available.
- Choose a subscription under **Feeds and places** to see only its entries. **Manage** refreshes or removes it. Feed entries have read flags. **Bookmark** keeps an address. **Save** keeps the displayed revision, even after a refresh or unsubscribe.
- Click **Online** to work offline. New requests and browser launches are blocked. A cancelled subprocess can run to its deadline, but its reply is discarded.
- **Clip** previews the Markdown that **Write to Notes** publishes under `Clippings/Smallweb/` in the configured Workbench Notes directory. The default is `~/Documents/SilverBulletAiMemory/`. Each clip has a new filename.
- **Inspect** opens the native object inspector on the current document. The articles use the same retained text layout and link hit testing as Handbook.

| Key | Action |
| --- | --- |
| Ctrl+L | Select the address |
| `s` / `w` | Show or hide Sources / the list beside the reader |
| `h` / `l` | Index / reader |
| `/` | Filter the library |
| `j` / `k`, then Enter | Select and open |
| `f`, number, Enter | Follow a numbered link |
| Alt+Left / Alt+Right | Back / forward with scroll position |
| `u` / `b` | Toggle read / saved |
| `c` / `i` | Preview a clip / inspect |
| `r` | Reload |
| `?` / Escape | Help / cancel, or return to the index |

## Images and links

Choose **Menu → Previews**. Try the Pine Ridge sample offline.

- **Inline** displays local images, already loaded previews and link summaries supplied with public posts.
- **Ask first** folds these details. Choose **Show image details** or **Show link details** to reveal one.
- **Text only** keeps the links and available image descriptions. **Clear downloaded previews** drops this window’s six most recent downloads.

A feed image, an image enclosure or a public link can offer **Load image** or **Preview link**. Review the destination in **Load once?** before connecting. The site sees your network address. Plain HTTP is unencrypted. Folio sends no account credentials, cookies or referrer. A linked thumbnail needs separate approval. A reveal behind a content warning also leaves downloads up to you.

Folio accepts up to 4 MiB per response and 4,194,304 decoded pixels. It reads PNG locally. JPEG, WebP and the first frame of a GIF need `ffmpeg` on the desktop. Link previews read the first 128 KiB for a title, description and optional image address. Folio runs no page scripts. Cross-origin redirects, unsupported files and oversize responses leave the original link available. Offline mode keeps loaded previews available until cleared or evicted.

## Reading accounts

Choose **Menu → Accounts**. Public browsing works without a login. Each service has its own connection in this window. Personal lists are separate from Inbox, search, history, public saves, Notes, Inspector and Agent Desk. They show plain text and available descriptions. They never load remote previews.

| Service | How to read |
| --- | --- |
| Mastodon | Check the server and choose **Continue**. Approve read access in your browser and paste the code within ten minutes. **Home** shows up to 20 posts. Folio uses OAuth with S256 PKCE, `read:statuses` and `profile` (or `read:accounts` on older servers). |
| Lemmy | Verify the v3 server first. Supply your username or email, password and optional one-time code. **Subscribed** shows up to 20 recent posts. The server can issue a write-capable token. Folio only reads with it. |
| Lobsters | Sign in to Lobsters in the browser. Copy the personal RSS address with your tag filters. Use **Connect** and paste it in the masked field. Confirm the server name. |
| RSS / Atom | Use **Connect** for a private HTTPS subscription URL. Keep it out of the address bar. The latest 30 entries are available. Both private feed options reject redirects. |
| Hacker News | Sign in on the website. **Reply in browser** takes you to the thread for voting or replying, keeping your reading position in Folio. Browser cookies stay there. Lobsters discussions also offer this shortcut. |
| Gemini | Visit as a guest and verify the server key. If the capsule requests a certificate, check the precise address and enter the absolute path to an owner-only regular PEM file (for example mode 0600, no symlink). Put the certificate first, then its matching unencrypted private key. **Use once** identifies you for that request only. The response stays private and cannot redirect. |
| Gopher and NomadNet | Browse as a guest. |

**Paste** leaves your system clipboard unchanged. Use **Refresh** to check for new entries. **Public** returns to your previous document. **Switch** replaces a connection after the new list loads. **Disconnect** clears that service locally. Revoke grants separately on the service website. Closing Folio ends all connections. They also expire after eight hours or earlier if the server expires or rejects a token. A failed login may mean the server lacks the required API, scopes or browser approval flow. You can still read public sources.

## Hacker News

In the full desktop choose **Sources → Hacker News**, run `OPEN-HACKER-NEWS` or call
`(generix.folio-hn:open-hacker-news :feed :best)`. All three open the same Folio
window. The HN source ships inside `generix/smallweb` under [hn/](hn/).
Existing Listener calls through `generix.hacker-news:open-hacker-news` still
work via a package nickname, including `:feed`, `:backend`, `*hn-backend*`
and custom filter predicates. For an offline demo, pass a fresh
`(make-instance 'generix.folio-hn:mock-hn-backend)` while Folio is Online.
The fixture makes no requests to HN. Selecting Offline blocks even fixture requests.

Browsing is read-only. Choose **Top**, **Best**, **New**, **Ask**, **Show** or
**Jobs** from the **Show** menu, or press `/`, type a query and press Enter.
Folio loads up to 30 stories per request. The list honors `*hn-mute-domains*` and `*hn-boost-predicates*`.
Public lists never subscribe you to a feed or add to Unread. Highlighting
another story leaves the open discussion in place until you click or press Enter.

- **Story** shows matching feed text, submitted text or a link to the publisher.
- **Discussion** uses the full reader width for up to 120 loaded replies, through depth eight. Press `w` or `s` to give replies more room. **Submitter** looks up the poster.
- The buttons above the reader act on the post. The words on the selected reply act on that reply. **Profile** looks up its author. A narrow window shows the words that fit, and the keys below reach the rest.
- **Source** offers the HN permalink, the default browser, and Folio’s Firefox / Nyxt handoff.
- **Save** above the reader keeps the submission, including available self-text. **Save** on a reply keeps that comment with its ancestor chain. Open either through **Saved posts** or **Saved replies** in the **Show** menu, or through **Saved** in the library, even offline. A save does not archive a linked website or the whole thread.
- **Clip** previews exactly what goes into a new file in `Clippings/HN/`. **Agent** explicitly sends the selected typed object to Agent Desk.

| Key | Action in Hacker News |
| --- | --- |
| `/` | Search or go to a location |
| `1` to `6` | The lists numbered in the **Show** menu |
| `h` / `l` | Index / discussion |
| Tab | Switch between the list and the discussion |
| `j` / `k` | Move in the focused pane |
| Enter | Open highlighted story or fold selected reply |
| `z` / `Z` | Fold one reply or toggle all |
| `n` / `p` | Next / previous top-level reply |
| `f` | Boosted Only in the list, numbered links in Story |
| `m` | Load more, on Lobsters, Lemmy and Mastodon |
| `r` | Reload focused pane |
| `o` / `O` | Open the article / discussion in the default browser |
| `b` / `B` | Save submission / save selected reply |
| `c` / `i` / `a` | Clip / inspect / send the selected reply to Agent Desk, or the post while replies load |
| `P` | Look up the author of the selected reply (Hacker News) |
| `v` / `V` | Show a reply behind a warning / its media (Mastodon) |

### Import and recovery

First use reads `~/.local/share/generix/hn-state.sexp` and validates its version,
read IDs, seen counts and saved submissions. Folio atomically commits its own
`$XDG_DATA_HOME/generix/smallweb/hacker-news.json` (default data root
`~/.local/share`). A valid empty file imports as empty. A missing legacy file
requires no import. A malformed file stops the operation and remains available
for recovery. A completed import wins on later launches. Back up the files
before attempting any manual recovery.

Folio is the only writer. It leaves the original file unchanged. If the new
store becomes unreadable, restore it from a backup to recover newer saves.
Reimporting the original cannot recover replies saved in Folio. The old
window, its launcher switch and its Lisp window controls have been retired.

## Lobsters and matching articles

Choose **Sources → Lobsters**. Use **Hottest**, **Newest** or **Active**, or
press `/`, enter one tag such as `#lisp` or `c++` and press Enter. **Load
25 more** at the end of the list, or `m`, adds the next page of the same feed or tag.
Folio limits browsing to 100 pages per list. Press `r` to retry a failed request after any rate limit clears.
This list stays public. Use [Accounts](#reading-accounts) for personal RSS. Highlighting a row does no network I/O.

Open a submission to read its full-width discussion. The list and discussion
share the HN navigation keys above. In Lobsters, `1`, `2` and `3` select
the public lists and `4` and `5` open saved submissions and replies.
Folio displays up to 120 rows through depth eight. Deleted replies and
missing parents keep their place. Reopening a saved reply offline includes
its parent chain. Lobsters snapshots, read IDs and last-seen counts live
in `lobsters.json` beside the HN store. **Clip** previews a file under
`Clippings/Lobsters/`.

When a feed entry and a submission, or multiple submissions, link to the
same public article, choose **Feed**, **HN**, **Lobsters**, **Lemmy** or **Mastodon** in the **Also in**
row above the replies. A number gives the reply count. A parenthesized number opens a
choice of several submissions on that network. Each thread keeps its own
selection, folds, scroll position, score, read flag and saves. Opening
**Feed** marks the entry read. **Story** can show the same locally available
article text without leaving the submission or changing the feed's read flag.

Matching uses the window's recent public lists and discussions plus local
RSS or Atom entries with an article link. It makes no search or DNS requests.
Only the scheme and hostname case and default port are normalized. Paths,
query order and fragments stay intact. Titles are never used as keys.
To dismiss a false match, use **Source → Separate this submission**.
Folio records the submission ID in `separate.json`. Choose **Restore article
matches** on the same submission to undo it.

## Lemmy communities

Choose **Sources → Lemmy** and enter a server name such as `lemmy.world`.
Folio supports public HTTPS servers running [Lemmy 0.19 (API v3)](https://join-lemmy.org/docs/contributors/09-api-v4.html).
Press `/` and type `!technology` for a community on that server or
`!technology@lemmy.world` for one hosted elsewhere. To change server later,
type its name in the same field. The browsing server must know the community. If access is restricted, try a
different public community. Use [Accounts](#reading-accounts) for Subscribed.

Use `1` for **Community**, `2` for **Local** or `3` for **All**, or choose from
the **Show** menu. The menu beside it sorts by **Hot**, **New**, **Active** or
**Top day**. **Load 25 more** (`m`) goes on for up to 100 pages. Highlighting sends no request. **Discussion**
names the browsing server. **Source** shows its local post address and the
original federated link. Public API requests go to the browsing server. Preview requests go to the destination you approve.
Folio asks for replies from every server the browsing server knows.
Up to 120 reply rows are displayed, through depth eight. Missing parents
appear as placeholders. Posts marked NSFW stay hidden until **Show content**.

**Add to Inbox** keeps a local copy of this community. Only the community
pages you load or refresh with `r` update it. **Local** and **All** never
fill **Unread**. The community then appears under **Lemmy** in Sources.
Open it there, even offline, and choose **Remove from Inbox** to drop it.
Folio keeps up to 100 recent posts per server and community in
`lemmy-inbox.json`, excluding NSFW and display-only responses. Removing
a community leaves read flags, **Saved** (`4`) and **Replies** (`5`) in
`lemmy.json`. Clips go to `Clippings/Lemmy/`. No action subscribes you on
a server or schedules automatic refreshes.

## Mastodon timelines and replies

Choose **Sources → Mastodon** and enter a public server such as `mastodon.social`.
Press `/` and type `@mastodon`, `@user@server` or `#opensource`.
The [account lookup](https://docs.joinmastodon.org/methods/accounts/) and
all other API requests go to the chosen server. It may require login for
[public timelines](https://docs.joinmastodon.org/methods/timelines/).
Folio reads public posts anonymously. Try another server or a public account
if a timeline is restricted.

Use `1` for **Local**, `2` for **Federated**, `3` for **Account** and `4` for
**Tag**. **Load 20 more** (`m`) adds older posts, up to 100 pages.
Boosts credit the person who shared the post. Open the original author's
posts with **Browse account**. **Earlier posts** and replies show the
[conversation](https://docs.joinmastodon.org/methods/statuses/) known to
the browsing server. Missing parents and incomplete replies are possible.

**Show content** and **Show** on a reply reveal individual warnings for this visit.
Snippets, agent handoffs and clips keep the warning in place of the body.
**Media** above the post shows descriptions and browser links. **Media** on a reply expands its attachments inline. **Load image** asks before contacting a media host. **Hide content** closes a sensitive post in Discussion.

**Add to Inbox** keeps up to 100 public posts by that account in
`mastodon-inbox.json`. Only account pages you load or refresh with `r`
update this copy. Boosts, sensitive posts and display-only results stay out.
The account then appears under **Mastodon** in Sources. Open it there, even
offline, and choose **Remove from Inbox** to drop it. No server follow
or polling is involved. **Saved** (`5`), **Replies** (`6`) and reading history
remain in `mastodon.json`. Clips go to `Clippings/Mastodon/`.

## Gopher art

Choose **Menu → Samples** and open **chate.io** under **Feeds and places** to see the local Chate Radio
menu. The live site has its own content at `gopher://chate.io/1`.
On artwork, compare **ANSI** with **Plain** for the same cells without color
or **Escapes** for visible control sequences. **Fit** keeps the picture
together on a narrow screen. Choose **80 cols** and scroll horizontally for
the regular font size. Press `f` to number the menu links.

Folio groups adjacent informational lines and uses the same 80-column grid
for styled text files and menu labels. It tries UTF-8 before CP437 on display
fields only. The reader handles SGR emphasis, 16, 256 and RGB colors,
DEC line drawing, cursor motion, overprinting, erasure and saved positions. Terminal queries,
title changes, clipboard commands and embedded hyperlink commands have no
effect. Link targets come from the menu fields. Saved copies retain the art.
Clips contain the resulting text.

A page can use up to 8,192 art rows and 65,536 control operations, including
the cost of clearing rows. The source view shows the first 8,192 characters
of each art block. Run `make test-smallweb` to exercise decoding, storage,
link hints, both window sizes and the idle and paint allocation checks.

## Network reader checks

Run `make test-folio-hn` for offline integration, migration, cancellation,
navigation and paint checks. The fixture captures are under `build/folio-*.png`.
Set `GENERIX_FOLIO_THEMES=1` for wide and narrow captures of every bundled theme.
Run `make test-folio-packages` to precompile, hot-load and roll back a private
copy of the complete `smallweb` package. Install desktop generation 021 or newer before using
live updates. An older one refuses the package and keeps its own Folio. A window
that is open during an update moves to the new version and starts from your last
local page. Connected accounts stay connected. Structures keep the layout of the
previous release, because a running image cannot change them.
`tests/folio-dock.lisp` checks this. A package reload
cannot remove an application already registered in an older desktop image.

## Runtime

The `generix/smallweb` ASDF system is included in `generix`. Gopher uses SBCL TCP sockets. Feed retrieval requires `curl`. These clients and Gemini accept public IPv4 endpoints with ASCII hostnames. Use public addresses without credentials or secret query strings. Feed URLs and links can appear in history and state. Gopher traffic is plaintext.

**Gemini** uses the optional `build/folio-tls` program. `make all` includes it when `pkg-config` detects OpenSSL 3 or newer. Build it separately with `make folio-tls`. On first contact Folio compares certificate dates and identity and displays the SHA-256 public-key fingerprint. Verify it independently before trusting it. A changed key requires explicit replacement. The helper sends the request only on a connection with an approved key. Status 11 uses masked input. Prompt replies are excluded from stored history, clips and saved copies. For status 60, see [Reading accounts](#reading-accounts). Cross-capsule redirects are blocked.

**NomadNet** requires a running local shared Reticulum instance. Set `GENERIX_FOLIO_PYTHON` to the absolute Python interpreter with RNS installed before starting Generix. `GENERIX_FOLIO_INSTANCE` selects a local instance name (default `default`). If the instance has a configured RPC key, `GENERIX_FOLIO_RPC_KEY_FILE` can point to a private file containing its 64 hex digits. The one-shot helper creates an interface-free temporary configuration. It never reads the daemon’s identity or configures a radio. Enter a 32-hex-digit destination hash or `hash:/page/name.mu`. Micron support covers headings, anchors, emphasis, literals and page links. Contact links copy an address. Forms, attachments and sending messages are disabled.

## Local state and limits

`$XDG_DATA_HOME/generix/smallweb/` contains `library.json` and `gemini-pins.json`.
`$XDG_CACHE_HOME/generix/smallweb/cache.json` contains disposable decoded documents with validators, bounded to 64 MiB in most-recently-fetched order. There is one writer per desktop. JSON files use private permissions and same-directory replacement. Recover an unreadable library or pin file before making durable changes.

Refresh is manual. One worker handles requests per window. Folio keeps the latest queued list and detail requests, prioritizing the visible discussion. The feed reader supports UTF-8 RSS 2.0 and Atom with bounded XML, a limited HTML text extractor and XHTML links. It rejects DTDs, custom entities and oversized documents. The reader accepts Gopher types 0, 1 and 7 and browser links in type h. Binary documents, arbitrary HTML rendering and private-network origins are unsupported. These are the current limits of the [design investigation](../../docs/smallweb-reader-design.md).

Trusted local predicates run on the desktop when rebuilding the list. Keep them fast. Set `generix.smallweb:*smallweb-mute-predicates*` to a list of functions or names and `generix.smallweb:*smallweb-boost-predicates*` to an alist of labels and predicates. Each receives a document. Choose **Menu → Reapply filters** after editing a rule.

## Verification

`make test-smallweb` runs the headless Lisp suite and the Python transport fixtures. The tests use temporary profile directories and loopback connections. The Gemini fixture is skipped if the optional helper is unavailable. `make test-handbook` covers the shared widgets.

For optional Linux integration, run `python -IB tests/folio-mesh.py` with RNS 1.6.2 installed. This starts an isolated, randomly named local instance without radio interfaces and requests a Micron page anonymously. The test covers local routing only.
