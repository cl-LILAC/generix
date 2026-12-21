# Folio Networks

**Hacker News, Lobsters and Lemmy now open in Folio.** The [native reader guide](../apps/smallweb/README.md#lobsters-and-matching-articles) covers matching, offline saves and switching discussions. The [interactive prototype](../concepts/folio-networks.html) uses fictional, session-only data. Mastodon remains a proposal.

## Try the reading loop

1. Start on **A packet from Pine Ridge**. Fold the first reply, switch from Hacker News to Lobsters and Lemmy, then return. The branch stays folded. Open **Story** to read the local article and **Source** to see the link behind the match.
2. Save one reply using its bookmark. Open **Saved → Comments** and return to that reply in context. A story save and a reply save are separate actions.
3. Choose **Lemmy → Community**. Add the radio community with the inbox button. In **Mastodon → Federated**, open the storm report and reveal the content warning. Use **Browse account** and the inbox button to add one author. Under **Local**, change the browsing instance and compare the list. Check **Inbox → Unread**.
4. Try **Radio & mesh**, the example of a local reading rule across sources. Narrow the window and use **Sources** and **List**. Toggle the moon for Charcoal.

## What stays predictable

- **Only RSS/Atom subscriptions and explicitly included accounts or communities add unread items.** Public lists and local searches never subscribe anyone. A local subscription does not follow an account on a server.
- **Each conversation has its own place.** Keep the selected source, instance, filter, sort, page, highlighted row, open story, active conversation, folds and scroll position. Highlighting a row does no I/O. On a small tile, Back returns to the same list position.
- **Article text has a source.** Show feed content, a self-post or a local copy. If only a link exists, show the submission and an explicit browser action. The sample Pine Ridge article comes from Field Signals. It is not evidence that every news link includes full text.
- **Read-only first.** Keep refresh manual. Allow local saves, filters, Notes previews and explicit agent handoff. Defer server logins, posting, voting, direct messages, notifications and unattended polling. Opening one thread should only contact its chosen provider.

## First milestone — Hacker News inside Folio

The migration is complete in source. Folio owns the models, transport, widgets and local state in [apps/smallweb/hn](../apps/smallweb/hn). There is one reader, one session poller and one installable package.

### One offline thread

The [fixture](../tests/test-folio-hn.lisp) opens a discussion, folds a branch, changes sources and reopens a saved reply offline with its parents. Highlighting a row does no I/O. Story and reply saves are independent. Typed HN objects remain available to Inspect and Agent Desk.

### Live browsing

The [provider](../apps/smallweb/hn/provider.lisp) uses separate list and detail request identities. The Folio worker prioritizes the visible thread and ignores superseded work. Top, Best, New, Ask, Show, Jobs, search and profiles use the [checked backend](../apps/smallweb/hn/backends.lisp). Story link hints and list filtering share `f` according to focus. Offline mode blocks both browser routes.

### Data and launcher transition

[Import](../apps/smallweb/hn/store.lisp) validates v1 snapshots and atomically publishes scoped IDs, read flags and counts. The original file stays untouched. A completed Folio store takes precedence. The desktop command and the compatible Lisp entry point preserve feed and backend selection. Rolling back the whole desktop to a pre-Folio generation leaves the JSON data on disk.

## Second milestone — Lobsters and matching articles

The [read-only provider](../apps/smallweb/hn/lobsters.lisp) supports Hottest, Newest, Active, tags, pagination and nested replies. It uses the [listing routes](https://github.com/lobsters/lobsters/blob/main/config/routes.rb) and [story replies](https://github.com/lobsters/lobsters/blob/main/app/controllers/stories_controller.rb) with Folio's checked HTTPS transport. [Fixtures](../tests/fixtures/folio-lobsters/) cover deleted and missing parents, cycles, empty threads, pagination and rate limits.

The [article matcher](../apps/smallweb/hn/matches.lisp) compares public HTTP(S) article links already encountered locally. Scheme and host case and default ports are normalized. Paths, query order and fragments stay intact. **Source → Separate this submission** dismisses an incorrect match and **Restore article matches** reverses the decision.

The [reading loop test](../tests/folio-lobsters.lisp) links one RSS entry, one HN submission and one Lobsters submission, switches between the folded discussions and reopens a saved reply offline. Selection, scroll, scores, read flags and replies stay independent. Two identical titles with different URLs remain separate.

## Third milestone — Lemmy communities

The [public Lemmy 0.19 provider](../apps/smallweb/hn/lemmy.lisp) uses [API v3](https://join-lemmy.org/docs/contributors/09-api-v4.html). Choose a server, community, sort and page in [Folio](../apps/smallweb/README.md#lemmy-communities). Community, Local and All use the selected server. Folio checks both the server-local ID and original federated URL before attaching replies. Posts marked NSFW require an explicit reveal.

[Local communities](../apps/smallweb/hn/communities.lisp) update Inbox and Unread only when explicitly included. Removing a community leaves saved copies intact. The [v3 fixtures](../tests/fixtures/folio-lemmy/v3/) and [reader tests](../tests/folio-lemmy.lisp) exercise reused IDs on two servers, duplicate federated posts, missing parents, inaccessible communities, unsupported versions and offline removal.

## Subsequent milestones

### 4 · Mastodon timelines and replies

Begin with public accounts, tags, Local and Federated timelines. Render the original author, boost attribution, content warnings, optional alt text and replies. Collapse sensitive content by default, including in snippets and clip previews. Keep attached media opt-in.

Some instances restrict [public timelines](https://docs.joinmastodon.org/methods/timelines/). Show an unavailable or login-required state. Label incomplete [conversation context](https://docs.joinmastodon.org/methods/statuses/) honestly. Test deleted posts, duplicate boosts, unavailable parents and warning state across navigation.

**Ready when** a public account can be added locally without logging in, restricted servers fail visibly, and browsing the fediverse never floods Unread. Evaluate other compatible services individually. [ActivityPub](https://www.w3.org/TR/activitypub/#conformance) permits federation and client APIs to be implemented independently.

## Release checks for every stage

- Use the checked destination and bounded transport in [transport.lisp](../apps/smallweb/transport.lisp) as the baseline. Apply the same checks to paging URLs and redirects. Bound bytes, page counts, nesting and total time. Honor rate limits and cache restrictions. Render remote markup as inert text and validated links.
- Keep private data out of automatic persistence, Notes and agent packets. Preview the exact source and selected reply before clipping. Explicitly distinguish a saved excerpt, a saved reply and a snapshot of loaded comments.
- Retain Gopher, Gemini, NomadNet and RSS/Atom behavior. Run `make test-smallweb`, `make test-folio-hn`, `make test-handbook` and `make test-ui-toolkit`, plus `make test-folio-packages`. Exercise both light and dark themes at narrow and wide sizes.
- Measure 4,096 idle session steps with zero allocation, repaint or upload and 60 warmed paints with zero allocation. Verify a large collapsed thread after resizing and changing fonts. Keep screenshots and fixture results with each change.
