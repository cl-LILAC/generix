# Folio Networks

**Bring Hacker News into Folio first.** Keep the standalone reader available until its users can switch without losing saved stories, keyboard habits or comment history. Prove the same discussion view works with Lobsters before adding the two federated services.

The [interactive prototype](../concepts/folio-networks.html) uses fictional, session-only data. This plan was prepared on 20 December 2026 against Generix `a59358c`. The [native Phase 1 guide](../apps/smallweb/README.md#hacker-news) covers browsing, offline saves, migration and rollback. Later milestones remain proposals.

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

### Change 1 · One offline thread

Add an optional integration system in [generix.asd](../generix.asd) that depends on both existing systems. Let Folio register sources through a small interface. Keep `generix/smallweb` loadable alone. Start with the existing [mock HN backend](../apps/hacker-news/backends.lisp), one Top list and one discussion. This first change can be reviewed with networking disabled.

- In [reader.lisp](../apps/smallweb/reader.lisp), add a collapsible source list and preserve the current reader as the Story pane. Extend `location` so Back can restore list state as well as a document offset.
- Extract the retained rows and tree from [hacker-news.lisp](../apps/hacker-news/hacker-news.lisp) behind a small presentation interface. Preserve typed HN objects for Inspect and agent context. Reuse [rich text](../lisp/ui-rich-text.lisp) for paragraphs and links. Keep the original HN window working against the same code.
- Keep a source post, an external article and a comment distinct. Store provider, instance, item ID and parent ID. Use a separate article URL index to find related posts. Raw network IDs stay opaque strings at the shared boundary.

**Ready when** a headless test opens a fixture story, folds a branch, visits a feed, returns to the same reply and saves it. Opening the saved reply offline must restore its parent context with zero network calls. Ship no launcher change in this step.

### Change 2 · Live browsing and parity

Wrap [HN’s existing operations](../apps/hacker-news/protocol.lisp) for listings, comments, users and search. Keep source-specific capabilities. Folio’s address fetch/decode path continues to serve feeds and small-web pages. Add typed list and thread results instead of passing them to `remember` as feed batches.

- Extend the [Folio controller](../apps/smallweb/folio.lisp) with independent request identities for list and detail. Check window lifetime, source, instance, item and generation for successes and failures. Keep one bounded queue initially and prioritize a visible thread. Cancel or discard superseded work on navigation, close and offline mode.
- Retain Algolia and Firebase behavior, search, Top, Best, New, Ask, Show, saved stories, comment deltas, mute and boost rules. Jobs is a proposed addition using the [HN job listing](https://github.com/HackerNews/API#ask-show-and-job-stories). Hide it until the backend implements it.
- Keep `j/k`, `b`, `c` and `i`. Route tree navigation and folding to the focused discussion. Resolve the existing `f` conflict by keeping link hints in Story and Boosted Only in the HN list. Preserve the default-browser option used by HN alongside Folio’s browser bridges. Offline blocks both.

**Ready when** rapid source changes, delayed errors, duplicate opens, partial trees, closed windows and malformed replies cannot change the wrong pane. Compare saved, search, clip, agent and browser actions against the standalone app.

### Change 3 · Data and launcher transition

The [HN store](../apps/hacker-news/state.lisp) contains numeric read IDs, saved story snapshots and last-seen comment counts. The [Folio library](../apps/smallweb/library.lisp) uses versioned JSON and a separate disposable cache. Keep a single writer for HN data while both windows are available.

1. Rehearse import on copies of `~/.local/share/generix/hn-state.sexp` and Folio’s `library.json`. Distinguish missing, invalid and empty input. The current HN loader can return empty state after an error. Never mark that as a successful migration.
2. Namespace HN IDs. Validate counts, saved text and deltas, then atomically publish a versioned import with a completion marker. Re-running it must avoid duplicates and preserve newer edits. Leave both original stores recoverable. Test a restart after interruption.
3. Keep `OPEN-HACKER-NEWS` and the Lisp entry point, including feed and backend selection. Route them to Folio only after parity and import tests pass. Then remove the duplicate menu entry. Keep a reversible launcher switch through the transition. Rollback reopens the original store and retains new Folio saves for recovery.

## Subsequent milestones

### 2 · Lobsters and matching articles

Start with Hottest, Newest, Active, tags and a single nested thread. The project exposes [JSON listing routes](https://github.com/lobsters/lobsters/blob/main/config/routes.rb) and [story replies](https://github.com/lobsters/lobsters/blob/main/app/controllers/stories_controller.rb). Capture fixtures for deleted parents, empty threads, pagination and rate limits before enabling live requests.

Match only public HTTP(S) article targets already seen locally. Normalize scheme and host case and default ports. Keep paths, query order and fragments intact initially. Never match by title alone. Distinct posts retain scores, read flags, saved replies and comment trees. Provide a way to dismiss an incorrect match.

**Ready when** one feed entry, one HN submission and one Lobsters submission can share a story while each discussion preserves independent selection and folds. Two similar titles with different URLs must remain separate.

### 3 · Lemmy communities

Choose a browsing instance and a community explicitly. Support Community, Local and All, with server-supported sorting and pagination. Preserve both the browsing instance’s local ID and the original federated URL. Scope local IDs to the instance. Show which server supplied the conversation.

Use the [Lemmy API](https://join-lemmy.org/docs/contributors/04-api.html) with separate fixtures for supported [API versions](https://join-lemmy.org/docs/contributors/09-api-v4.html). Start with one supported version and explain unsupported servers. Test duplicate remote posts, missing parents, instance changes, NSFW labels and inaccessible communities.

**Ready when** switching between two servers with overlapping item IDs never mixes threads. Adding a community changes only the local inbox. Removing it leaves saved copies intact.

### 4 · Mastodon timelines and replies

Begin with public accounts, tags, Local and Federated timelines. Render the original author, boost attribution, content warnings, optional alt text and replies. Collapse sensitive content by default, including in snippets and clip previews. Keep attached media opt-in.

Some instances restrict [public timelines](https://docs.joinmastodon.org/methods/timelines/). Show an unavailable or login-required state. Label incomplete [conversation context](https://docs.joinmastodon.org/methods/statuses/) honestly. Test deleted posts, duplicate boosts, unavailable parents and warning state across navigation.

**Ready when** a public account can be added locally without logging in, restricted servers fail visibly, and browsing the fediverse never floods Unread. Evaluate other compatible services individually. [ActivityPub](https://www.w3.org/TR/activitypub/#conformance) permits federation and client APIs to be implemented independently.

## Release checks for every stage

- Use the checked destination and bounded transport in [transport.lisp](../apps/smallweb/transport.lisp) as the baseline. Apply the same checks to paging URLs and redirects. Bound bytes, page counts, nesting and total time. Honor rate limits and cache restrictions. Render remote markup as inert text and validated links.
- Keep private data out of automatic persistence, Notes and agent packets. Preview the exact source and selected reply before clipping. Explicitly distinguish a saved excerpt, a saved reply and a snapshot of loaded comments.
- Retain Gopher, Gemini, NomadNet and RSS/Atom behavior. Run `make test-smallweb`, `make test-hacker-news`, `make test-handbook` and `make test-ui-toolkit`, plus a new offline integration suite. Exercise both light and dark themes at narrow and wide sizes.
- Measure 4,096 idle session steps with zero allocation, repaint or upload and 60 warmed paints with zero allocation. Verify a large collapsed thread after resizing and changing fonts. Keep screenshots and fixture results with each change.

**After Change 1, compare the same fixture in both windows.** If reading, folding and returning to a reply feel at least as good in Folio, proceed to live HN. Keep the standalone launcher until Change 3 passes.
