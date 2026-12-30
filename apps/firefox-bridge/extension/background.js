/* Generix Desktop Bridge — Firefox persistent background script (v1.4.0).
 * Keeps a native messaging channel open to generix-firefox-host.py, pushes
 * debounced tab/bookmark/history snapshots to Generix Meta-Run, applies live
 * Generix theme palettes (and caches them for content.js / newtab.html),
 * displays live tab count on the toolbar badge, and handles both Generix
 * outbound commands and built-in Vimium+ content script actions.
 */

const HOST_NAME = "generix_browser_bridge";
const SNAPSHOT_DEBOUNCE_MS = 120;
const MAX_BOOKMARKS = 150;
const MAX_HISTORY = 100;
const MAX_EXCERPT = 4000;

let nativePort = null;
let reconnectTimer = null;
let reconnectDelayMs = 1000;
let snapshotTimer = null;

const bridgeState = {
  connected: false,
  lastError: null,
  lastPushAt: null,
  lastThemeName: null,
  lastThemeColors: null,
  tabCount: 0,
};

function scheduleReconnect() {
  if (reconnectTimer !== null) return;
  const delay = reconnectDelayMs;
  reconnectDelayMs = Math.min(reconnectDelayMs * 2, 15000);
  reconnectTimer = setTimeout(() => {
    reconnectTimer = null;
    connectNativeHost();
  }, delay);
}

function postNative(message) {
  if (!nativePort) return false;
  try {
    nativePort.postMessage(message);
    return true;
  } catch (err) {
    bridgeState.connected = false;
    bridgeState.lastError = String(err);
    nativePort = null;
    scheduleReconnect();
    return false;
  }
}

function updateToolbarBadge(count) {
  if (!browser.browserAction) return;
  try {
    const text = count > 0 ? String(count) : "";
    browser.browserAction.setBadgeText({ text });
    const colors = bridgeState.lastThemeColors || {};
    const bg = colors.tab_line || colors.icons_attention || "#D44D28";
    const fg = colors.popup_highlight_text || "#FDFBF5";
    browser.browserAction.setBadgeBackgroundColor({ color: bg });
    if (browser.browserAction.setBadgeTextColor) {
      browser.browserAction.setBadgeTextColor({ color: fg });
    }
  } catch (_) {
    // Ignore badge errors during startup/shutdown.
  }
}

async function broadcastThemeToTabs(colors, themeName) {
  try {
    const tabs = await browser.tabs.query({});
    for (const tab of tabs) {
      if (tab.id !== undefined) {
        browser.tabs
          .sendMessage(tab.id, {
            type: "generix-theme",
            colors,
            themeName,
          })
          .catch(() => {});
      }
    }
  } catch (_) {
    // Ignore broadcast failures on privileged tabs.
  }
}

async function collectTabs() {
  const [tabs, lastWin] = await Promise.all([
    browser.tabs.query({}),
    browser.windows.getLastFocused().catch(() => null),
  ]);
  let activeId = null;
  const rows = [];
  for (const tab of tabs) {
    if (tab.id === undefined || tab.id === browser.tabs.TAB_ID_NONE) continue;
    const isFocusedWinActive =
      tab.active && (!lastWin || tab.windowId === lastWin.id);
    if (isFocusedWinActive && activeId === null) {
      activeId = String(tab.id);
    }
    rows.push({
      id: String(tab.id),
      windowId: String(tab.windowId),
      title: tab.title || tab.url || "Untitled",
      url: tab.url || "",
      active: Boolean(tab.active),
      pinned: Boolean(tab.pinned),
      audible: Boolean(tab.audible),
      muted: Boolean(tab.mutedInfo && tab.mutedInfo.muted),
      loading: tab.status === "loading",
      excerpt: "",
    });
  }
  if (activeId === null) {
    const fallback = tabs.find((t) => t.active && t.id !== undefined);
    if (fallback) activeId = String(fallback.id);
  }
  bridgeState.tabCount = rows.length;
  updateToolbarBadge(rows.length);
  return { activeId, tabs: rows };
}

async function collectBookmarks() {
  if (!browser.bookmarks || !browser.bookmarks.getRecent) return [];
  try {
    const items = await browser.bookmarks.getRecent(MAX_BOOKMARKS);
    return items
      .filter((b) => b.url && /^https?:\/\//i.test(b.url))
      .map((b) => ({
        id: String(b.id),
        title: b.title || b.url,
        url: b.url,
      }));
  } catch (_) {
    return [];
  }
}

async function collectHistory() {
  if (!browser.history || !browser.history.search) return [];
  try {
    const items = await browser.history.search({
      text: "",
      maxResults: MAX_HISTORY,
      startTime: Date.now() - 30 * 24 * 60 * 60 * 1000,
    });
    return items
      .filter((h) => h.url && /^https?:\/\//i.test(h.url))
      .map((h) => ({
        id: String(h.id || h.url),
        title: h.title || h.url,
        url: h.url,
      }));
  } catch (_) {
    return [];
  }
}

async function buildSnapshot() {
  const [{ activeId, tabs }, bookmarks, history] = await Promise.all([
    collectTabs(),
    collectBookmarks(),
    collectHistory(),
  ]);
  return { activeId, tabs, bookmarks, history };
}

async function pushSnapshotNow() {
  if (!bridgeState.connected) return false;
  try {
    const snap = await buildSnapshot();
    const ok = postNative({ type: "event", event: "snapshot", ...snap });
    if (ok) bridgeState.lastPushAt = Date.now();
    return ok;
  } catch (err) {
    bridgeState.lastError = String(err);
    return false;
  }
}

function scheduleSnapshot() {
  if (snapshotTimer !== null) clearTimeout(snapshotTimer);
  snapshotTimer = setTimeout(async () => {
    snapshotTimer = null;
    if (bridgeState.connected) {
      await pushSnapshotNow();
    } else {
      await collectTabs().catch(() => {});
    }
  }, SNAPSHOT_DEBOUNCE_MS);
}

async function getTargetTab(tabId) {
  if (tabId !== null && tabId !== undefined && tabId !== "") {
    const numericId = Number(tabId);
    if (Number.isFinite(numericId)) {
      const found = await browser.tabs.get(numericId).catch(() => null);
      if (found) return found;
    }
  }
  const activeTabs = await browser.tabs.query({
    active: true,
    lastFocusedWindow: true,
  });
  return (
    activeTabs[0] || (await browser.tabs.query({ active: true }))[0] || null
  );
}

async function extractTabRow(tabId) {
  const tab = await getTargetTab(tabId);
  if (!tab) return null;

  let excerpt = "";
  if (tab.url && /^https?:\/\//i.test(tab.url)) {
    try {
      const results = await browser.tabs.executeScript(tab.id, {
        code: `(function() {
          try {
            var sel = window.getSelection && window.getSelection().toString().trim();
            if (sel) return sel.slice(0, ${MAX_EXCERPT});
            var root = document.querySelector('article, main, [role="main"]') || document.body;
            var txt = root ? (root.innerText || root.textContent || '') : '';
            return txt.replace(/\\s+/g, ' ').trim().slice(0, ${MAX_EXCERPT});
          } catch (e) { return ''; }
        })()`,
      });
      if (Array.isArray(results) && typeof results[0] === "string") {
        excerpt = results[0];
      }
    } catch (_) {
      excerpt = "";
    }
  }

  return {
    id: String(tab.id),
    windowId: String(tab.windowId),
    title: tab.title || tab.url || "Untitled",
    url: tab.url || "",
    mode: tab.pinned ? "pinned" : "tab",
    excerpt,
  };
}

async function pushTabAction(eventName, tabId = null) {
  const row = await extractTabRow(tabId);
  if (!row) return false;
  return postNative({ type: "event", event: eventName, row });
}

async function focusTabByIndex(index1Based) {
  const idx = Number(index1Based);
  if (!Number.isInteger(idx) || idx < 1) {
    return { ok: false, error: "invalid-tab-index" };
  }
  const win = await browser.windows.getLastFocused({ populate: true });
  const tabs = (win && win.tabs) || [];
  if (tabs.length === 0) return { ok: false, error: "no-tabs" };
  const target = tabs[Math.min(idx - 1, tabs.length - 1)];
  await browser.tabs.update(target.id, { active: true });
  scheduleSnapshot();
  return {
    ok: true,
    title: target.title || target.url || "",
    windowId: String(target.windowId ?? ""),
  };
}

async function stepTab(direction) {
  const win = await browser.windows.getLastFocused({ populate: true });
  const tabs = (win && win.tabs) || [];
  if (tabs.length === 0) return { ok: false, error: "no-tabs" };
  const curIdx = Math.max(
    0,
    tabs.findIndex((t) => t.active)
  );
  const delta = direction === "prev" ? -1 : 1;
  const nextTab = tabs[(curIdx + delta + tabs.length) % tabs.length];
  await browser.tabs.update(nextTab.id, { active: true });
  scheduleSnapshot();
  return {
    ok: true,
    title: nextTab.title || nextTab.url || "",
    windowId: String(nextTab.windowId ?? ""),
  };
}

async function reopenLastClosedTab() {
  if (!browser.sessions || !browser.sessions.getRecentlyClosed) {
    return { ok: false, error: "sessions-unavailable" };
  }
  const closed = await browser.sessions.getRecentlyClosed({ maxResults: 1 });
  if (!closed || closed.length === 0) {
    return { ok: false, error: "nothing-to-reopen" };
  }
  const entry = closed[0];
  const sessionId =
    (entry.tab && entry.tab.sessionId) ||
    (entry.window && entry.window.sessionId);
  if (!sessionId) return { ok: false, error: "missing-session-id" };
  const restored = await browser.sessions.restore(sessionId);
  const tab =
    (restored && restored.tab) ||
    (restored && restored.window && restored.window.tabs && restored.window.tabs[0]);
  scheduleSnapshot();
  return {
    ok: true,
    id: String((tab && tab.id) ?? ""),
    title: (tab && (tab.title || tab.url)) || "",
  };
}

async function findYtmTab() {
  const tabs = await browser.tabs.query({ url: "*://music.youtube.com/*" });
  if (!tabs || tabs.length === 0) return null;
  return (
    tabs.find((t) => t.audible) ||
    tabs.find((t) => t.active) ||
    tabs[0]
  );
}

async function queryYtmLike(toggle) {
  const tab = await findYtmTab();
  if (!tab || tab.id === undefined) return "unavailable";
  try {
    const results = await browser.tabs.executeScript(tab.id, {
      code: `(function(doToggle) {
        try {
          var selectors = [
            'ytmusic-player-bar ytmusic-like-button-renderer #button-shape-like button[aria-pressed]',
            'ytmusic-player-bar ytmusic-like-button-renderer .like button[aria-pressed]',
            'ytmusic-player-bar #like-button[aria-pressed]'
          ];
          var btn = null;
          for (var i = 0; i < selectors.length; i++) {
            btn = document.querySelector(selectors[i]);
            if (btn) break;
          }
          if (!btn) {
            var all = document.querySelectorAll('ytmusic-player-bar ytmusic-like-button-renderer button[aria-pressed]');
            for (var j = 0; j < all.length; j++) {
              var lbl = (all[j].getAttribute('aria-label') || '').toLowerCase();
              if (lbl.indexOf('like') !== -1 && lbl.indexOf('dislike') === -1) {
                btn = all[j];
                break;
              }
            }
            if (!btn && all.length >= 2) {
              var secondLbl = (all[1].getAttribute('aria-label') || '').toLowerCase();
              if (secondLbl.indexOf('dislike') === -1) btn = all[1];
            }
          }
          if (!btn) return 'unavailable';
          var pressed = btn.getAttribute('aria-pressed') === 'true';
          if (doToggle) {
            btn.click();
            return pressed ? 'unliked' : 'liked';
          }
          return pressed ? 'liked' : 'unliked';
        } catch (e) {
          return 'unavailable';
        }
      })(${Boolean(toggle)})`,
    });
    const state = Array.isArray(results) ? results[0] : null;
    if (state === "liked" || state === "unliked") return state;
    return "unavailable";
  } catch (_) {
    return "unavailable";
  }
}

async function detachTabToNewWindow(tabId = null, { allowSolo = false } = {}) {
  const tab = await getTargetTab(tabId);
  if (!tab) return { ok: false, error: "no-active-tab" };
  if (tab.windowId !== undefined) {
    const winTabs = await browser.tabs.query({ windowId: tab.windowId });
    if (winTabs.length <= 1) {
      if (allowSolo) {
        await browser.windows.update(tab.windowId, { focused: true }).catch(() => {});
        return {
          ok: true,
          title: tab.title || tab.url || "",
          windowId: String(tab.windowId),
        };
      }
      return {
        ok: false,
        error: "already-only-tab",
        title: tab.title || tab.url || "",
        windowId: String(tab.windowId),
      };
    }
  }
  const win = await browser.windows.create({ tabId: tab.id, focused: true });
  scheduleSnapshot();
  return {
    ok: true,
    title: tab.title || tab.url || "",
    windowId: String(win.id ?? ""),
  };
}

async function handleRequest(msg) {
  const reqId = msg.reqId;
  const op = msg.op;
  const reply = (payload) => postNative({ type: "response", reqId, ...payload });

  try {
    if (op === "snapshot") {
      const snap = await buildSnapshot();
      reply({ ok: true, ...snap });
      return;
    }

    if (op === "focus-tab") {
      const tabId = Number(msg.tabId);
      if (!Number.isFinite(tabId)) {
        reply({ ok: false, error: "invalid-tab-id" });
        return;
      }
      const tab = await browser.tabs.update(tabId, { active: true });
      const winId = tab.windowId;
      if (winId !== undefined) {
        await browser.windows.update(winId, { focused: true }).catch(() => {});
      }
      reply({
        ok: true,
        title: tab.title || tab.url || "",
        windowId: String(winId ?? ""),
      });
      scheduleSnapshot();
      return;
    }

    if (op === "close-tab") {
      const tab = await getTargetTab(msg.tabId ?? null);
      if (!tab) {
        reply({ ok: false, error: "invalid-tab-id" });
        return;
      }
      await browser.tabs.remove(tab.id);
      reply({ ok: true });
      scheduleSnapshot();
      return;
    }

    if (op === "open-url") {
      const url = typeof msg.url === "string" ? msg.url : "";
      if (!/^https?:\/\//i.test(url)) {
        reply({ ok: false, error: "invalid-url" });
        return;
      }
      const wins = await browser.windows.getAll({ windowTypes: ["normal"] });
      let tab;
      if (wins.length === 0) {
        const win = await browser.windows.create({ url, focused: true });
        tab = (win.tabs && win.tabs[0]) || { id: "", title: url, windowId: win.id };
      } else {
        const targetWin = wins.find((w) => w.focused) || wins[0];
        tab = await browser.tabs.create({
          windowId: targetWin.id,
          url,
          active: true,
        });
        await browser.windows.update(targetWin.id, { focused: true }).catch(() => {});
      }
      reply({
        ok: true,
        id: String(tab.id ?? ""),
        title: tab.title || url,
      });
      scheduleSnapshot();
      return;
    }

    if (op === "navigate-tab") {
      const url = typeof msg.url === "string" ? msg.url : "";
      if (!/^https?:\/\//i.test(url)) {
        reply({ ok: false, error: "invalid-url" });
        return;
      }
      const tab = await getTargetTab(msg.tabId ?? null);
      let updated;
      if (tab) {
        updated = await browser.tabs.update(tab.id, { url, active: true });
        await browser.windows.update(tab.windowId, { focused: true }).catch(() => {});
      } else {
        const win = await browser.windows.create({ url, focused: true });
        updated = (win.tabs && win.tabs[0]) || { id: "", title: url };
      }
      reply({
        ok: true,
        id: String(updated.id ?? ""),
        title: updated.title || url,
      });
      scheduleSnapshot();
      return;
    }

    if (op === "tab-step") {
      reply(await stepTab(msg.direction || "next"));
      return;
    }

    if (op === "focus-tab-index") {
      reply(await focusTabByIndex(msg.index));
      return;
    }

    if (op === "reopen-tab") {
      reply(await reopenLastClosedTab());
      return;
    }

    if (op === "history-step") {
      const tab = await getTargetTab(null);
      if (!tab) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      if (msg.direction === "forward") {
        await browser.tabs.goForward(tab.id);
      } else {
        await browser.tabs.goBack(tab.id);
      }
      reply({ ok: true });
      return;
    }

    if (op === "reload-tab") {
      const tab = await getTargetTab(null);
      if (!tab) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      await browser.tabs.reload(tab.id, {
        bypassCache: Boolean(msg.bypassCache),
      });
      reply({ ok: true });
      return;
    }

    if (op === "toggle-pin") {
      const tab = await getTargetTab(msg.tabId ?? null);
      if (!tab) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      await browser.tabs.update(tab.id, { pinned: !tab.pinned });
      reply({ ok: true });
      scheduleSnapshot();
      return;
    }

    if (op === "toggle-mute") {
      const tab = await getTargetTab(msg.tabId ?? null);
      if (!tab) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      const muted = Boolean(tab.mutedInfo && tab.mutedInfo.muted);
      await browser.tabs.update(tab.id, { muted: !muted });
      reply({ ok: true });
      scheduleSnapshot();
      return;
    }

    if (op === "duplicate-tab") {
      const tab = await getTargetTab(msg.tabId ?? null);
      if (!tab) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      await browser.tabs.duplicate(tab.id);
      reply({ ok: true });
      scheduleSnapshot();
      return;
    }

    if (op === "detach-tab") {
      reply(await detachTabToNewWindow(msg.tabId ?? null, { allowSolo: true }));
      return;
    }

    if (op === "splice-tab") {
      const row = await extractTabRow(msg.tabId ?? null);
      if (!row) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      reply({ ok: true, row });
      return;
    }

    if (op === "ytm-like-state" || op === "ytm-toggle-like") {
      const state = await queryYtmLike(op === "ytm-toggle-like");
      reply({ ok: true, state });
      return;
    }

    if (op === "sync-theme") {
      const colors = msg.colors;
      if (colors && typeof colors === "object" && Object.keys(colors).length > 0) {
        await browser.theme.update({ colors });
        bridgeState.lastThemeName = msg.themeName || "custom";
        bridgeState.lastThemeColors = colors;
        if (browser.storage && browser.storage.local) {
          browser.storage.local
            .set({
              generixTheme: {
                themeName: bridgeState.lastThemeName,
                colors,
              },
            })
            .catch(() => {});
        }
        updateToolbarBadge(bridgeState.tabCount);
        broadcastThemeToTabs(colors, bridgeState.lastThemeName);
      } else {
        await browser.theme.reset();
        bridgeState.lastThemeName = "default";
        bridgeState.lastThemeColors = null;
      }
      reply({ ok: true });
      return;
    }

    reply({ ok: false, error: `unknown-op:${op}` });
  } catch (err) {
    reply({ ok: false, error: String(err) });
  }
}

function connectNativeHost() {
  if (nativePort) return;
  try {
    const port = browser.runtime.connectNative(HOST_NAME);
    nativePort = port;
    bridgeState.connected = true;
    bridgeState.lastError = null;
    reconnectDelayMs = 1000;

    port.onMessage.addListener((msg) => {
      if (msg && msg.type === "request") {
        handleRequest(msg);
      }
    });

    port.onDisconnect.addListener(() => {
      const err = browser.runtime.lastError;
      bridgeState.connected = false;
      bridgeState.lastError = err ? err.message : "disconnected";
      if (nativePort === port) nativePort = null;
      scheduleReconnect();
    });

    postNative({
      type: "event",
      event: "hello",
      version: browser.runtime.getManifest().version,
    });
    pushSnapshotNow();
  } catch (err) {
    bridgeState.connected = false;
    bridgeState.lastError = String(err);
    nativePort = null;
    scheduleReconnect();
  }
}

// Live tab, window, and bookmark lifecycle listeners.
browser.tabs.onCreated.addListener(scheduleSnapshot);
browser.tabs.onRemoved.addListener(scheduleSnapshot);
browser.tabs.onActivated.addListener(scheduleSnapshot);
browser.tabs.onMoved.addListener(scheduleSnapshot);
browser.tabs.onAttached.addListener(scheduleSnapshot);
browser.tabs.onDetached.addListener(scheduleSnapshot);
browser.tabs.onUpdated.addListener((_tabId, changeInfo) => {
  if (
    changeInfo.title !== undefined ||
    changeInfo.url !== undefined ||
    changeInfo.pinned !== undefined ||
    changeInfo.audible !== undefined ||
    changeInfo.mutedInfo !== undefined ||
    changeInfo.status === "loading" ||
    changeInfo.status === "complete"
  ) {
    scheduleSnapshot();
  }
});
browser.windows.onFocusChanged.addListener((windowId) => {
  if (windowId !== browser.windows.WINDOW_ID_NONE) {
    scheduleSnapshot();
  }
});
if (browser.bookmarks) {
  browser.bookmarks.onCreated.addListener(scheduleSnapshot);
  browser.bookmarks.onRemoved.addListener(scheduleSnapshot);
  browser.bookmarks.onChanged.addListener(scheduleSnapshot);
  browser.bookmarks.onMoved.addListener(scheduleSnapshot);
}

// Keyboard shortcuts -> Generix actions.
if (browser.commands) {
  browser.commands.onCommand.addListener((command) => {
    if (
      command === "splice-workbench" ||
      command === "splice-notes" ||
      command === "present-agent" ||
      command === "inspect-tab"
    ) {
      pushTabAction(command);
    } else if (command === "detach-tab") {
      detachTabToNewWindow(null, { allowSolo: false });
    }
  });
}

// Popup, New Tab, and Vimium+ content script message channel.
browser.runtime.onMessage.addListener((msg, sender) => {
  if (!msg || typeof msg !== "object") return undefined;
  const senderTabId = sender && sender.tab ? sender.tab.id : null;

  if (msg.action === "get-status") {
    return Promise.resolve({ ...bridgeState });
  }
  if (msg.action === "get-newtab-data") {
    return Promise.all([collectTabs(), collectBookmarks()]).then(
      ([{ tabs }, bookmarks]) => ({
        connected: bridgeState.connected,
        themeName: bridgeState.lastThemeName,
        colors: bridgeState.lastThemeColors,
        tabCount: tabs.length,
        tabs: tabs.slice(0, 12),
        bookmarks: bookmarks.slice(0, 16),
      })
    );
  }
  if (msg.action === "sync-now") {
    if (!nativePort) connectNativeHost();
    return pushSnapshotNow().then((ok) => ({ ok, ...bridgeState }));
  }
  if (msg.action === "open-desk" || msg.action === "cycle-theme" || msg.action === "cycle-tab-bar") {
    const ok = postNative({ type: "event", event: msg.action });
    return Promise.resolve({ ok });
  }
  if (msg.action === "open-meta-run") {
    const ok = postNative({
      type: "event",
      event: "open-meta-run",
      mode: msg.mode || "open-new",
      prefill: msg.prefill || "",
    });
    return Promise.resolve({ ok });
  }
  if (msg.action === "set-clipboard") {
    const ok = postNative({
      type: "event",
      event: "set-clipboard",
      text: String(msg.text || ""),
    });
    return Promise.resolve({ ok });
  }
  if (msg.action === "open-link-tab") {
    const url = typeof msg.url === "string" ? msg.url : "";
    if (!/^https?:\/\//i.test(url)) return Promise.resolve({ ok: false });
    return browser.tabs
      .create({ url, active: msg.active !== false })
      .then(() => ({ ok: true }))
      .catch(() => ({ ok: false }));
  }
  if (msg.action === "focus-tab") {
    const tabId = Number(msg.tabId);
    if (!Number.isFinite(tabId)) return Promise.resolve({ ok: false });
    return browser.tabs
      .update(tabId, { active: true })
      .then((t) => browser.windows.update(t.windowId, { focused: true }).catch(() => {}))
      .then(() => ({ ok: true }))
      .catch(() => ({ ok: false }));
  }
  if (msg.action === "tab-step") {
    return stepTab(msg.direction || "next");
  }
  if (msg.action === "focus-tab-index") {
    return focusTabByIndex(msg.index);
  }
  if (msg.action === "close-tab") {
    return getTargetTab(senderTabId).then((t) =>
      t ? browser.tabs.remove(t.id).then(() => ({ ok: true })) : { ok: false }
    );
  }
  if (msg.action === "reopen-tab") {
    return reopenLastClosedTab();
  }
  if (msg.action === "reload-tab") {
    return getTargetTab(senderTabId).then((t) =>
      t
        ? browser.tabs
            .reload(t.id, { bypassCache: Boolean(msg.bypassCache) })
            .then(() => ({ ok: true }))
        : { ok: false }
    );
  }
  if (msg.action === "toggle-pin") {
    return getTargetTab(senderTabId).then((t) =>
      t
        ? browser.tabs
            .update(t.id, { pinned: !t.pinned })
            .then(() => ({ ok: true, pinned: !t.pinned }))
        : { ok: false }
    );
  }
  if (msg.action === "toggle-mute") {
    return getTargetTab(senderTabId).then((t) => {
      if (!t) return { ok: false };
      const muted = Boolean(t.mutedInfo && t.mutedInfo.muted);
      return browser.tabs
        .update(t.id, { muted: !muted })
        .then(() => ({ ok: true, muted: !muted }));
    });
  }
  if (msg.action === "duplicate-tab") {
    return getTargetTab(senderTabId).then((t) =>
      t ? browser.tabs.duplicate(t.id).then(() => ({ ok: true })) : { ok: false }
    );
  }
  if (msg.action === "detach-tab") {
    return detachTabToNewWindow(senderTabId, { allowSolo: false });
  }
  if (
    msg.action === "splice-workbench" ||
    msg.action === "splice-notes" ||
    msg.action === "present-agent" ||
    msg.action === "inspect-tab"
  ) {
    return pushTabAction(msg.action, senderTabId).then((ok) => ({ ok }));
  }
  return undefined;
});

// Restore cached theme colors for the toolbar badge on startup.
if (browser.storage && browser.storage.local) {
  browser.storage.local
    .get("generixTheme")
    .then((res) => {
      if (res && res.generixTheme && res.generixTheme.colors) {
        bridgeState.lastThemeColors = res.generixTheme.colors;
        bridgeState.lastThemeName = res.generixTheme.themeName || null;
        updateToolbarBadge(bridgeState.tabCount);
      }
    })
    .catch(() => {});
}

connectNativeHost();
