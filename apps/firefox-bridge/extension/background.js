/* Generix Desktop Bridge — Firefox persistent background script.
 * Keeps a native messaging channel open to generix-firefox-host.py, pushes
 * debounced tab/bookmark/history snapshots to Generix Meta-Run, applies live
 * Generix theme palettes, and executes focus/open/close/splice commands.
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
      excerpt: "",
    });
  }
  if (activeId === null) {
    const fallback = tabs.find((t) => t.active && t.id !== undefined);
    if (fallback) activeId = String(fallback.id);
  }
  bridgeState.tabCount = rows.length;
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
  if (!bridgeState.connected) return;
  if (snapshotTimer !== null) clearTimeout(snapshotTimer);
  snapshotTimer = setTimeout(() => {
    snapshotTimer = null;
    pushSnapshotNow();
  }, SNAPSHOT_DEBOUNCE_MS);
}

async function extractTabRow(tabId) {
  let tab = null;
  if (tabId !== null && tabId !== undefined && tabId !== "") {
    const numericId = Number(tabId);
    if (Number.isFinite(numericId)) {
      tab = await browser.tabs.get(numericId).catch(() => null);
    }
  }
  if (!tab) {
    const activeTabs = await browser.tabs.query({
      active: true,
      lastFocusedWindow: true,
    });
    tab = activeTabs[0] || (await browser.tabs.query({ active: true }))[0] || null;
  }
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
      const tabId = Number(msg.tabId);
      if (!Number.isFinite(tabId)) {
        reply({ ok: false, error: "invalid-tab-id" });
        return;
      }
      await browser.tabs.remove(tabId);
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

    if (op === "splice-tab") {
      const row = await extractTabRow(msg.tabId ?? null);
      if (!row) {
        reply({ ok: false, error: "no-active-tab" });
        return;
      }
      reply({ ok: true, row });
      return;
    }

    if (op === "sync-theme") {
      const colors = msg.colors;
      if (colors && typeof colors === "object" && Object.keys(colors).length > 0) {
        await browser.theme.update({ colors });
        bridgeState.lastThemeName = msg.themeName || "custom";
      } else {
        await browser.theme.reset();
        bridgeState.lastThemeName = "default";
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
    }
  });
}

// Popup UI message channel.
browser.runtime.onMessage.addListener((msg) => {
  if (!msg || typeof msg !== "object") return undefined;
  if (msg.action === "get-status") {
    return Promise.resolve({ ...bridgeState });
  }
  if (msg.action === "sync-now") {
    if (!nativePort) connectNativeHost();
    return pushSnapshotNow().then((ok) => ({ ok, ...bridgeState }));
  }
  if (msg.action === "open-desk" || msg.action === "cycle-theme") {
    const ok = postNative({ type: "event", event: msg.action });
    return Promise.resolve({ ok });
  }
  if (
    msg.action === "splice-workbench" ||
    msg.action === "splice-notes" ||
    msg.action === "present-agent" ||
    msg.action === "inspect-tab"
  ) {
    return pushTabAction(msg.action).then((ok) => ({ ok }));
  }
  return undefined;
});

connectNativeHost();
