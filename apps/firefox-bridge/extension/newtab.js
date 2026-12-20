const statusEl = document.getElementById("status");
const tabsList = document.getElementById("tabs-list");
const bookmarksList = document.getElementById("bookmarks-list");

function applyPalette(colors) {
  if (!colors || typeof colors !== "object") return;
  const r = document.documentElement.style;
  if (colors.toolbar_field) r.setProperty("--bg", colors.toolbar_field);
  if (colors.toolbar) r.setProperty("--surface", colors.toolbar);
  if (colors.toolbar_field_text) r.setProperty("--fg", colors.toolbar_field_text);
  if (colors.tab_line) r.setProperty("--accent", colors.tab_line);
  if (colors.popup_highlight_text) r.setProperty("--on-accent", colors.popup_highlight_text);
  if (colors.toolbar_field_border) r.setProperty("--rule", colors.toolbar_field_border);
}

function hostOf(url) {
  try {
    return new URL(url).host;
  } catch (_) {
    return "";
  }
}

function renderList(el, items, isTab) {
  el.textContent = "";
  if (!items || items.length === 0) {
    const li = document.createElement("li");
    li.style.padding = "8px 6px";
    li.style.color = "var(--muted)";
    li.textContent = isTab ? "No other open tabs" : "No bookmarks yet";
    el.appendChild(li);
    return;
  }
  for (const item of items) {
    const li = document.createElement("li");
    const a = document.createElement("a");
    a.className = "row";
    a.href = item.url || "#";
    if (isTab) {
      a.addEventListener("click", (e) => {
        e.preventDefault();
        browser.runtime.sendMessage({ action: "focus-tab", tabId: item.id });
      });
    }
    const titleSpan = document.createElement("span");
    titleSpan.className = "row-title";
    titleSpan.textContent = item.title || item.url || "Untitled";
    const hostSpan = document.createElement("span");
    hostSpan.className = "row-host";
    hostSpan.textContent = hostOf(item.url || "");
    a.append(titleSpan, hostSpan);
    li.appendChild(a);
    el.appendChild(li);
  }
}

async function hydrate() {
  if (browser.storage && browser.storage.local) {
    const cached = await browser.storage.local.get("generixTheme").catch(() => null);
    if (cached && cached.generixTheme && cached.generixTheme.colors) {
      applyPalette(cached.generixTheme.colors);
    }
  }
  const data = await browser.runtime.sendMessage({ action: "get-newtab-data" }).catch(() => null);
  if (!data) return;
  if (data.colors) applyPalette(data.colors);
  const themeTag = data.themeName ? ` · ${data.themeName}` : "";
  statusEl.textContent = data.connected
    ? `LIVE · ${data.tabCount} tabs${themeTag}`
    : `BRIDGE OFFLINE · ${data.tabCount} tabs`;
  renderList(
    tabsList,
    (data.tabs || []).filter((t) => !/^moz-extension:/.test(t.url || "")),
    true
  );
  renderList(bookmarksList, data.bookmarks || [], false);
}

for (const btn of document.querySelectorAll("button.keybtn")) {
  btn.addEventListener("click", () => {
    if (btn.dataset.mode) {
      browser.runtime.sendMessage({
        action: "open-meta-run",
        mode: btn.dataset.mode,
        prefill: "",
      });
    } else if (btn.dataset.action) {
      browser.runtime.sendMessage({ action: btn.dataset.action });
    }
  });
}

browser.runtime.onMessage.addListener((msg) => {
  if (msg && msg.type === "generix-theme" && msg.colors) {
    applyPalette(msg.colors);
  }
});

hydrate();
