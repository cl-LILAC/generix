/* Generix Vimium+ built-in content script.
 * Zero-dependency keyboard navigation, Shadow-DOM Generix-themed link hints,
 * passthrough mode, SPC leader chords with inline which-key pill, and direct
 * Generix Meta-Run Vomnibar summoning (o / O / go / T / b).
 */
(() => {
  if (window.__generixVimiumInstalled) return;
  window.__generixVimiumInstalled = true;

  const HINT_CHARS = "asdfghjklewqrcv";
  const SCROLL_STEP = 68;
  const SCROLL_X_STEP = 60;
  const LEADER_TIMEOUT_MS = 1600;

  let passthrough = false;
  let pendingPrefix = ""; // "g" | "y" | "SPC" | "SPC g" | "SPC b"
  let prefixTimer = null;
  let hintState = null; // { mode, items: [{code, el, badge}], typed }
  let helpVisible = false;
  let toastTimer = null;

  let theme = {
    bg: "#FDFBF5",
    surface: "#EFECE3",
    fg: "#161614",
    accent: "#D44D28",
    onAccent: "#FDFBF5",
    border: "#D6D0C2",
  };

  // Lazy isolated Shadow DOM host so page CSS never corrupts hints or pills.
  let shadowHost = null;
  let shadowRoot = null;
  let styleEl = null;
  let hintsLayer = null;
  let pillEl = null;
  let helpEl = null;

  function applyThemeVars(colors) {
    if (!colors || typeof colors !== "object") return;
    theme = {
      bg: colors.toolbar_field || colors.popup || theme.bg,
      surface: colors.toolbar || colors.frame || theme.surface,
      fg: colors.toolbar_field_text || colors.popup_text || theme.fg,
      accent: colors.tab_line || colors.icons_attention || theme.accent,
      onAccent: colors.popup_highlight_text || theme.onAccent,
      border: colors.toolbar_field_border || colors.popup_border || theme.border,
    };
    if (styleEl) styleEl.textContent = buildShadowCss();
  }

  function buildShadowCss() {
    return `
      :host { all: initial; }
      .gx-hints {
        position: fixed;
        inset: 0;
        pointer-events: none;
        z-index: 2147483646;
      }
      .gx-hint {
        position: fixed;
        padding: 1px 4px;
        font: 700 11px/1.25 "Generix CADR Mono", "JetBrains Mono", monospace;
        letter-spacing: 0.04em;
        text-transform: uppercase;
        background: ${theme.bg};
        color: ${theme.fg};
        border: 1px solid ${theme.accent};
        box-shadow: 0 1px 3px rgba(0, 0, 0, 0.25);
        white-space: nowrap;
      }
      .gx-hint .gx-matched {
        color: ${theme.accent};
        opacity: 0.45;
      }
      .gx-pill {
        position: fixed;
        right: 12px;
        bottom: 12px;
        max-width: 520px;
        padding: 5px 10px;
        font: 600 11px/1.35 "Generix CADR Mono", "JetBrains Mono", monospace;
        background: ${theme.bg};
        color: ${theme.fg};
        border: 1px solid ${theme.accent};
        box-shadow: 0 3px 12px rgba(0, 0, 0, 0.22);
        pointer-events: none;
        z-index: 2147483647;
        display: none;
      }
      .gx-pill.visible { display: block; }
      .gx-pill.accent {
        background: ${theme.accent};
        color: ${theme.onAccent};
      }
      .gx-help {
        position: fixed;
        right: 16px;
        bottom: 44px;
        width: 390px;
        padding: 12px 14px;
        font: 12px/1.45 "Generix CADR Mono", "JetBrains Mono", monospace;
        background: ${theme.bg};
        color: ${theme.fg};
        border: 1px solid ${theme.accent};
        box-shadow: 0 8px 28px rgba(0, 0, 0, 0.30);
        z-index: 2147483647;
        display: none;
      }
      .gx-help.visible { display: block; }
      .gx-help h3 {
        margin: 0 0 8px 0;
        padding-bottom: 6px;
        border-bottom: 1px solid ${theme.border};
        font-size: 12px;
        letter-spacing: 0.06em;
        color: ${theme.accent};
      }
      .gx-help-row {
        display: flex;
        justify-content: space-between;
        gap: 12px;
        padding: 2px 0;
      }
      .gx-k { color: ${theme.accent}; font-weight: 700; }
    `;
  }

  function ensureOverlay() {
    if (shadowRoot) return;
    shadowHost = document.createElement("div");
    shadowHost.id = "generix-vimium-host";
    shadowHost.style.cssText =
      "position:fixed;inset:0;pointer-events:none;z-index:2147483647;";
    shadowRoot = shadowHost.attachShadow({ mode: "open" });

    styleEl = document.createElement("style");
    styleEl.textContent = buildShadowCss();
    hintsLayer = document.createElement("div");
    hintsLayer.className = "gx-hints";
    pillEl = document.createElement("div");
    pillEl.className = "gx-pill";
    helpEl = document.createElement("div");
    helpEl.className = "gx-help";
    helpEl.innerHTML = `
      <h3>GENERIX VIMIUM+  [ESC TO CLOSE]</h3>
      <div class="gx-help-row"><span class="gx-k">o / O / go</span><span>Meta-Run open (cur / new / edit URL)</span></div>
      <div class="gx-help-row"><span class="gx-k">T / b / SPC SPC</span><span>Meta-Run tabs / bookmarks / Web</span></div>
      <div class="gx-help-row"><span class="gx-k">f / F / gf / yf</span><span>Hints (cur / new / bg / yank URL)</span></div>
      <div class="gx-help-row"><span class="gx-k">j k h l / d u</span><span>Scroll / half-page</span></div>
      <div class="gx-help-row"><span class="gx-k">gg / G / gi</span><span>Top / bottom / focus first input</span></div>
      <div class="gx-help-row"><span class="gx-k">H / L / r / R</span><span>Back / forward / reload / hard reload</span></div>
      <div class="gx-help-row"><span class="gx-k">J K / g1..g9 / x X</span><span>Prev/next tab / jump tab# / close / reopen</span></div>
      <div class="gx-help-row"><span class="gx-k">yy / yt</span><span>Copy URL / title (+ Wayland)</span></div>
      <div class="gx-help-row"><span class="gx-k">SPC g w/n/a/i/d/t</span><span>Workbench/Notes/Agent/Inspect/Desk/Theme</span></div>
      <div class="gx-help-row"><span class="gx-k">SPC b t/p/m/c/w/d/u</span><span>Tab bar / pin / mute / dup / detach / close / undo</span></div>
      <div class="gx-help-row"><span class="gx-k">Alt+Z / SPC z</span><span>Toggle Passthrough mode</span></div>
    `;

    shadowRoot.append(styleEl, hintsLayer, pillEl, helpEl);
    (document.documentElement || document.body).appendChild(shadowHost);
  }

  function showPill(text, { sticky = false, accent = false, duration = 1400 } = {}) {
    ensureOverlay();
    if (toastTimer) {
      clearTimeout(toastTimer);
      toastTimer = null;
    }
    pillEl.textContent = text;
    pillEl.className = "gx-pill visible" + (accent ? " accent" : "");
    if (!sticky) {
      toastTimer = setTimeout(() => {
        toastTimer = null;
        if (passthrough) {
          pillEl.textContent = "PASSTHROUGH  (Alt+Z)";
          pillEl.className = "gx-pill visible accent";
        } else if (!pendingPrefix) {
          pillEl.className = "gx-pill";
        }
      }, duration);
    }
  }

  function hidePill() {
    if (!pillEl) return;
    if (toastTimer) {
      clearTimeout(toastTimer);
      toastTimer = null;
    }
    if (passthrough) {
      pillEl.textContent = "PASSTHROUGH  (Alt+Z)";
      pillEl.className = "gx-pill visible accent";
    } else {
      pillEl.className = "gx-pill";
    }
  }

  function setHelp(open) {
    ensureOverlay();
    helpVisible = open;
    helpEl.className = open ? "gx-help visible" : "gx-help";
  }

  function clearPrefix() {
    pendingPrefix = "";
    if (prefixTimer) {
      clearTimeout(prefixTimer);
      prefixTimer = null;
    }
    hidePill();
  }

  function setPrefix(prefix, hintText) {
    pendingPrefix = prefix;
    if (prefixTimer) clearTimeout(prefixTimer);
    prefixTimer = setTimeout(clearPrefix, LEADER_TIMEOUT_MS);
    if (hintText) showPill(hintText, { sticky: true });
  }

  function isEditableElement(el) {
    if (!el || el.nodeType !== 1) return false;
    const tag = el.tagName;
    if (tag === "TEXTAREA" || tag === "SELECT") return true;
    if (tag === "INPUT") {
      const t = (el.type || "text").toLowerCase();
      return !["button", "submit", "reset", "checkbox", "radio", "file", "image", "range", "color"].includes(t);
    }
    if (el.isContentEditable) return true;
    const role = el.getAttribute && el.getAttribute("role");
    return role === "textbox" || role === "combobox" || role === "searchbox";
  }

  function isEditableEvent(e) {
    if (e.composedPath) {
      for (const node of e.composedPath()) {
        if (isEditableElement(node)) return true;
      }
    }
    return isEditableElement(e.target) || isEditableElement(document.activeElement);
  }

  function copyText(text, label) {
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).catch(() => {});
    }
    browser.runtime.sendMessage({ action: "set-clipboard", text }).catch(() => {});
    showPill(`Copied ${label}`);
  }

  function sendBg(msg) {
    return browser.runtime.sendMessage(msg).catch(() => null);
  }

  function findScrollTarget(dx, dy) {
    const docEl = document.scrollingElement || document.documentElement || document.body;
    if (docEl) {
      const canY = dy !== 0 && docEl.scrollHeight > window.innerHeight + 2;
      const canX = dx !== 0 && docEl.scrollWidth > window.innerWidth + 2;
      if (canY || canX) return window;
    }
    // Fallback for SPA containers (e.g. Discord/Slack/docs with inner scroll panes).
    let best = null;
    let bestArea = 0;
    const candidates = document.querySelectorAll("main, article, [role='main'], div, section");
    for (let i = 0; i < Math.min(candidates.length, 250); i++) {
      const el = candidates[i];
      if (dy !== 0 && el.scrollHeight <= el.clientHeight + 8) continue;
      if (dx !== 0 && el.scrollWidth <= el.clientWidth + 8) continue;
      const st = getComputedStyle(el);
      const ov = dy !== 0 ? st.overflowY : st.overflowX;
      if (ov !== "auto" && ov !== "scroll") continue;
      const area = el.clientWidth * el.clientHeight;
      if (area > bestArea) {
        bestArea = area;
        best = el;
      }
    }
    return best || window;
  }

  function scrollByDelta(dx, dy) {
    const target = findScrollTarget(dx, dy);
    if (target === window) {
      window.scrollBy({ left: dx, top: dy, behavior: "instant" });
    } else {
      target.scrollBy({ left: dx, top: dy, behavior: "instant" });
    }
  }

  function scrollToEdge(top) {
    const target = findScrollTarget(0, 1);
    if (target === window) {
      window.scrollTo({ top: top ? 0 : document.documentElement.scrollHeight, behavior: "instant" });
    } else {
      target.scrollTop = top ? 0 : target.scrollHeight;
    }
  }

  function focusFirstInput() {
    const inputs = document.querySelectorAll(
      "input:not([type=hidden]):not([type=submit]):not([type=button]):not([type=checkbox]):not([type=radio]):not([disabled]), textarea:not([disabled]), [contenteditable='true']"
    );
    for (const el of inputs) {
      const rect = el.getBoundingClientRect();
      if (rect.width > 8 && rect.height > 8 && rect.bottom > 0 && rect.top < window.innerHeight) {
        el.focus();
        if (el.select) try { el.select(); } catch (_) {}
        showPill("Focused input");
        return;
      }
    }
    showPill("No visible input");
  }

  /* ---- Shadow-DOM Link Hints ---- */
  function generateHintCodes(count) {
    const chars = HINT_CHARS;
    const base = chars.length;
    if (count <= 0) return [];
    let digits = 1;
    while (Math.pow(base, digits) < count) digits++;
    const codes = [];
    for (let i = 0; i < count; i++) {
      let n = i;
      let code = "";
      for (let d = 0; d < digits; d++) {
        code = chars[n % base] + code;
        n = Math.floor(n / base);
      }
      codes.push(code);
    }
    return codes;
  }

  function collectHintables(mode) {
    const selector =
      mode === "new" || mode === "bg" || mode === "yank"
        ? "a[href], area[href]"
        : "a[href], button, input:not([type=hidden]), textarea, select, summary, [role='button'], [role='link'], [role='tab'], [role='menuitem'], [onclick], [tabindex]:not([tabindex='-1'])";
    const nodes = document.querySelectorAll(selector);
    const out = [];
    const vw = window.innerWidth;
    const vh = window.innerHeight;
    for (const el of nodes) {
      if (el.disabled) continue;
      const rect = el.getBoundingClientRect();
      if (rect.width < 4 || rect.height < 4) continue;
      if (rect.bottom < 0 || rect.top > vh || rect.right < 0 || rect.left > vw) continue;
      const style = getComputedStyle(el);
      if (style.visibility === "hidden" || style.display === "none" || Number(style.opacity) === 0) continue;
      out.push({ el, rect });
      if (out.length >= 220) break;
    }
    return out;
  }

  function cancelHints() {
    if (!hintState) return;
    hintState = null;
    if (hintsLayer) hintsLayer.textContent = "";
    hidePill();
  }

  function activateHinted(el, mode) {
    const href = el.href || (el.closest && el.closest("a[href]") && el.closest("a[href]").href) || "";
    if (mode === "yank") {
      if (href) copyText(href, "link URL");
      return;
    }
    if ((mode === "new" || mode === "bg") && href && /^https?:\/\//i.test(href)) {
      sendBg({ action: "open-link-tab", url: href, active: mode === "new" });
      showPill(mode === "new" ? "Opened in new tab" : "Opened in background tab");
      return;
    }
    if (isEditableElement(el)) {
      el.focus();
      if (el.select) try { el.select(); } catch (_) {}
      return;
    }
    el.focus({ preventScroll: true });
    el.click();
  }

  function renderHints() {
    if (!hintState) return;
    const typed = hintState.typed;
    for (const item of hintState.items) {
      if (item.code.startsWith(typed)) {
        item.badge.style.display = "block";
        item.badge.textContent = "";
        if (typed.length > 0) {
          const matched = document.createElement("span");
          matched.className = "gx-matched";
          matched.textContent = typed;
          item.badge.appendChild(matched);
        }
        item.badge.appendChild(document.createTextNode(item.code.slice(typed.length)));
      } else {
        item.badge.style.display = "none";
      }
    }
  }

  function startHints(mode) {
    cancelHints();
    ensureOverlay();
    const targets = collectHintables(mode);
    if (targets.length === 0) {
      showPill("No clickable targets in view");
      return;
    }
    const codes = generateHintCodes(targets.length);
    const items = [];
    const frag = document.createDocumentFragment();
    for (let i = 0; i < targets.length; i++) {
      const { el, rect } = targets[i];
      const code = codes[i];
      const badge = document.createElement("div");
      badge.className = "gx-hint";
      badge.style.left = `${Math.max(2, Math.min(window.innerWidth - 36, Math.round(rect.left)))}px`;
      badge.style.top = `${Math.max(2, Math.min(window.innerHeight - 20, Math.round(rect.top)))}px`;
      badge.textContent = code;
      frag.appendChild(badge);
      items.push({ code, el, badge });
    }
    hintsLayer.textContent = "";
    hintsLayer.appendChild(frag);
    hintState = { mode, items, typed: "" };
    const modeLabel =
      mode === "new" ? "HINT (NEW TAB)" : mode === "bg" ? "HINT (BG TAB)" : mode === "yank" ? "YANK LINK" : "HINT";
    showPill(`${modeLabel} · ${targets.length} targets`, { sticky: true });
  }

  function handleHintKey(e) {
    if (e.key === "Escape") {
      e.preventDefault();
      e.stopPropagation();
      cancelHints();
      return true;
    }
    if (e.key === "Backspace") {
      e.preventDefault();
      e.stopPropagation();
      hintState.typed = hintState.typed.slice(0, -1);
      renderHints();
      return true;
    }
    if (e.ctrlKey || e.metaKey || e.altKey || e.key.length !== 1) return false;
    const ch = e.key.toLowerCase();
    if (!HINT_CHARS.includes(ch)) {
      cancelHints();
      return false;
    }
    e.preventDefault();
    e.stopPropagation();
    hintState.typed += ch;
    const exact = hintState.items.find((it) => it.code === hintState.typed);
    if (exact) {
      const mode = hintState.mode;
      cancelHints();
      activateHinted(exact.el, mode);
      return true;
    }
    const anyLeft = hintState.items.some((it) => it.code.startsWith(hintState.typed));
    if (!anyLeft) {
      cancelHints();
      return true;
    }
    renderHints();
    return true;
  }

  function togglePassthrough() {
    passthrough = !passthrough;
    clearPrefix();
    cancelHints();
    if (passthrough) {
      showPill("PASSTHROUGH  (Alt+Z)", { sticky: true, accent: true });
    } else {
      showPill("NORMAL MODE", { duration: 900 });
    }
  }

  function onKeyDown(e) {
    if (e.isComposing) return;

    // Alt+Z always toggles Passthrough mode (even while inside Passthrough).
    if (e.altKey && !e.ctrlKey && !e.metaKey && e.key.toLowerCase() === "z") {
      e.preventDefault();
      e.stopPropagation();
      togglePassthrough();
      return;
    }

    if (hintState) {
      handleHintKey(e);
      return;
    }

    if (helpVisible) {
      if (e.key === "Escape" || e.key === "?" || e.key === "q") {
        e.preventDefault();
        e.stopPropagation();
        setHelp(false);
        return;
      }
    }

    if (passthrough) return;

    // Inside inputs: only Escape blurs back to Normal mode.
    if (isEditableEvent(e)) {
      if (e.key === "Escape" && !e.ctrlKey && !e.altKey && !e.metaKey) {
        if (document.activeElement && document.activeElement.blur) {
          document.activeElement.blur();
        }
        clearPrefix();
        showPill("Normal", { duration: 600 });
      }
      return;
    }

    // Never intercept browser/compositor modifier shortcuts.
    if (e.ctrlKey || e.metaKey || e.altKey) return;

    const k = e.key;

    if (k === "Escape") {
      if (pendingPrefix) {
        e.preventDefault();
        e.stopPropagation();
        clearPrefix();
      }
      return;
    }

    // Pending multi-key sequences.
    if (pendingPrefix) {
      e.preventDefault();
      e.stopPropagation();
      const seq = pendingPrefix;

      if (seq === "g") {
        clearPrefix();
        if (k === "g") { scrollToEdge(true); return; }
        if (k === "i") { focusFirstInput(); return; }
        if (k === "o") { sendBg({ action: "open-meta-run", mode: "edit-url", prefill: location.href }); return; }
        if (k === "f") { startHints("bg"); return; }
        if (k === "t") { sendBg({ action: "tab-step", direction: "next" }); return; }
        if (k === "T") { sendBg({ action: "tab-step", direction: "prev" }); return; }
        if (k >= "1" && k <= "9") { sendBg({ action: "focus-tab-index", index: Number(k) }); return; }
        return;
      }

      if (seq === "y") {
        clearPrefix();
        if (k === "y") { copyText(location.href, "URL"); return; }
        if (k === "t") { copyText(document.title || location.href, "title"); return; }
        if (k === "f") { startHints("yank"); return; }
        return;
      }

      if (seq === "SPC") {
        if (k === " ") { clearPrefix(); sendBg({ action: "open-meta-run", mode: "open-new", prefill: "" }); return; }
        if (k === "g") { setPrefix("SPC g", "SPC g:  [w]orkbench  [n]otes  [a]gent  [i]nspect  [d]esk  [t]heme"); return; }
        if (k === "b") { setPrefix("SPC b", "SPC b:  [t]ab-bar  [p]in  [m]ute  [c]lone  [w]indow  [d]elete  [u]ndo"); return; }
        if (k === "z") { clearPrefix(); togglePassthrough(); return; }
        if (k === "?") { clearPrefix(); setHelp(!helpVisible); return; }
        clearPrefix();
        return;
      }

      if (seq === "SPC g") {
        clearPrefix();
        if (k === "w") { sendBg({ action: "splice-workbench" }); showPill("Spliced -> Workbench"); return; }
        if (k === "n") { sendBg({ action: "splice-notes" }); showPill("Clipped -> Notes"); return; }
        if (k === "a") { sendBg({ action: "present-agent" }); showPill("Presented -> Agent Desk"); return; }
        if (k === "i") { sendBg({ action: "inspect-tab" }); showPill("Opened in Inspector"); return; }
        if (k === "d") { sendBg({ action: "open-desk" }); return; }
        if (k === "t") { sendBg({ action: "cycle-theme" }); return; }
        return;
      }

      if (seq === "SPC b") {
        clearPrefix();
        if (k === "t") { sendBg({ action: "cycle-tab-bar" }); showPill("Cycled tab bar mode"); return; }
        if (k === "p") { sendBg({ action: "toggle-pin" }); showPill("Toggled pin"); return; }
        if (k === "m") { sendBg({ action: "toggle-mute" }); showPill("Toggled mute"); return; }
        if (k === "c") { sendBg({ action: "duplicate-tab" }); showPill("Duplicated tab"); return; }
        if (k === "w") {
          sendBg({ action: "detach-tab" }).then((res) => {
            if (res && res.error === "already-only-tab") {
              showPill("Tab already in its own window");
            } else if (res && res.ok) {
              showPill("Split tab -> new window");
            }
          });
          return;
        }
        if (k === "d") { sendBg({ action: "close-tab" }); return; }
        if (k === "u") { sendBg({ action: "reopen-tab" }); return; }
        return;
      }
      clearPrefix();
      return;
    }

    // Single-key Normal mode bindings.
    const eat = () => {
      e.preventDefault();
      e.stopPropagation();
    };

    switch (k) {
      case "j": eat(); scrollByDelta(0, SCROLL_STEP); break;
      case "k": eat(); scrollByDelta(0, -SCROLL_STEP); break;
      case "h": eat(); scrollByDelta(-SCROLL_X_STEP, 0); break;
      case "l": eat(); scrollByDelta(SCROLL_X_STEP, 0); break;
      case "d": eat(); scrollByDelta(0, Math.round(window.innerHeight * 0.5)); break;
      case "u": eat(); scrollByDelta(0, -Math.round(window.innerHeight * 0.5)); break;
      case "G": eat(); scrollToEdge(false); break;
      case "H": eat(); window.history.back(); break;
      case "L": eat(); window.history.forward(); break;
      case "r": eat(); sendBg({ action: "reload-tab", bypassCache: false }); break;
      case "R": eat(); sendBg({ action: "reload-tab", bypassCache: true }); break;
      case "J": eat(); sendBg({ action: "tab-step", direction: "prev" }); break;
      case "K": eat(); sendBg({ action: "tab-step", direction: "next" }); break;
      case "x": eat(); sendBg({ action: "close-tab" }); break;
      case "X": eat(); sendBg({ action: "reopen-tab" }); break;
      case "f": eat(); startHints("current"); break;
      case "F": eat(); startHints("new"); break;
      case "o": eat(); sendBg({ action: "open-meta-run", mode: "open-current", prefill: "" }); break;
      case "O": eat(); sendBg({ action: "open-meta-run", mode: "open-new", prefill: "" }); break;
      case "T": eat(); sendBg({ action: "open-meta-run", mode: "tabs", prefill: "" }); break;
      case "b": eat(); sendBg({ action: "open-meta-run", mode: "bookmarks", prefill: "" }); break;
      case "g": eat(); setPrefix("g", "g:  [g] top  [o] edit URL  [f] bg hint  [i] input  [t/T] tab  [1-9] tab#"); break;
      case "y": eat(); setPrefix("y", "y:  [y] URL  [t] title  [f] yank link"); break;
      case " ": eat(); setPrefix("SPC", "SPC:  [SPC] Meta-Run  [g] Generix  [b] buffer  [z] passthrough  [?] help"); break;
      case "?": eat(); setHelp(!helpVisible); break;
      default: break;
    }
  }

  window.addEventListener("keydown", onKeyDown, true);
  window.addEventListener("scroll", () => { if (hintState) cancelHints(); }, true);
  window.addEventListener("resize", () => { if (hintState) cancelHints(); });

  // Receive live Generix theme updates from background.js.
  browser.runtime.onMessage.addListener((msg) => {
    if (msg && msg.type === "generix-theme" && msg.colors) {
      applyThemeVars(msg.colors);
    }
  });

  if (browser.storage && browser.storage.local) {
    browser.storage.local
      .get("generixTheme")
      .then((res) => {
        if (res && res.generixTheme && res.generixTheme.colors) {
          applyThemeVars(res.generixTheme.colors);
        }
      })
      .catch(() => {});
  }
})();
