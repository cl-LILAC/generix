const statusPill = document.getElementById("status-pill");
const metaEl = document.getElementById("meta");
const feedbackEl = document.getElementById("feedback");

function renderStatus(state) {
  if (!state) return;
  statusPill.textContent = state.connected ? "LIVE" : "OFFLINE";
  statusPill.className = "pill " + (state.connected ? "ok" : "err");
  if (state.connected) {
    const theme = state.lastThemeName ? ` · theme ${state.lastThemeName}` : "";
    metaEl.textContent = `${state.tabCount || 0} tabs synced to Meta-Run${theme}`;
  } else {
    metaEl.textContent = state.lastError
      ? `Host offline (${state.lastError})`
      : "Native host offline — run apps/firefox-bridge/install.sh";
  }
}

async function refresh() {
  try {
    const state = await browser.runtime.sendMessage({ action: "get-status" });
    renderStatus(state);
  } catch (err) {
    metaEl.textContent = String(err);
  }
}

for (const btn of document.querySelectorAll("button[data-action]")) {
  btn.addEventListener("click", async () => {
    const action = btn.dataset.action;
    feedbackEl.textContent = `Sending ${action}...`;
    try {
      const res = await browser.runtime.sendMessage({ action });
      if (action === "sync-now") renderStatus(res);
      feedbackEl.textContent = res && res.ok ? `Sent: ${action}` : `Failed: ${action}`;
    } catch (err) {
      feedbackEl.textContent = String(err);
    }
  });
}

refresh();
