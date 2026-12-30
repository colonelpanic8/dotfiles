// Both extensions group their tabs *after* onCreated. Claude starts on
// Chrome's new-tab page and ChatGPT starts on about:blank.
const PLACEHOLDER = /^(?:about:blank|chrome:\/\/(?:newtab|new-tab-page)\/?)$/;
const AGENT_GROUP_TITLE = /\b(?:claude|chatgpt|codex)\b/i;

// Policy installs this for every user on the machine, so it stays off until
// someone turns it on; the setting follows their Google account.
async function isEnabled() {
  const {enabled = false} = await chrome.storage.sync.get("enabled");
  return enabled;
}

async function showState(enabled) {
  await chrome.action.setBadgeText({text: enabled ? "" : "off"});
  await chrome.action.setTitle({
    title: `New Tab, New Window: ${enabled ? "on" : "off"} (click to toggle)`,
  });
}

function isAgentCreatedTab(tab) {
  const url = tab.pendingUrl || tab.url || "";
  return !tab.active && PLACEHOLDER.test(url);
}

// Session names can replace the group title. Keep only tab IDs, across
// service worker suspensions, until Chrome closes the tabs.
const agentKey = (id) => `agent:${id}`;

async function isOpenedFromAgentTab(tab) {
  if (tab.openerTabId == null) return false;
  const key = agentKey(tab.openerTabId);
  if ((await chrome.storage.session.get(key))[key]) return true;
  const opener = await chrome.tabs.get(tab.openerTabId).catch(() => null);
  if (!opener || opener.groupId === chrome.tabGroups.TAB_GROUP_ID_NONE) return false;
  const group = await chrome.tabGroups.get(opener.groupId).catch(() => null);
  return Boolean(group && AGENT_GROUP_TITLE.test(group.title || ""));
}

chrome.tabs.onCreated.addListener(async (tab) => {
  if (tab.id == null || !(await isEnabled())) return;
  // Chrome can set openerTabId after onCreated, and navigate an agent tab
  // away from its placeholder before tabs.get returns.
  const current = await chrome.tabs.get(tab.id).catch(() => null);
  if (!current || current.windowId !== tab.windowId) return;
  if (
    isAgentCreatedTab(tab) ||
    isAgentCreatedTab(current) ||
    (await isOpenedFromAgentTab(current))
  ) {
    await chrome.storage.session.set({[agentKey(tab.id)]: true});
    return;
  }
  if (tab.index === 0 || current.index === 0) return;
  if (current.groupId !== chrome.tabGroups.TAB_GROUP_ID_NONE) return;

  const win = await chrome.windows.get(tab.windowId).catch(() => null);
  if (!win) return;
  await chrome.windows
    .create({tabId: tab.id, incognito: tab.incognito, state: win.state})
    .catch(() => {});
});

chrome.tabs.onRemoved.addListener((id) => chrome.storage.session.remove(agentKey(id)));

chrome.action.onClicked.addListener(async () => {
  await chrome.storage.sync.set({enabled: !(await isEnabled())});
});

chrome.storage.onChanged.addListener((changes, area) => {
  if (area === "sync" && "enabled" in changes) showState(Boolean(changes.enabled.newValue));
});

isEnabled().then(showState);
