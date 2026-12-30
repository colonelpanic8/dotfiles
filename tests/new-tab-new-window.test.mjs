import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import test from "node:test";
import {runInNewContext} from "node:vm";

const worker = readFileSync(
  new URL("../nixos/chrome-extensions/new-tab-new-window/background.js", import.meta.url),
  "utf8",
);

function setup(enabled = true) {
  const session = {};
  const tabs = new Map();
  const moved = [];
  const handlers = {};
  const event = (name) => ({
    addListener: (fn) => {
      handlers[name] = fn;
    },
  });
  const chrome = {
    action: {onClicked: event("click"), setBadgeText() {}, setTitle() {}},
    storage: {
      onChanged: event("changed"),
      sync: {get: async () => ({enabled})},
      session: {
        get: async () => session,
        set: async (values) => Object.assign(session, values),
        remove: async (key) => delete session[key],
      },
    },
    tabGroups: {TAB_GROUP_ID_NONE: -1, get: async () => ({title: "⌛Claude"})},
    tabs: {
      onCreated: event("create"),
      onRemoved: event("remove"),
      get: async (id) => tabs.get(id),
    },
    windows: {
      get: async () => ({state: "normal"}),
      create: async ({tabId}) => moved.push(tabId),
    },
  };
  function startWorker() {
    runInNewContext(worker, {chrome});
  }
  startWorker();
  return {
    moved,
    startWorker,
    async open(id, initial, update = {}) {
      const tab = {id, windowId: 1, index: 1, groupId: -1, active: true, ...initial};
      tabs.set(id, {...tab, ...update});
      await handlers.create(tab);
    },
    async close(id) {
      tabs.delete(id);
      await handlers.remove(id);
    },
  };
}

test("background placeholders stay in place even before grouping and after navigation", async () => {
  const {open, moved} = setup();
  for (const [id, pendingUrl] of [
    "chrome://newtab",
    "chrome://new-tab-page/",
    "about:blank",
  ].entries()) {
    await open(id, {active: false, pendingUrl}, {pendingUrl: "", url: "https://example.org/"});
  }
  assert.deepEqual(moved, []);
});

test("late opener IDs protect descendants across worker restarts, until tab closure", async () => {
  const {open, close, startWorker, moved} = setup();
  await open(1, {active: false, url: "about:blank"});
  startWorker();
  await open(2, {}, {openerTabId: 1});
  await open(3, {openerTabId: 2});
  await close(1);
  await open(4, {openerTabId: 1});
  assert.deepEqual(moved, [4]);
});

test("don't tear out grouped tabs, tabs moved elsewhere or existing agent popups", async () => {
  const {open, moved} = setup();
  await open(1, {index: 0, groupId: 77});
  await open(2, {}, {groupId: 77});
  await open(3, {}, {windowId: 2});
  await open(4, {openerTabId: 1});
  assert.deepEqual(moved, []);
});

test("normal new tabs and background links still split only when enabled", async () => {
  for (const enabled of [false, true]) {
    const {open, moved} = setup(enabled);
    await open(1, {index: 0});
    await open(2, {pendingUrl: "chrome://newtab/"});
    await open(3, {active: false, openerTabId: 1, pendingUrl: "https://example.org/"});
    assert.deepEqual(moved, enabled ? [2, 3] : []);
  }
});
