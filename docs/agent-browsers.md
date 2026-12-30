# Background Chrome in T3 Code

The [shared rules](../dotfiles/agents/AGENTS.md#browser-and-computer-use)
describe how to choose a browser and clean up. Use a fresh T3 session when
checking a change. An existing session can keep old tools and instructions.

## Check a connection without opening tabs

- **Codex** should see Chrome with connection type `extension` in
  `cua.getState()`. Check the profile. The ChatGPT extension, its native host
  and the Codex plugin all need to be present. If the host is missing, reinstall
  the Browser plugin from ChatGPT and enable the ChatGPT extension in Chrome.
- **Claude Code** uses its built-in Claude in Chrome integration. Check
  `list_connected_browsers` first. This can return a browser on a different
  computer with the same OS even when `isLocal` is true.
- **Gemini Neon** uses Antigravity's `claude-in-chrome` MCP server. Ask it to
  discover the tools and call only `list_connected_browsers`. A successful
  `agy mcp list` checks registration. The tool call checks the connection.
  Verify the target machine before using a local address or a local file.

Home Manager [registers the bridge](../nix-shared/home-manager/agent-clients.nix)
in both Gemini settings files. T3 links the main Antigravity profile's
`GEMINI.md` and `config/mcp_config.json` into its provider directory on launch.
Check those links if the CLI works and T3 does not. Preserve any custom profile
files. The Chrome DevTools setting for background pages does not enable remote
debugging.

## Test the tab lifecycle

1. Keep another app focused. In Claude in Chrome, check `tabs_context_mcp` with
   `createIfEmpty: false`. Native Claude can create a group if it reports that
   this session has no group of its own. Use its initial blank tab.
2. With the standalone bridge, add a tab to an existing shared group using
   `tabs_create_mcp`. If it reports “No MCP tab groups found”, use a background
   fallback. Creating the first shared group requests a focused window.
3. Read [Example Domain](https://example.com/) in the new tab. Check that the
   selected tab, focused window and workspace stay the same. Close only the
   test tab. Native Claude should report an empty group. A shared group should
   return to its previous membership.

The [Claude Stop hook](../dotfiles/lib/bin/agent-browser-cleanup) can give
Claude one extra turn to close forgotten tabs. It never closes anything by ID
itself. An interrupted session can still leave tabs open. Avoid clearing a
whole group by name, especially the shared MCP group.

## If every agent tab becomes a new window

In the affected profile, turn off **New Tab, New Window** in
`chrome://extensions` (ID `dndlcbaomdoggooaficldplkcmkfpgff`). Its toolbar
switch alone can miss the first tab when the extension wakes up.

On NixOS, check that **New Tab, New Window (agent-aware)** is installed
(ID `nnmopaacidhjihlhbjchdbjhhhdefbim`). It starts disabled internally for
each user. Click its toolbar action if it has the **off** badge. Verify that
Ctrl+T still opens a separate window, then repeat the background test above.

Run the focused regression tests from the dotfiles root.

```sh
node --test tests/new-tab-new-window.test.mjs
python3 tests/test_agent_browser_cleanup.py
```
