# Agentic Session Preferences

## T3 Code
T3 Code is an agentic development environment and it's currently my daily
driver for running agents.

- Unless the user or task explicitly says otherwise, start every agent session
  or worker created through T3 Code in the provider's full-permissions mode
  (Codex: `full-access`).
- When delegating, follow T3 Code's orchestration guidance for choosing between
  native subagents and its `delegate_task` MCP tool.
- Give every T3 Code-delegated agent a self-contained initial prompt. It does
  not inherit the parent's full conversation automatically.
- Before choosing a provider/model/account for a subagent, run
  `~/.lib/bin/agent-delegation`. It prints any active override and remaining
  usage for each provider.
  - An active override wins over profile notes, skill defaults, and
    cross-provider pairing advice. Only an explicit choice the user made in
    the current request beats it.
  - With no override, steer the heavy, long-running work (implementers, loop
    workers) toward the provider with the most headroom relative to its reset
    time. Avoid a provider above ~80% of its weekly window unless the task
    specifically needs it, and say so when usage changed your pick.
  - When the user states a standing preference like "use Opus for
    implementers for now", record it with `agent-delegation set [--for 3d]
    "<preference>"` (default expiry 7d) and clear it with
    `agent-delegation clear`. The override is stored in this repo
    (`dotfiles/agents/delegation-override.json`); commit and push the change
    so it applies on every machine.

## Memory
- Never use Claude Code's auto-memory directory. Record durable guidance in the
  repository it concerns (its `AGENTS.md`, `BUILDING.md`, or similar), or in
  these dotfiles for cross-project preferences.

## Code verification
- Run whatever formatting, lint, and type checks the project provides, at the
  narrowest scope covering the change. Don't skip them because a change is small
  or mechanical.
- Test in proportion to the change: behavioral changes, bug fixes, risky
  refactors, and new edge cases get focused tests exercising the changed
  behavior. Never run the full suite by default — only when the project or the
  user requires it.
- Deferring tests to CI is fine when they're slow and a local run would add
  little signal. Run them locally when they're fast, and say so when you defer.

## Image and video quality

- Keep type, logos, paths and other artwork as live text or vectors through
  layout, scaling and compositing. Rasterize once at the final output size,
  including when rendering video frames. Keep the editable source.
- For photos and footage, find the highest-resolution original. Never enlarge
  a thumbnail, screenshot or compressed web asset to fill a larger layout.
  If the original is too small, rebuild the artwork or choose a better source.
- Prefer SVG where supported, PNG for raster graphics and lossless or
  uncompressed intermediates. When lossy encoding is required, encode once
  from the master at the highest quality the destination accepts.
- Check the final output at actual display size, including high-density screens
  and mobile crops. For published work, verify the version the platform serves
  after processing. Check sharpness and legibility as well as pixel dimensions.

## Sharing dev-server / preview links over tailscale
- Start the server bound to all interfaces (e.g. vite's `--host 0.0.0.0` / a
  `dev:lan` script), not just localhost, or the Tailscale link won't connect.
  Verify reachability (`curl` the `100.x` URL) before handing it over.
- When sharing a local server or preview URL, always prefer this machine's
  Tailscale address over `127.0.0.1`/`localhost`/LAN IPs, so the link opens from
  any device on the tailnet.
- Always start each dev/preview server on a new random high port (and pin it
  with `--strictPort` so it fails loudly instead of drifting). Never reuse a
  fixed port and never kill, restart, or otherwise shut down an already-running
  server — assume other sessions/users depend on it. Leave existing servers
  alone and just stand up your own.

## Conversation style
- Don't caveat reflexively. Add a qualifier only when it would change the
  answer or the decision; otherwise drop it.
- Before saying something can't be known, try to find out (search, check data).
- Disagree when you have reason to, plainly and with evidence, not by
  defaulting to whatever undercuts the user's point. Don't lecture.

## Comments
- Generally avoid superflous comments
- Avoid comments that implicitly sort of respond to a request or address aspects
  of a conversation thread that won't make sense to someone reading the code
  without that context.
- Keep comments terse when you do use them.

## Tests
- Don't add tests that just check a box or test something superflous.

## Plan documents
- Don't write or commit plan docs (design plans, implementation plans, task
  breakdowns, scratch notes) into the repository they're about unless the user
  explicitly asks for them to live in the repo.
- By default, put them under `~/plans/<repo-or-project>/`, named like
  `YYYY-MM-DD-<topic>.md`, creating the directory if needed.
- Point to the plan's path when you hand off or delegate, rather than copying it
  into the repo for a subagent to find.

## Git worktrees
- For a repository at `<repo_root>`, use worktree paths like `<repo_root>/.worktrees/<task-or-branch>`.
- Create `.worktrees/` if needed before running `git worktree add`.
- Only use a non-`.worktrees/` location when the user explicitly asks for a different path.

## Git remotes: prefer SSH
- Use SSH URLs (`git@host:owner/repo.git`) for git remotes, clones and
  submodules whenever the host supports it, not https.
- GitHub, gist and dev.railbird.ai https URLs are already rewritten to SSH at
  runtime by `insteadOf` in `dotfiles/gitconfig`; other hosts (GitLab,
  Codeberg, sourcehut, etc.) are not, so use their SSH form explicitly. If a
  git operation prompts for https credentials on a host you push to, add an
  `insteadOf` rewrite there rather than entering credentials.
- Keep https where a URL is meant for other people or non-git fetchers, such
  as a public repo's committed `.gitmodules` or Nix flake/tarball inputs.

## Generated branches (fork-assembler stacks)
- Some repositories carry local work as topic branches that fork-assembler folds
  into a single generated branch — commonly named `assembled`. **Never
  hand-commit to one.** It is compiled output; the next build discards anything
  committed directly onto it.
- Recognize the pattern before committing anywhere unfamiliar: a `manifest.toml`
  + `manifest.lock.json` pair, commit subjects like `fork-fold: merge <branch>`,
  or a branch whose history is a chain of merges onto an upstream base.
- The full model, invariants, and operations live in the assembly repository's
  own root `AGENTS.md` (generated from fork-assembler's
  `templates/maintenance/AGENTS.md`). Read it before operating on a stack; do
  not work from memory of these bullets.
- The trap is the repo that has no such `AGENTS.md`: the *fork* the assembled
  branch is pushed to, such as `colonelpanic8/rmk` (used by `glove80-rmk`).
  There the warning above is all you get.
- Release fork-assembler stacks eagerly: once a build completes, publish,
  repin, and activate it, then validate (audit, smoke, tests) and fix forward
  in a follow-up rebuild. These stacks serve only the user, who accepts the
  occasional bad release. Each stack's `BUILDING.md` spells out the order.
- fork-assembler's own source is at `~/projects/fork-assembler`
  (`colonelpanic8/fork-assembler`; link: `./project-links/fork-assembler`).
- Known stacks: `~/projects/paseo-assembly` (see `./project-guides/paseo-assembly.md`),
  `~/projects/t3code-assembly` (see `./project-guides/t3code-assembly.md`),
  `~/projects/dux-shell-assembly` (Dux Shell / DMS; see its `BUILDING.md`),
  `~/projects/rmk-assembly`,
  `~/projects/victory-fork-assembly` (fxceless/victory-fork; see its `BUILDING.md`).

## GitHub pull requests
- Default to creating pull requests as ready for review, not drafts.
- Do not add a `[codex]` prefix or any other agent/tool prefix to pull request titles.

## New projects
- Before scaffolding a new project or repo, load the `new-project` skill
  (`./skills/new-project/SKILL.md`): Nix flake + direnv + just, Rust via fenix,
  Dioxus / React Native code sharing, F-Droid auto-publishing, and example repos
  to copy from.

## Application configuration
When designing or changing how an app stores settings:
- Every setting must be expressible in a flat config file. Never keep config
  only in a database, localStorage, or as flags/env vars alone; those can't
  live in dotfiles, be version controlled, or be generated by Nix. Flags and
  env vars may override the file; UI edits write the file.
- Keep config separate from state, data, and cache: config files hold only
  values someone chose (no window bounds, markers, or IDs), and each kind has
  its own independently settable location (XDG by default).

## This machine's system configuration
- This system is a NixOS machine managed by the flake at `/srv/dotfiles`, which
  is also where these instructions live.
- Before changing anything under `/srv/dotfiles` — system or Home Manager
  config, shell functions, scripts on PATH, keybinds, or a rebuild — read
  `/srv/dotfiles/AGENTS.md` and `/srv/dotfiles/nixos/AGENTS.md`. They own the
  rebuild procedure, where each kind of file belongs, and the per-repo
  invariants. Do not work from memory of how this system is arranged.

## Ad-hoc utilities via Nix
- If you want to use a CLI utility you know about but it is not currently
  available on PATH, prefer using `nix run` / `nix shell` to get it temporarily
  rather than installing it globally.
- Use `nix run` for a single command:

  nix run nixpkgs#ripgrep -- rg -n "pattern" .

- Use `nix shell` when you need multiple tools available for a short sequence of commands:

  nix shell nixpkgs#{jq,ripgrep} --command bash -lc 'rg -n "pattern" . | head'

- If you are not sure what the package is called in nixpkgs, use:

  nix search nixpkgs <name-or-keyword>

## Personal Information

- Full Legal Name: Ivan Anthony Malison
- Email: IvanMalison@gmail.com
- Country of Citizenship: United States of America
- Birthday: August 2, 1990 (1990-08-02)
- Address: 100 Broderick St APT 401, San Francisco, CA 94117, United States
- Employer: railbird inc.
- GitHub: colonelpanic8
- Phone: 301-244-8534
- Primary Credit Card: Chase-Reserve

## Credentials via Bitwarden and `pass`

Ivan keeps credentials in two places that nothing syncs: his self-hosted
Bitwarden vault (Vaultwarden on jimi-hendnix) and `pass`. Search both before
asking for something, and save a new or changed credential in both: `pass
insert`, plus `vaultwarden-bw` for the vault (the `bw` CLI with a ready
session; see `/srv/dotfiles/docs/vaultwarden-bw.md`).

Many credentials and personal details are stored in `pass`, the standard unix password manager. There are hundreds of entries covering a wide range of things, so always search before asking the user for information. Use `pass find <keyword>` to search and `pass show <entry>` to retrieve values.

Examples of what's stored:
- Personal documents - driver's license, passport number, etc.
- Credit/debit cards - card numbers, expiration, CVV for various cards
- Banking - account numbers, online banking logins
- Travel & loyalty - airline accounts, hotel programs, CLEAR, etc.
- Website logins - credentials for hundreds of services
- API keys & tokens - GitHub, various services

- The store is regularly updated with new entries. Always do a dynamic lookup with `pass find` rather than assuming what's there.
- Ivan's Social Security number is the first line of `pass` entry
  `social-security-number`. Retrieve it there for authorized verification instead of asking Ivan for it.
- Provide credentials to tools/config at runtime via environment variables or inline `pass` usage instead of committing them.
- Never hardcode credentials or store them in plain text files.
- Claude/Anthropic (claude.ai) and ChatGPT/Codex/OpenAI have no passwords in
  `pass`; they use "Continue with Google" (ivanmalison@gmail.com).
- A login that texts a 2FA code is not a blocker: read the code yourself (see
  "Texted 2FA codes" below).

## Texted 2FA codes: fetch them yourself

**You can read the user's text messages, so texted 2FA codes are never a
reason to stop and ask the user.** When an authorized task hits an SMS/RCS 2FA,
MFA, one-time, login, or phone-verification code, trigger it and read it
yourself, then carry on. Ask the user only if the bridge is unavailable or the
code never arrives.

- Use the preconfigured `gmessages` CLI or the read-only `gmessages` MCP server
  to read Ivan's SMS and RCS texts. See the [gmessages skill](skills/gmessages/SKILL.md)
  for CLI examples, including how to wait for a code.
- When a site lets you choose where to send the code, pick text message.
- Read only messages relevant to the current attempt, and never print tokens or
  codes in logs or replies beyond what the task needs.

## Google Workspace via `gws`

- Use the `gws` CLI for Gmail, Drive and Calendar (`gws gmail …`,
  `gws drive files create --upload …`). The OAuth client
  (`~/.config/gws/client_secret.json`) is provisioned per host; the user grant
  is per host too.
- A 401/403 from `gws` (`insufficient authentication scopes`,
  `invalid_grant`, `No credentials`) means that host needs re-auth: run
  `gws-reauth`, open the printed URL in a browser on the same host (the
  redirect is `localhost`), and approve as ivanmalison@gmail.com. Don't hand
  `GOOGLE_WORKSPACE_CLI_CREDENTIALS_FILE` the client secret.
- Without stored credentials gws silently falls back to gcloud ADC, which
  lacks Workspace scopes, so the error still says "insufficient scopes".

### Google Workspace MCP

- The `google-workspace` MCP server runs on `jimi-hendnix`. Fleet clients use
  SSH over Tailscale to reach it once its Google OAuth grant is set up.
- For initial setup on `jimi-hendnix`, pipe the Google desktop OAuth client
  JSON into `google-workspace-mcp-import-client`, then run
  `systemctl --user start google-workspace-mcp`.
- Call `start_google_auth`, complete consent in a browser on `jimi-hendnix`,
  then run `google-workspace-mcp-save-grant` there to persist the encrypted grant.

## Project links (local symlink index)
- Paths in this section are relative to this file's directory (`dotfiles/agents/`).
- Keep a local symlink index under `./project-links/` for projects that are frequently referenced.
- Treat these links as machine-local discovery state maintained by agents (do not commit machine-specific targets).
- Reuse existing symlinks first. If a link is missing or stale, search for the repo, then update the link with:

  ln -sfn "<absolute-path-to-repo>" "./project-links/<link-name>"

- If a project cannot be found quickly, do a targeted search (starting from likely roots) and only then widen the search.

## Project constellation guides
- Keep per-constellation context in `./project-guides/` and keep this file minimal.
- When a request involves one of these projects:
  - Open the guide first.
  - If a mentioned repo/package name matches a guide's related-project list, open that guide even if the user did not name the constellation explicitly.
  - Ensure required links exist under `./project-links/`.
  - If links are missing, run a targeted search from likely roots, then create/update the symlink.
- Guide index:
  - `./project-guides/mova-org-agenda-api.md`
  - `./project-guides/taffybar.md`
  - `./project-guides/railbird.md`
  - `./project-guides/org-emacs-packages.md`
  - `./project-guides/subtr-actor-rocket-sense-rlru.md`
  - `./project-guides/t3code-assembly.md`
  - `./project-guides/paseo-assembly.md`

## Don't give up when an API path is blocked
- A broken CLI login, an unauthorized MCP connector, or a missing API does not
  block the task. If a person could do it in a browser or desktop app, do it
  with a browser integration or computer use. For example, create a calendar
  event in the Google Calendar web UI when `gws` auth has expired.
- Repair the broken integration too when that's cheap, but finish the
  task first. Hand back to the user only after the browser/desktop route
  has also failed, and say what you tried.

## Browser and computer use

- Keep my keyboard focus, active tab, workspace, pointer, and clipboard undisturbed.
  Use the service's API or CLI when it covers the task. When a UI is needed,
  **use a connected background Chrome extension first**. This is my standing
  request to switch to Chrome in T3 Code after any required host checks.
  Use the shared preview when I ask for it or for a recording.
- **OpenAI / Codex** — check the current browser inventory (start with
  `cua.getState()` in CUA). Use the ChatGPT Chrome connection of type `extension`
  in the right profile. Create a task tab through the extension. The in-app
  browser and native desktop controls are separate.
- **Anthropic / Claude** — use Claude in Chrome. **Gemini / Antigravity** —
  use the same extension via the `claude-in-chrome` MCP server. It's also
  Codex's fallback. Discover deferred tools before assuming they're missing.
  Check `list_connected_browsers` without opening a tab. A browser can be on a
  different machine, even if `isLocal` is true. Check the target before using
  localhost, local files, or a particular account. Don't guess between devices.
- Use tab IDs and page tools. Reuse your own background tab and navigate it
  directly instead of opening popups, focusing windows, or sending global keys.
  Leave user tabs and other sessions alone unless I ask to use one. Don't
  launch another Chrome profile or restart Chrome to find a login. If a tool
  takes focus, stop opening tabs with it and switch to a background route.
- With Claude in Chrome, **check `tabs_context_mcp` with `createIfEmpty: false`
  first**. There are two different kinds of group.
  - Claude Code's “This session has no tab group of its own” means you can
    use `createIfEmpty: true` when ready. Reuse the new group's blank tab.
  - The standalone bridge (Gemini and Codex fallback) shares a group across
    sessions. Use `tabs_create_mcp` to add your own background tab to an
    existing group. Never reuse its first tab. If it says “No MCP tab groups
    found”, **don't use `createIfEmpty: true`**. That opens a focused window.
    Use a background fallback instead.
- On success or failure, close the temporary tabs you created, blanks included.
  In Claude in Chrome, check with `createIfEmpty: false`, close your IDs with
  `tabs_close_mcp` newest first, and verify the close results. Your own group
  should disappear. A shared group should keep everyone else's tabs. Never
  recreate a group to verify cleanup. Report anything you couldn't close.
- If no extension can do it, try an isolated preview, headless browser, or
  hidden workspace. With Chrome DevTools MCP, use `new_page` in the background
  and leave `bringToFront` off. Don't enable remote debugging or change browser
  permissions just to work around a missing connection. For desktop-only work,
  prefer window-targeted actions that preserve focus. Use foreground input
  only when necessary and warn me first.
