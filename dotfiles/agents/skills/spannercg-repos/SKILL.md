---
name: spannercg-repos
description: Choose, add, refresh, or remove the repositories in this machine's SpannerCG code graph. Use when asked to index a repo, populate or set up SpannerCG on a machine, check why a graph is missing or stale, or stop indexing a repo. Not needed for ordinary code queries, which go straight to `spannercg_explore`.
---

# SpannerCG repos

Each machine builds and queries its own graph. Nothing lists the repos
centrally: whatever has been added on a machine is what it keeps fresh, and
other machines are unaffected.

`spannercg-repo` manages the set. Use it instead of running `spannercg index` or
`spannercg sync` in a working checkout, which would publish that checkout's
branch and uncommitted changes as the repo's graph.

```bash
spannercg-repo list                       # "refreshed" is kept current; "snapshot" is not
spannercg-repo add ~/projects/foo         # or a git URL; uses the origin remote
spannercg-repo add <repo> --exclude 'vendor/**' --exclude '**/fixtures/'
spannercg-repo add <repo> --no-source     # symbols and relationships only
spannercg-repo refresh [owner/name]       # otherwise every 15 minutes
spannercg-repo remove owner/name          # deletes the graph
```

Graphs follow the remote default branch. Adding a repo that is already a
snapshot converts it, keeping the existing graph where history allows.

## Before enabling it on a host

No host imports `nixos/spannercg.nix` as of 2026-12-23. While idle, Omni's
write log grew by about 270 MB an hour on `jay-lenovo`, reaching 6 GB in a day
against 1.3 GB of graphs. Restarting the container appears to trim it. Add a
scheduled restart and cleanup of its debug logs to the module, and check
free space, before importing it again. T3 Code's `spannercg` MCP server is also
disabled and needs re-enabling.

## Populating a machine

1. Confirm it is ready: `spannercg-repo list` should succeed. If the command or
   database is missing, the host needs `nixos/spannercg.nix` imported in its
   `nixos/machines/` file. If the machine is unconfigured, run
   `spannercg setup --backend omni`.
2. Find candidates under `~/projects` by origin remote and last commit date.
   Collapse several checkouts of one remote into one entry. Favor repos with
   recent commits that agents work in. Leave out forks and upstream clones kept
   for reference, config-only repos, archives, and repos with little code.
3. Show the proposed list and get the user's choice before adding anything.
   Skip this when they already named the repos.
4. Check each choice for vendored code, generated clients, and large fixtures
   (`git ls-files` by directory), and pass those as `--exclude`. The tool applies
   SpannerCG's own recommended excludes too.
5. Add them one at a time, then check a known symbol with `spannercg_explore`,
   passing `repo`.

Omni's free edition is licensed for non-production, non-commercial use. Raise
that before adding an employer's repo, including Railbird's.

## Troubleshooting

- Refresh log: `journalctl --user -u spannercg-refresh`
- Database: `systemctl status docker-spannercg-omni`
- Excludes live in `~/.local/state/spannercg/repos/<owner>/<name>/spannercg.json`.
  To change them, remove the repo and add it again.
- To have agents see the graph, T3 Code needs an MCP server running
  `spannercg serve --mcp --no-watch`. Register it with `t3_mcp_server_update`.
