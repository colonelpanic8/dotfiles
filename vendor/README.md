# vendor

Upstream repositories carried as squashed `git subtree`s. Skills are exposed by
symlinking into `dotfiles/agents/skills/`. Update with
`just update-vendored-skills`; don't edit vendored files in place unless the
change should be carried as a local patch on top of upstream.

| Path | Upstream |
| --- | --- |
| `janestreet-agent-skills` | https://github.com/janestreet/agent_skills |
