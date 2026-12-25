# Alert investigator

`myModules.alertInvestigator` (on `railbird-sf`) has a configurable agent look
into each Railbird production alert, optionally reviews high-confidence API
fixes with a second independent model, merges and deploys approved fixes via
Gitea Actions (canary -> prod with smoke checks), and posts the evaluation to
`#prod-alerts` (tagging configured incident responders whenever human follow-up
is needed).

## How it works

1. **Sources.** Cloud Monitoring policies publish to the
   `monitoring-alerts-investigator` Pub/Sub topic
   (`terraform/modules/alerting/investigator.tf` in `railbird`). Sentry is
   polled for unresolved errors that are new, regressed or escalating; issues
   that exist at first start are skipped, as are those seen only on Google
   Play's pre-launch robot.
2. **Queue.** SQLite in `/var/lib/alert-investigator`. Alerts with the same
   policy, condition and labels (pods and nodes aside) are one problem, and it
   is investigated again only after `cooldown_hours`. At most `max_per_day` runs
   happen in 24 hours; the rest wait.
3. **Investigator agent.** Runs in bubblewrap on fresh clones of `railbird` and
   `railbird-mobile` with a one-hour, read-only GCP token. Both the investigator
   and reviewer models are configurable in `nixos/alert-investigator.nix`
   (`provider = "agy"` or `"claude"`). Currently configured with Gemini Neon
   (`gemini-4-neon-high` via `agy`) as investigator and Claude Opus 5.6
   (`claude-opus-5-6`, `effort = "high"`) as reviewer.
4. **Policy gate + independent review.** For a single-repo `railbird` `bug` fix
   where the investigator reports `confidence = "high"`, deterministic patch
   guardrails check file count, diff size, no binary/submodule changes, and
   allowlisted paths (`railbird/`, `tests/`, excluding `.gitea/`, `terraform/`,
   `alembic/`, `nix/`, `bin/`, `scripts/`, etc.). Passing patches go to a clean
   second-pass reviewer sandbox that sees only the base repo, the diff, and the
   structured summary — never raw alert payloads or logs.
5. **PRs, auto-merge, and deploy.**
   - **Approved high-confidence `railbird` fixes:** pushed to an `alert-bot/*`
     branch on `railbird/railbird` so full CI runs; once `No Python*` and
     `Python*` pass, `alert-bot` merges the PR, waits for the `railbird-full`
     image build on `master`, and dispatches `.gitea/workflows/deploy-api.yaml`
     (which runs targeted canary -> prod Terraform deploys with `checkout_smoke`
     and `api_smoke`).
   - **All other fixes** (medium/low confidence, rejected by policy/reviewer, or
     `railbird-mobile`): pushed to `alert-bot`'s fork (where CI gets no
     secrets) for human review.
6. **Slack & incident responders.** Every post includes the exact model(s)
   responsible. Configured `slack.incident_responders` are tagged only when
   human follow-up is needed (non-high confidence, unmerged PR, manual
   `next_step`, or failed auto-merge/deploy — not on pure noise or clean
   auto-deploys).

Settings are in `nixos/alert-investigator.nix`, rendered to
`/etc/alert-investigator/config.toml`.

## Security model

Alert text, logs and Sentry events can carry input from anyone (the Sentry DSN
ships in the app), so assume the investigator agent can be talked into anything.

- Both investigator and reviewer run in bubblewrap and see only the Nix store,
  their clones and a throwaway home. Neither gets Slack, Gitea, Sentry, or
  deploy credentials. The unit cannot reach this host, the LAN or the tailnet.
- The service never runs git in a tree the agent wrote to: config and hooks
  there could run code. It exports a patch inside the sandbox and applies it in
  a clean clone.
- Unapproved PRs stay on `alert-bot`'s fork, where Gitea CI gets no secrets.
- `alert-bot` has write access to `railbird/railbird` so approved branches can
  run CI and merge once status checks pass, while `master` branch protection
  still blocks direct pushes and requires `No Python*` and `Python*` to pass.
- Production deploys execute in `.gitea/workflows/deploy-api.yaml` (triggered
  only by `workflow_dispatch` on `master`, using a dedicated `DEPLOY_SSH_KEY`
  that `pull_request` workflows never touch, and scoped to canary + API/worker
  Helm releases and smoke checks).

## Secrets

- `alert-investigator.json.age`: `{"claude_token", "gitea_token", "sentry_token",
  "slack_token"}`. The Claude token comes from `claude setup-token`. The Slack
  bot needs `chat:write` and, to reply in an alert's own thread,
  `channels:history`; invite it to the channel.
- `alert-investigator-gcp.json.age`: a key for the `alert-investigator` service
  account (read-only GCP logging/monitoring + Pub/Sub).
- `t3code-antigravity-token.age`: Antigravity OAuth token used when a model is
  configured with `provider = "agy"`.

## Operating it

```sh
journalctl -u alert-investigator -f
sudo systemctl stop alert-investigator    # alerts queue in Pub/Sub for a day
just prod-alert-test                      # in railbird: fires a real test alert
```

`--inject payload.json --dry-run` investigates one Cloud Monitoring payload and
prints the message instead of posting it.
