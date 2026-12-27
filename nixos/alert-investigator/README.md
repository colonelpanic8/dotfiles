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
   polled every five minutes for new, regressed and escalating issues. It
   also watches for a fresh fatal event or a burst of five events in an hour
   in an already open group. Both searches exclude Google Play's pre-launch
   robot. The first poll establishes a baseline. An upgrade from state-only
   cursors checks the last polling interval and skips older events.
2. **Queue.** SQLite in `/var/lib/alert-investigator`. Alerts with the same
   policy, condition and labels (pods and nodes aside) are one problem, and it
   is investigated again only after `cooldown_hours`. Within a Sentry group
   each distinct fatal stack has its own cooldown. The signature uses the
   exception type, library names and functions in the last eight frames.
   Android app frames without symbols use offsets within the loaded library
   so relocation and install paths have no effect. A truncated stack can have a
   different signature. Group counts include other signatures. At most
   `max_per_day` investigations run in 24 hours and the rest wait.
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
     `Python*` pass, `alert-bot` asks Gitea to merge the reviewed head. It
     verifies the merged head and target branch, then uses the PR's
     `merge_commit_sha` to wait for the `railbird-full` image build on `master`
     and dispatch `.gitea/workflows/deploy-api.yaml` with that image tag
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

## Ask about an alert

In `#prod-alerts`, reply in the thread of an investigator report and select
`@Alert Investigator` from Slack's mention menu. For example, ask
“@Alert Investigator did the proposed fix merge into master?” For a Cloud
Monitoring report, reply under the original incident. Mention the bot on
each question. Ordinary conversation and other bots do not trigger replies.

The bot checks the past seven days of reports once a minute. It answers new
mentions only and combines questions received together. It saves progress
in SQLite across restarts. Set `slack.threads.lookback_days`, `poll_seconds`
and `max_per_day` to tune polling and the separate budget of 24 answers per
day. Remove `slack.threads` to disable replies.

The reply model gets the original report, recent discussion and current
merge status for linked Railbird PRs. It runs without tools in an empty
sandbox. It cannot inspect production logs, make code changes, merge PRs or
deploy. A merged PR alone does not establish that a fix has shipped.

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
