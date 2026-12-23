# Alert investigator

`myModules.alertInvestigator` (on `railbird-sf`) has a Claude agent look into
each Railbird production alert. The agent decides whether a fix is warranted;
the service opens the PRs on dev.railbird.ai and posts the evaluation to
#prod-alerts.

## How it works

1. **Sources.** Cloud Monitoring policies publish to the
   `monitoring-alerts-investigator` Pub/Sub topic (`terraform/modules/alerting/investigator.tf`
   in railbird). Sentry is polled for unresolved errors that are new,
   regressed or escalating; issues that exist at first start are skipped.
2. **Queue.** SQLite in `/var/lib/alert-investigator`. Alerts with the same
   policy, condition and labels (pods and nodes aside) are one problem, and it is
   investigated again only after `cooldown_hours`. At most `max_per_day` runs
   happen in 24 hours; the rest wait.
3. **Agent.** `claude -p` runs on fresh clones of railbird and railbird-mobile
   with a one-hour, read-only GCP token.
4. **PRs.** The agent's commits are exported as a patch and pushed to
   `alert-bot`'s fork.

Settings are in `nixos/alert-investigator.nix`, rendered to
`/etc/alert-investigator/config.toml`.

## Security model

Alert text, logs and Sentry events can carry input from anyone (the Sentry DSN
ships in the app), so assume the agent can be talked into anything.

- It runs in bubblewrap and sees only the Nix store, its clones and a
  throwaway home. It gets a Claude token and the GCP token, not the Slack, Gitea
  or Sentry ones. The unit cannot reach this host, the LAN or the tailnet.
- The service never runs git in a tree the agent wrote to: config and hooks
  there could run code. It exports a patch inside the sandbox and applies it in a
  clean clone.
- `alert-bot` can only read the real repositories. Its PRs come from forks,
  where Gitea CI gets no secrets. Railbird's CI decrypts production secrets, so
  read the diff before pushing a bot branch to the main repository.

What remains exposed: the agent can read production logs and has internet
access.

## Secrets

- `alert-investigator.json.age`: `{"claude_token", "gitea_token", "sentry_token",
  "slack_token"}`. The Claude token comes from `claude setup-token`. The Slack bot
  needs `chat:write` and, to reply in an alert's own thread, `channels:history`;
  invite it to the channel.
- `alert-investigator-gcp.json.age`: a key for the `alert-investigator` service
  account. The Cloud Monitoring source is off until this file exists.

## Operating it

```sh
journalctl -u alert-investigator -f
sudo systemctl stop alert-investigator    # alerts queue in Pub/Sub for a day
just prod-alert-test                      # in railbird: fires a real test alert
```

`--inject payload.json --dry-run` investigates one Cloud Monitoring payload and
prints the message instead of posting it.
