import json
import os

import pytest

import alert_investigator as ai

HOUR = 3600


def incident(**overrides):
    return {
        "incident": {
            "incident_id": "0.abc",
            "state": "open",
            "policy_name": "Prod Exception",
            "condition_name": "First unexpected exception per logger",
            "url": "https://console.cloud.google.com/monitoring/alerting/alerts/0.abc",
            "resource": {"labels": {"pod_name": "gql-api-1", "project_id": "p"}},
            "metric": {"labels": {"logger": "railbird.server"}},
        }
        | overrides
    }


@pytest.fixture
def store(tmp_path):
    return ai.Store(tmp_path / "alerts.db")


def result(**overrides):
    return {
        "verdict": "bug",
        "headline": "h",
        "evaluation": "e",
        "next_step": "Nothing",
        "pr_urls": [],
        "pr_errors": [],
    } | overrides


def test_same_problem_on_another_pod_shares_a_key_and_another_logger_does_not():
    first = ai.gcp_alert(incident())
    other_pod = ai.gcp_alert(
        incident(
            incident_id="0.def",
            resource={"labels": {"pod_name": "gql-api-2", "project_id": "p"}},
        )
    )
    other_logger = ai.gcp_alert(
        incident(metric={"labels": {"logger": "railbird.hatchet"}})
    )
    assert first.key == other_pod.key != other_logger.key
    assert ai.gcp_alert(incident(state="closed")) is None


def test_repeats_wait_for_the_cooldown(store):
    alert = ai.gcp_alert(incident())
    assert store.record(alert, 24 * HOUR, now=0)
    assert not store.record(alert, 24 * HOUR, now=1)
    row = store.claim(now=2)
    assert row["occurrences"] == 2
    # A repeat while the agent works must not queue a second run.
    assert not store.record(alert, 24 * HOUR, now=3)
    store.finish(alert.key, result(), now=4)
    assert not store.record(alert, 24 * HOUR, now=5)
    assert store.claim(now=6) is None
    assert store.record(alert, 24 * HOUR, now=4 + 24 * HOUR)
    assert json.loads(store.claim(now=5 + 24 * HOUR)["result"])["headline"] == "h"


class FakeSlack:
    def __init__(self):
        self.posts = []

    def post(self, text, row=None):
        self.posts.append(text)


class FakeInvestigator:
    def __init__(self, outcome):
        self.outcome = outcome
        self.calls = 0

    def investigate(self, row):
        self.calls += 1
        if isinstance(self.outcome, Exception):
            raise self.outcome
        return self.outcome


def service(store, outcome, limit=10):
    config = {"agent": {"max_per_day": limit}, "cooldown_hours": 24}
    made = ai.Service(config, store, FakeInvestigator(outcome), FakeSlack(), {})
    made.stop.wait = lambda _delay: False
    return made


def test_daily_limit_keeps_alerts_queued_and_says_so_once(store):
    for logger in ("a", "b"):
        labels = {"labels": {"logger": logger}}
        store.record(ai.gcp_alert(incident(metric=labels)), HOUR, now=0)
    made = service(store, result(), limit=1)
    assert made.work_once(now=10)
    assert not made.work_once(now=20)
    assert not made.work_once(now=30)
    assert len(made.slack.posts) == 2
    assert made.work_once(now=10 + 86401)


def test_a_failing_agent_is_retried_once_and_then_reported(store):
    store.record(ai.gcp_alert(incident()), HOUR, now=0)
    made = service(store, RuntimeError("boom"))
    assert made.work_once(now=1)
    assert made.slack.posts == []
    assert made.work_once(now=2)
    assert not made.work_once(now=3)
    assert made.investigator.calls == 2
    assert "failed twice" in made.slack.posts[0]


def test_slack_text_neutralises_mentions_and_keeps_pr_links(store):
    alert = ai.gcp_alert(incident())
    store.record(alert, HOUR)
    text = ai.slack_text(
        store.claim(),
        result(
            headline="<!channel> down",
            evaluation="x" * 5000,
            pr_urls=["https://dev.railbird.ai/railbird/railbird/pulls/1"],
        ),
    )
    assert "<!channel>" not in text
    assert text.endswith("<https://dev.railbird.ai/railbird/railbird/pulls/1>")
    assert "*Next:*" not in text


class FakeSentry(ai.SentrySource):
    def __init__(self, issues):
        config = {
            "url": "https://us.sentry.io",
            "org": "o",
            "query": "",
            "min_users": 1,
            "poll_minutes": 5,
        }
        super().__init__(config, "token")
        self.issues = issues

    def _get(self, path, **params):
        return self.issues if path == "/issues/" else {"entries": []}


def test_sentry_skips_the_backlog_then_queues_new_and_regressed_issues(store):
    def issue(number, substatus, users=1):
        return {
            "id": number,
            "shortId": f"RB-{number}",
            "title": "t",
            "substatus": substatus,
            "userCount": users,
        }

    sentry = FakeSentry([issue("1", "ongoing")])
    sentry.poll(store, 0)
    assert store.claim() is None

    sentry.issues = [
        issue("1", "ongoing"),
        issue("2", "new"),
        issue("3", "new", users=0),
        issue("4", "ongoing"),  # Old, but not among the issues skipped at first.
    ]
    sentry.poll(store, 0)
    sentry.poll(store, 0)
    assert store.claim()["key"] == "sentry:2"
    assert store.claim() is None

    sentry.issues = [issue("1", "regressed")]
    sentry.poll(store, 0)
    assert store.claim()["key"] == "sentry:1"


def test_sentry_event_keeps_logged_context_but_not_the_user():
    trimmed = ai.trim_event(
        {
            "user": {"id": "51"},
            "tags": [{"key": "user", "value": "id:51"}, {"key": "os", "value": "A"}],
            "context": {"context_0": "ERROR_CODE_DECODING_FAILED", "userId": 51},
        }
    )
    assert trimmed["context"] == {"context_0": "ERROR_CODE_DECODING_FAILED"}
    assert trimmed["tags"] == [{"key": "os", "value": "A"}]
    assert "user" not in trimmed


def test_agent_files_are_read_without_following_links(tmp_path):
    secret = tmp_path / "secret"
    secret.write_text("s")
    planted = tmp_path / "railbird.patch"
    os.symlink(secret, planted)
    with pytest.raises(OSError):
        ai.read_untrusted(planted, 10)
    with pytest.raises(ValueError):
        ai.read_untrusted(secret, 0)


def test_answer_goes_in_the_alerts_opening_message(monkeypatch):
    def message(ts, text, **extra):
        return {"ts": ts, "text": f"/alerts/{text}?channelType=slack", **extra}

    def call(self, method, **body):
        assert "." not in body["oldest"]
        return {
            "messages": [
                message("4", "0.abc"),
                message("3", "0.abc", subtype="bot_message"),
                message("2", "0.abc", subtype="bot_message"),
                message("1", "0.other", subtype="bot_message"),
            ]
        }

    monkeypatch.setattr(ai.Slack, "_call", call)
    slack = ai.Slack("C1", "token")
    url = "https://console.cloud.google.com/monitoring/alerting/alerts/{}?project=p"
    seen = 1797985695.9022768
    assert slack.find_thread({"url": url.format("0.abc"), "last_seen": seen}) == "2"
    assert slack.find_thread({"url": url.format("0.none"), "last_seen": seen}) is None


def test_gitea_api_sends_empty_json_body_for_empty_post(monkeypatch, tmp_path):
    calls = []

    def fake_request(method, url, **kwargs):
        calls.append((method, url, kwargs))
        return object()

    monkeypatch.setattr(ai.requests, "request", fake_request)
    gitea = ai.Gitea(
        {
            "url": "https://dev.railbird.ai",
            "owner": "railbird",
            "bot": "alert-bot",
            "bot_email": "alert-bot@noreply.dev.railbird.ai",
            "repos": ["railbird"],
        },
        "secret",
        tmp_path,
    )
    gitea.api("GET", "/repos/alert-bot/railbird")
    gitea.api("POST", "/repos/railbird/railbird/forks")
    assert "json" not in calls[0][2]
    assert calls[1][2]["json"] == {}


def test_model_attribution_in_resolve_pr_and_slack(monkeypatch, store, tmp_path):
    assert (
        ai.resolve_model(
            {
                "modelUsage": {
                    "claude-haiku-4-5": {"costUSD": 0.02, "outputTokens": 50},
                    "claude-opus-5-6-20261201": {"costUSD": 2.1, "outputTokens": 900},
                }
            },
            "claude-opus-5-6",
        )
        == "claude-opus-5-6-20261201"
    )
    assert ai.resolve_model({}, "claude-opus-5-6") == "claude-opus-5-6"

    alert = ai.gcp_alert(incident())
    store.record(alert, HOUR)
    row = store.claim()
    text = ai.slack_text(
        row,
        result(
            model="claude-opus-5-6",
            effort="high",
            pr_urls=["https://dev.railbird.ai/railbird/railbird/pulls/1"],
        ),
    )
    assert "_Model: `claude-opus-5-6` (effort: high)_" in text

    opened = []

    class FakeGitea:
        owner = "railbird"

        def open_pr(
            self, name, base, patch, branch, title, body, scratch, *, same_repo=False
        ):
            opened.append((same_repo, body))
            return {
                "url": "https://dev.railbird.ai/railbird/railbird/pulls/2",
                "number": 2,
                "head_sha": "deadbeef",
            }

    scratch = tmp_path / "scratch"
    scratch.mkdir()
    monkeypatch.setenv("AGENT_PATH", "/bin")
    inv = ai.Investigator(
        {
            "agent": {"model": "claude-opus-5-6", "effort": "high"},
            "repo_hints": {},
            "gcp_project": "p",
        },
        tmp_path,
        FakeGitea(),
        "token",
        None,
    )
    answer = result(
        model="claude-opus-5-6",
        effort="high",
        prs=[{"repo": "railbird", "title": "Fix it", "body": "Details"}],
    )
    patch = b"diff --git a/railbird/foo.py b/railbird/foo.py\n+x = 1\n"
    inv._propose(row, "railbird", "abc123", patch, ["railbird"], answer, scratch)
    assert opened[0][0] is False
    assert "using `claude-opus-5-6` (effort: high)" in opened[0][1]


def test_patch_policy_guardrails():
    policy = {
        "enabled": True,
        "repos": ["railbird"],
        "allowed_prefixes": ["railbird/", "tests/"],
        "denied_patterns": [".gitea/", "terraform/", "alembic/"],
        "max_files": 2,
        "max_lines": 5,
    }
    good_patch = (
        b"diff --git a/railbird/api.py b/railbird/api.py\n"
        b"--- a/railbird/api.py\n"
        b"+++ b/railbird/api.py\n"
        b"@@ -1 +1 @@\n"
        b"-old\n"
        b"+new\n"
    )
    high = result(verdict="bug", confidence="high")
    ok, _ = ai.check_patch_policy("railbird", good_patch, high, ["railbird"], policy)
    assert ok

    # Medium confidence, wrong repo, multi-repo, restricted path, binary, submodule, too big
    assert not ai.check_patch_policy(
        "railbird",
        good_patch,
        result(verdict="bug", confidence="medium"),
        ["railbird"],
        policy,
    )[0]
    assert not ai.check_patch_policy(
        "railbird-mobile", good_patch, high, ["railbird-mobile"], policy
    )[0]
    assert not ai.check_patch_policy(
        "railbird", good_patch, high, ["railbird", "railbird-mobile"], policy
    )[0]
    wf_patch = b"diff --git a/.gitea/workflows/x.yaml b/.gitea/workflows/x.yaml\n+hi\n"
    assert not ai.check_patch_policy("railbird", wf_patch, high, ["railbird"], policy)[
        0
    ]
    tf_patch = b"diff --git a/terraform/main.tf b/terraform/main.tf\n+hi\n"
    assert not ai.check_patch_policy("railbird", tf_patch, high, ["railbird"], policy)[
        0
    ]
    bin_patch = (
        b"diff --git a/railbird/a.bin b/railbird/a.bin\nGIT binary patch\nliteral 1\n"
    )
    assert not ai.check_patch_policy("railbird", bin_patch, high, ["railbird"], policy)[
        0
    ]
    sub_patch = (
        b"diff --git a/railbird/sub b/railbird/sub\n"
        b"old mode 160000\n"
        b"+Subproject commit abcdef\n"
    )
    assert not ai.check_patch_policy("railbird", sub_patch, high, ["railbird"], policy)[
        0
    ]
    big_patch = b"diff --git a/railbird/a.py b/railbird/a.py\n" + b"+line\n" * 6
    assert not ai.check_patch_policy("railbird", big_patch, high, ["railbird"], policy)[
        0
    ]


def test_run_model_supports_agy_provider(monkeypatch, tmp_path):
    captured = {}

    def fake_run(cmd, **kwargs):
        captured["cmd"] = cmd
        captured["input"] = kwargs.get("input")
        return type(
            "Done",
            (),
            {
                "returncode": 0,
                "stdout": json.dumps(
                    {
                        "status": "SUCCESS",
                        "structured_output": {
                            "approved": True,
                            "confidence": "high",
                            "reason": "ok",
                        },
                    }
                ),
                "stderr": "",
            },
        )()

    monkeypatch.setenv("AGENT_PATH", "/bin")
    monkeypatch.setattr(ai.subprocess, "run", fake_run)
    work, home = tmp_path / "work", tmp_path / "home"
    work.mkdir()
    home.mkdir()
    inv = ai.Investigator(
        {
            "agent": {"provider": "agy", "model": "gemini-4-neon-high"},
            "repo_hints": {},
            "gcp_project": "p",
        },
        tmp_path,
        object(),
        "claude-tok",
        None,
        antigravity_token=b'{"access_token":"secret"}',
    )
    parsed, meta = inv._run_model(
        {"provider": "agy", "model": "gemini-4-neon-high", "timeout_minutes": 10},
        work,
        home,
        {},
        "review this",
        ai.REVIEW_SCHEMA,
    )
    assert parsed["approved"] is True
    assert meta["model"] == "gemini-4-neon-high"
    assert (
        home / ".gemini/antigravity-cli/antigravity-oauth-token"
    ).read_bytes() == b'{"access_token":"secret"}'
    assert "agy" in captured["cmd"]
    assert "--no-server" in captured["cmd"]
    assert captured["input"] is None


def test_auto_merge_and_deploy_flow_and_rejection(monkeypatch, store, tmp_path):
    alert = ai.gcp_alert(incident())
    store.record(alert, HOUR)
    row = store.claim()

    class FakeGitea:
        owner = "railbird"
        url = "https://dev.railbird.ai"

        def __init__(self):
            self.calls = []

        def open_pr(
            self, name, base, patch, branch, title, body, scratch, *, same_repo=False
        ):
            self.calls.append(("open_pr", name, branch, same_repo, body))
            return {
                "url": "https://dev.railbird.ai/railbird/railbird/pulls/42",
                "number": 42,
                "head_sha": "headsha42",
            }

        def wait_for_statuses(
            self, name, sha, prefixes, timeout_s, *, require_combined_success=False
        ):
            self.calls.append(("wait", sha, tuple(prefixes), require_combined_success))
            return [
                {
                    "context": prefixes[0],
                    "status": "success",
                    "target_url": "/railbird/railbird/actions/runs/99",
                }
            ]

        def merge_pr(self, name, number):
            self.calls.append(("merge", name, number))
            return "mergesha99"

        def dispatch_workflow(self, name, workflow, ref, inputs):
            self.calls.append(("dispatch", name, workflow, ref, inputs))

    policy = {
        "enabled": True,
        "repos": ["railbird"],
        "allowed_prefixes": ["railbird/", "tests/"],
        "denied_patterns": [".gitea/"],
        "max_files": 10,
        "max_lines": 100,
        "required_checks": ["No Python", "Python"],
        "deploy_workflow": "deploy-api.yaml",
        "deploy_check": "Deploy API (canary -> prod)",
    }
    patch = b"diff --git a/railbird/x.py b/railbird/x.py\n-a\n+b\n"
    monkeypatch.setenv("AGENT_PATH", "/bin")

    # Approved -> same_repo PR, CI wait, merge, image wait, deploy dispatch + wait
    gitea = FakeGitea()
    inv = ai.Investigator(
        {
            "agent": {"provider": "agy", "model": "gemini-4-neon-high"},
            "reviewer": {
                "provider": "claude",
                "model": "claude-opus-5-6",
                "effort": "high",
            },
            "auto_merge": policy,
            "repo_hints": {},
            "gcp_project": "p",
        },
        tmp_path,
        gitea,
        "tok",
        None,
    )

    def fake_review(row, name, base, patch, answer, title, body, scratch):
        answer["reviewer_model"] = "claude-opus-5-6"
        answer["reviewer_effort"] = "high"
        return {"approved": True, "confidence": "high", "reason": "clean fix"}

    monkeypatch.setattr(inv, "_review_patch", fake_review)
    scratch = tmp_path / "s1"
    scratch.mkdir()
    ans = result(
        verdict="bug",
        confidence="high",
        model="gemini-4-neon-high",
        deployments=[],
        prs=[{"repo": "railbird", "title": "Fix bug", "body": "Body"}],
    )
    inv._propose(row, "railbird", "base1", patch, ["railbird"], ans, scratch)
    assert gitea.calls[0][:4] == (
        "open_pr",
        "railbird",
        f"alert-bot/{row['key'].replace(':', '-')}",
        True,
    )
    assert ("merge", "railbird", 42) in gitea.calls
    assert (
        "dispatch",
        "railbird",
        "deploy-api.yaml",
        "master",
        {"image_tag": "mergesha99"},
    ) in gitea.calls
    assert ans["deployments"][0]["status"] == "deployed"
    msg = ai.slack_text(row, ans, responders=["U05N3JJ8UKU"])
    assert ":rocket: *Auto-merged & deployed (canary -> prod):*" in msg
    assert (
        "`gemini-4-neon-high` (investigator), `claude-opus-5-6` (effort: high) (reviewer)"
        in msg
    )
    assert "<@U05N3JJ8UKU>" not in msg

    # Reviewer rejects -> fork PR only, no merge/deploy, responder tagged in Slack
    gitea2 = FakeGitea()
    inv.gitea = gitea2

    def fake_reject(row, name, base, patch, answer, title, body, scratch):
        answer["reviewer_model"] = "claude-opus-5-6"
        answer["reviewer_effort"] = "high"
        return {
            "approved": False,
            "confidence": "medium",
            "reason": "needs migration check",
        }

    monkeypatch.setattr(inv, "_review_patch", fake_reject)
    scratch2 = tmp_path / "s2"
    scratch2.mkdir()
    ans2 = result(
        verdict="bug",
        confidence="high",
        model="gemini-4-neon-high",
        deployments=[],
        prs=[{"repo": "railbird", "title": "Fix bug", "body": "Body"}],
    )
    inv._propose(row, "railbird", "base1", patch, ["railbird"], ans2, scratch2)
    assert gitea2.calls[0][3] is False
    assert len(gitea2.calls) == 1
    assert ans2["deployments"] == []
    msg2 = ai.slack_text(row, ans2, responders=["U05N3JJ8UKU"])
    assert "*Fix proposed:*" in msg2
    assert "_Review held auto-merge:_ needs migration check" in msg2
    assert "*Follow-up:* <@U05N3JJ8UKU>" in msg2


def test_incident_responder_tagging_rules(store):
    alert = ai.gcp_alert(incident())
    store.record(alert, HOUR)
    row = store.claim()

    # Pure noise: no ping
    noise = result(verdict="noise", confidence="high", next_step="Nothing")
    assert not ai.needs_responder(noise)
    assert "<@U1>" not in ai.slack_text(row, noise, responders=["U1"])

    # Noise with manual next step: ping
    noise_action = result(
        verdict="noise", confidence="high", next_step="Archive in Sentry"
    )
    assert ai.needs_responder(noise_action)

    # Low/medium confidence bug without PR: ping
    uncertain = result(verdict="bug", confidence="medium", next_step="Nothing")
    assert ai.needs_responder(uncertain)
    assert "*Follow-up:* <@U1>" in ai.slack_text(row, uncertain, responders=["U1"])

    # Failed deploy: ping
    failed_deploy = result(
        verdict="bug",
        confidence="high",
        pr_urls=["https://dev.railbird.ai/railbird/railbird/pulls/1"],
        deployments=[
            {
                "pr_url": "https://dev.railbird.ai/railbird/railbird/pulls/1",
                "status": "deploy_failed",
                "detail": "smoke failed",
            }
        ],
    )
    assert ai.needs_responder(failed_deploy)
    msg = ai.slack_text(row, failed_deploy, responders=["U1"])
    assert "Auto-merge/deploy failed (deploy)" in msg
    assert "*Follow-up:* <@U1>" in msg


def test_wait_for_statuses_polls_and_detects_failure(monkeypatch, tmp_path):
    responses = iter(
        [
            {
                "state": "pending",
                "statuses": [{"context": "Python / Checks", "status": "pending"}],
            },
            {
                "state": "success",
                "statuses": [
                    {"context": "No Python / No Python", "status": "success"},
                    {"context": "Python / Checks", "status": "success"},
                ],
            },
        ]
    )

    class FakeResp:
        def __init__(self, payload):
            self._payload = payload

        def raise_for_status(self):
            pass

        def json(self):
            return self._payload

    gitea = ai.Gitea(
        {
            "url": "https://dev.railbird.ai",
            "owner": "railbird",
            "bot": "alert-bot",
            "bot_email": "alert-bot@noreply.dev.railbird.ai",
            "repos": ["railbird"],
        },
        "tok",
        tmp_path,
    )
    monkeypatch.setattr(
        gitea, "api", lambda method, path, **body: FakeResp(next(responses))
    )
    monkeypatch.setattr(ai.time, "sleep", lambda _: None)
    matched = gitea.wait_for_statuses(
        "railbird", "abc123", ["No Python", "Python"], 60, require_combined_success=True
    )
    assert len(matched) == 2

    monkeypatch.setattr(
        gitea,
        "api",
        lambda method, path, **body: FakeResp(
            {
                "state": "failure",
                "statuses": [
                    {
                        "context": "Python / Fast Tests",
                        "status": "failure",
                        "description": "failed",
                    }
                ],
            }
        ),
    )
    with pytest.raises(RuntimeError, match="Python / Fast Tests"):
        gitea.wait_for_statuses("railbird", "abc123", ["No Python", "Python"], 60)
