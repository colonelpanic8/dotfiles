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

        def open_pr(self, name, base, patch, branch, title, body, scratch):
            opened.append(body)
            return "https://dev.railbird.ai/railbird/railbird/pulls/2"

    work, home, scratch = (tmp_path / n for n in ("work", "home", "scratch"))
    for d in (work, home, scratch):
        d.mkdir()
    (work / "railbird.patch").write_text("From 0000\nSubject: fix\n")
    monkeypatch.setenv("AGENT_PATH", "/bin")
    monkeypatch.setattr(ai, "run", lambda *a, **kw: None)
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
    inv._propose(row, "railbird", "abc123", answer, work, home, scratch)
    assert "using `claude-opus-5-6` (effort: high)" in opened[0]
