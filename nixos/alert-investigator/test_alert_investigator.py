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
            "event_query": "level:[error,fatal] !os.build:robot",
            "min_users": 1,
            "poll_minutes": 5,
        }
        super().__init__(config, "token")
        self.issues = issues
        self.pages = []
        self.requests = []

    def _get(self, path, **params):
        return self.issues if path == "/issues/" else {"entries": []}

    def _page(self, path, **params):
        assert path.endswith("/events/")
        assert params["query"] == self.event_query and params["full"] == "true"
        self.requests.append(params["cursor"])
        page = self.pages.pop(0)
        return page, "next" if self.pages else None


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


def ongoing(level="fatal"):
    return {
        "id": "42",
        "shortId": "APP-42",
        "title": "abort",
        "level": level,
        "userCount": 1,
        "count": "19",
        "substatus": "ongoing",
        "lastSeen": "2026-12-24T00:00:00Z",
    }


def crash(minute, symbol="APerformanceHint_closeSession"):
    frames = [
        {
            "package": f"/data/app/{minute}/libvision.so",
            "instructionAddr": hex(512 * minute),
        },
        {"function": symbol, "package": "libandroid.so"},
        {"function": "abort", "package": "libc.so"},
    ]
    return {
        "dateCreated": f"2026-12-25T17:{minute:02d}:00Z",
        "eventID": str(minute),
        "release": {"version": "1.8.7"},
        "entries": [
            {
                "type": "exception",
                "data": {
                    "values": [
                        {"type": "SIGABRT", "stacktrace": {"frames": frames}},
                    ]
                },
            }
        ],
    }


def test_unsymbolicated_app_frames_distinguish_call_sites_across_relocations():
    def signature(installation, base, offset):
        event = crash(installation)
        frame = event["entries"][0]["data"]["values"][0]["stacktrace"]["frames"][0]
        frame["instructionAddr"] = hex(base + offset)
        event["entries"].append(
            {
                "type": "debugmeta",
                "data": {
                    "images": [{"code_file": frame["package"], "image_addr": hex(base)}]
                },
            }
        )
        return ai.crash_signature(event)

    assert signature(1, 0x1000, 0x123) == signature(2, 0x8000, 0x123)
    assert signature(1, 0x1000, 0x123) != signature(1, 0x1000, 0x456)


def test_ongoing_fatal_uses_fresh_stack_and_deduplicates_across_polls_and_restarts(
    store, monkeypatch
):
    monkeypatch.setattr(ai.time, "time", lambda: ai.sentry_time("2026-12-25T16:00:00Z"))
    issue = ongoing()
    sentry = FakeSentry([issue])
    sentry.poll(store, 24 * HOUR)
    assert store.claim() is None
    issue["lastSeen"] = crash(17)["dateCreated"]
    sentry.pages = [[crash(17)]]
    sentry.poll(store, 24 * HOUR)
    first = store.claim()
    assert first["key"].startswith("sentry:42:")
    assert json.loads(first["details"])["event"]["eventID"] == "17"
    store.finish(first["key"], result())

    restarted = FakeSentry([issue])
    restarted.poll(store, 24 * HOUR)
    assert not restarted.requests
    issue["lastSeen"] = crash(26)["dateCreated"]
    restarted.pages = [[crash(26), crash(25)], [crash(21, "OtherMethod"), crash(17)]]
    restarted.poll(store, 24 * HOUR)
    assert restarted.requests == [None, "next"]
    second = store.claim()
    assert second["key"] != first["key"]
    assert json.loads(second["details"])["event"]["eventID"] == "21"
    assert store.claim() is None


def test_spike_in_an_ongoing_error_crosses_a_poll_boundary(store, monkeypatch):
    monkeypatch.setattr(ai.time, "time", lambda: ai.sentry_time("2026-12-25T16:00:00Z"))
    issue = ongoing("error")
    sentry = FakeSentry([issue])
    sentry.poll(store, 0)
    events = [{"dateCreated": crash(n)["dateCreated"]} for n in (35, 33, 31, 30, 29)]
    issue["lastSeen"] = events[1]["dateCreated"]
    sentry.pages = [events[1:] + [{"dateCreated": "2026-12-25T15:01:00Z"}]]
    sentry.poll(store, 0)
    assert store.claim() is None
    issue["lastSeen"] = events[0]["dateCreated"]
    sentry.pages = [events]
    sentry.poll(store, 0)
    row = store.claim()
    assert json.loads(row["details"])["trigger"] == "5+ events in 60 minutes"
    store.finish(row["key"], result())
    sentry.poll(store, 0)
    assert store.claim() is None


def test_legacy_sentry_cursors_skip_backlog_and_retry_missing_fresh_events(
    store, monkeypatch
):
    monkeypatch.setattr(ai.time, "time", lambda: ai.sentry_time("2026-12-25T17:20:00Z"))
    store.set_cursors({"sentry": "1", "sentry:42": "ongoing"})
    issue = ongoing()
    sentry = FakeSentry([issue])
    sentry.poll(store, 0)
    assert not sentry.requests
    issue["lastSeen"] = crash(19)["dateCreated"]
    sentry.pages = [[]]
    sentry.poll(store, 0)
    assert store.claim() is None
    sentry.pages = [[crash(19)]]
    sentry.poll(store, 0)
    assert store.claim()["key"].startswith("sentry:42:")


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


class ThreadSlack(ai.Slack):
    def __init__(self):
        super().__init__("C1", "secret")
        self.root = {
            "ts": "1.000000",
            "user": "UBOT",
            "text": "Headline\nSentry: <https://sentry.io/issues/1/|abort>",
        }
        self.history = [self.root]
        self.replies = [self.root]
        self.posts = []

    def add(self, ts, text, user="U1", **extra):
        self.replies.append({"ts": str(ts), "user": user, "text": text, **extra})
        self.root["latest_reply"] = str(ts)

    def _call(self, method, **body):
        if method == "auth.test":
            return {"user_id": "UBOT"}
        assert body["channel"] == "C1"
        if method == "conversations.history":
            assert "." not in body["oldest"]
            return {"messages": self.history}
        if method == "conversations.replies":
            assert body["ts"] == self.root["ts"]
            if body["cursor"]:
                return {"messages": self.replies[2:]}
            return {
                "messages": self.replies[:2],
                "response_metadata": {"next_cursor": "p2"},
            }
        assert method == "chat.postMessage"
        self.posts.append(body)
        return {"ok": True}


class Answerer:
    def __init__(self):
        self.calls = []

    def answer_thread(self, config, report, messages):
        self.calls.append((report, messages))
        return "An answer"


THREADS = {"poll_seconds": 60, "lookback_days": 7, "max_per_day": 2}


def test_only_new_human_mentions_in_our_alert_threads_are_answered(store, monkeypatch):
    slack, agent = ThreadSlack(), Answerer()
    monkeypatch.setattr(ai.time, "time", lambda: 100.0)
    slack.add(99, "<@UBOT> historical question")
    slack.history.append(
        {
            "user": "someone",
            "ts": "2",
            "latest_reply": "150",
            "text": "Sentry: <https://example.com|not ours>",
        }
    )
    threads = ai.SlackThreads(THREADS, slack, agent)
    threads.poll(store, 0)
    slack.add(101, "<@UBOT> loop", user="UBOT", bot_id="B1")
    slack.add(102, "<@UBOT> bot", user="U2", bot_id="B2")
    slack.add(103, "<@UBOT> edit", subtype="message_changed")
    slack.add(104, "<@OTHER> can you take this?")
    threads.poll(store, 0)
    assert not agent.calls and not slack.posts

    slack.add(105, "<@UBOT> What broke?")
    slack.add(106, "<@UBOT> Is it fixed?")
    threads.poll(store, 0)
    assert len(agent.calls) == 1
    report, context = agent.calls[0]
    assert report == slack.root["text"]
    assert [m["text"] for m in context if m["role"] == "question"] == [
        "@investigator What broke?",
        "@investigator Is it fixed?",
    ]
    assert len(slack.posts) == 1
    assert slack.posts[0]["thread_ts"] == slack.root["ts"]
    assert "reply_broadcast" not in slack.posts[0]
    restarted = ai.SlackThreads(THREADS, slack, agent)
    restarted.poll(store, 0)
    assert len(slack.posts) == 1
    slack.add(107, "<@UBOT> And when?", subtype="thread_broadcast")
    slack.add(108, "An answer", user="UBOT", bot_id="B1")
    restarted.poll(store, 0)
    assert len(agent.calls) == 2
    assert agent.calls[-1][1][-1]["text"] == "@investigator And when?"
    slack.add(109, "<@UBOT> Anything else?")
    restarted.poll(store, 0)
    assert "limit" in slack.posts[-1]["text"]
    assert len(agent.calls) == 2
    assert store.runs_since(0) == 0


@pytest.mark.parametrize("delivered", [False, True])
def test_gcp_broadcast_retries_slack_without_repeating_the_model(
    store, monkeypatch, delivered
):
    monkeypatch.setattr(ai.time, "time", lambda: 100.0)
    slack, agent = ThreadSlack(), Answerer()
    slack.root.update(user="UCLOUD", text="Incident")
    slack.add(
        95,
        "Report\nGCP: <https://console.cloud.google.com/alerts/42|error>",
        user="UBOT",
        bot_id="B1",
        thread_ts=slack.root["ts"],
        subtype="thread_broadcast",
    )
    slack.history.insert(0, slack.replies[-1])
    threads = ai.SlackThreads(THREADS, slack, agent)
    threads.poll(store, 0)
    slack.add(103, "<@UBOT> Why?")

    def timeout(root, text):
        if delivered:
            slack.add(104, text, user="UBOT", bot_id="B1")
        raise ai.requests.Timeout()

    monkeypatch.setattr(threads, "send", timeout)
    threads.poll(store, 0)
    restarted = ai.SlackThreads(THREADS, slack, agent)
    restarted.poll(store, 0)
    assert len(agent.calls) == 1
    assert len(slack.posts) == int(not delivered)
    if slack.posts:
        assert slack.posts[0]["thread_ts"] == slack.root["ts"]
        assert slack.posts[0]["text"] == "An answer"


def test_thread_sandbox_only_receives_the_conversation_and_fetched_pr_state(
    monkeypatch, tmp_path
):
    monkeypatch.setenv("AGENT_PATH", "/bin")
    cfg = {"agent": {}, "gcp_project": "proj", "repo_hints": {}}
    gitea = ai.Gitea(
        {
            "url": "https://dev.example",
            "owner": "org",
            "bot": "bot",
            "bot_email": "b@test",
            "repos": ["mobile"],
        },
        "git-secret",
        tmp_path,
    )
    calls = []

    def api(method, path):
        calls.append((method, path))
        return type(
            "Response",
            (),
            {
                "raise_for_status": lambda self: None,
                "json": lambda self: {
                    "state": "closed",
                    "merged": True,
                    "base": {"ref": "master"},
                },
            },
        )()

    monkeypatch.setattr(gitea, "api", api)
    inv = ai.Investigator(cfg, tmp_path, gitea, "model-token", object())

    def run(command, **kwargs):
        assert command[command.index("--tools") + 1] == ""
        assert (
            "--disable-slash-commands" in command and "--strict-mcp-config" in command
        )
        assert "bypassPermissions" not in command
        assert "CLOUDSDK_AUTH_ACCESS_TOKEN" not in command
        assert "git-secret" not in str(command)
        assert '"merged": true' in kwargs["input"]
        return type(
            "Done",
            (),
            {
                "stdout": json.dumps(
                    {"structured_output": {"answer": "Merged <!channel>"}}
                ),
                "returncode": 0,
            },
        )()

    monkeypatch.setattr(ai.subprocess, "run", run)
    text = inv.answer_thread(
        {"model": "claude-opus-5-6"},
        "Alert <https://dev.example/org/mobile/pulls/42> <https://dev.example/org/secret/pulls/43>",
        [
            {
                "role": "question",
                "text": "Is <https://dev.example/org/mobile/pulls/44> merged?",
            }
        ],
    )
    assert calls == [("GET", "/repos/org/mobile/pulls/42")]
    assert "Merged &lt;!channel&gt;" in text
    assert not list(tmp_path.iterdir())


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


@pytest.mark.parametrize(
    "overrides",
    [
        {},
        {"merged": False},
        {"merge_commit_sha": None},
        {"merge_commit_sha": "not-a-sha"},
        {"head": {"sha": "c" * 40}},
        {"base": {"ref": "another-branch"}},
    ],
)
def test_deploy_uses_only_the_confirmed_gitea_merge_commit(
    monkeypatch, tmp_path, overrides
):
    monkeypatch.setenv("AGENT_PATH", "/bin")
    git = ai.Gitea(
        {
            "url": "https://dev.example",
            "owner": "org",
            "bot": "bot",
            "bot_email": "b@test",
            "repos": ["railbird"],
        },
        "token",
        tmp_path,
    )
    head = "a" * 40
    merged = "b" * 40
    calls = []

    def api(method, path, **body):
        calls.append((method, path, body))
        response = ai.requests.Response()
        response.status_code = 204 if method == "POST" else 200
        if method == "GET":
            assert path == "/repos/org/railbird/pulls/42"
            response._content = json.dumps(
                {
                    "merged": True,
                    "base": {"ref": "master", "sha": "d" * 40},
                    "head": {"sha": head},
                    "merge_commit_sha": merged,
                }
                | overrides
            ).encode()
        return response

    monkeypatch.setattr(git, "api", api)
    waited = []

    def wait(name, sha, checks, timeout, **kwargs):
        waited.append(sha)
        return [{"target_url": "/org/railbird/actions/runs/13"}]

    monkeypatch.setattr(git, "wait_for_statuses", wait)
    inv = ai.Investigator(
        {"agent": {}, "repo_hints": {}, "gcp_project": "p"},
        tmp_path,
        git,
        "token",
        None,
    )
    result = inv._merge_and_deploy(
        "railbird",
        {
            "number": 42,
            "url": "https://dev.example/org/railbird/pulls/42",
            "head_sha": head,
        },
    )
    assert calls[0][0:2] == ("POST", "/repos/org/railbird/pulls/42/merge")
    assert calls[0][2]["head_commit_id"] == head
    if overrides:
        assert result["status"] == "merge_failed"
        assert waited == [head]
        assert len(calls) == 2
    else:
        assert waited == [head, merged, merged]
        assert calls[-1] == (
            "POST",
            "/repos/org/railbird/actions/workflows/deploy-api.yaml/dispatches",
            {"ref": "master", "inputs": {"image_tag": merged}},
        )
        assert result["status"] == "deployed"
        assert result["merge_sha"] == merged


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

        def merge_pr(self, name, number, head_sha):
            self.calls.append(("merge", name, number, head_sha))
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
    assert ("merge", "railbird", 42, "headsha42") in gitea.calls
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
