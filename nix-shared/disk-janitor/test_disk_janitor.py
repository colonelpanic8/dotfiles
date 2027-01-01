import json
import os
import sqlite3
import subprocess
import time
from types import SimpleNamespace

import pytest

import disk_janitor as dj

OLD = time.time() - 5 * dj.DAY


def run(cwd, *args):
    subprocess.run(["git", "-C", str(cwd), *args], check=True, capture_output=True)


def age(root, when=OLD):
    for base, dirs, files in os.walk(root, topdown=False):
        for name in files + dirs:
            os.utime(os.path.join(base, name), (when, when), follow_symlinks=False)
    os.utime(root, (when, when))


@pytest.fixture
def env(tmp_path, monkeypatch):
    home = tmp_path / "home"
    repo = home / "projects/app"
    repo.mkdir(parents=True)
    monkeypatch.setenv("HOME", str(home))
    monkeypatch.setenv("GIT_CONFIG_GLOBAL", "/dev/null")
    for who in ("AUTHOR", "COMMITTER"):
        monkeypatch.setenv(f"GIT_{who}_NAME", "t")
        monkeypatch.setenv(f"GIT_{who}_EMAIL", "t@example.com")
    dj.GIT_ENV.update(os.environ)
    monkeypatch.setattr(dj.getpass, "getuser", lambda: "me")
    monkeypatch.setattr(dj, "process_paths", lambda: {"/bin/sh"})
    run(tmp_path, "init", "-q", "--bare", "origin.git")
    run(repo, "init", "-q", "-b", "main")
    (repo / ".gitignore").write_text("node_modules\nbuild\n.env\n.worktrees\n")
    (repo / "package.json").write_text("{}")
    run(repo, "add", ".")
    run(repo, "commit", "-qm", "one")
    run(repo, "remote", "add", "origin", str(tmp_path / "origin.git"))
    run(repo, "push", "-q", "origin", "main")

    config = {
        "worktrees": {
            "users": ["me"], "repos": ["~/projects/*"], "roots": [], "exclude": [],
            "idle_days": 2, "unpushed_idle_days": 30, "strip_idle_days": 3, "rebuildable": ["node_modules", "build"],
            "inspect": ["build"], "precious": ["*.csv"],
            "t3_database": str(tmp_path / "t3.sqlite"),
        },
        "cargo": {"idle_hours": 48},
    }  # fmt: skip

    def add(name):
        path = repo / ".worktrees" / name
        run(repo, "worktree", "add", "-qb", name, str(path))
        return path

    def sweep(*, dry_run=False, now=None):
        for path in (repo / ".worktrees").iterdir():
            age(path)
        for path in (repo / ".git/worktrees").iterdir():
            age(path)
        janitor = dj.Janitor(config, dry_run)
        janitor.now = now or time.time()
        janitor.worktrees()
        return janitor

    return SimpleNamespace(home=home, repo=repo, config=config, add=add, sweep=sweep, tmp=tmp_path)


def test_removes_clean_pushed_idle_worktree_and_keeps_its_branch(env):
    path = env.add("done")
    (path / "node_modules").mkdir()
    (path / "node_modules/x").write_text("x")
    env.sweep(dry_run=True)
    assert path.exists()
    env.sweep()
    assert not path.exists()
    run(env.repo, "rev-parse", "--verify", "done")


def test_abandoned_commit_survives_worktree_removal(env):
    path = env.add("amended")
    run(path, "checkout", "-q", "--detach")
    run(path, "commit", "-q", "--allow-empty", "-m", "only copy")
    sha = subprocess.check_output(["git", "-C", str(path), "rev-parse", "HEAD"], text=True).strip()
    run(path, "checkout", "-q", "amended")
    env.sweep()
    assert not path.exists()
    run(env.repo, "reflog", "expire", "--expire=now", "--expire-unreachable=now", "--all")
    run(env.repo, "gc", "-q", "--prune=now")
    run(env.repo, "cat-file", "-e", sha)


def edit(path, text, message="edit"):
    (path / "package.json").write_text(text)
    run(path, "commit", "-qam", message)


def test_squash_merged_branch_counts_as_pushed(env):
    path = env.add("topic")
    edit(path, '{"a":1}')
    edit(path, '{"a":2}')
    edit(env.repo, '{"a":2}', "squashed (#1)")
    edit(env.repo, '{"a":3}', "later work")
    run(env.repo, "push", "-q", "origin", "main")
    env.sweep()
    assert not path.exists()
    run(env.repo, "rev-parse", "--verify", "topic")


def test_branch_rebased_and_force_pushed_elsewhere_counts_as_pushed(env):
    path = env.add("topic")
    edit(path, '{"a":1}')
    run(env.repo, "commit", "-q", "--allow-empty", "-m", "new base")
    run(env.repo, "checkout", "-qb", "elsewhere")
    run(env.repo, "cherry-pick", "topic")
    run(env.repo, "push", "-q", "origin", "elsewhere:topic")
    env.sweep()
    assert not path.exists()


def test_work_beyond_what_was_merged_is_kept(env):
    path = env.add("topic")
    edit(path, '{"a":1}')
    edit(env.repo, '{"a":1}', "squashed (#1)")
    run(env.repo, "push", "-q", "origin", "main")
    edit(path, '{"a":1,"b":2}')
    assert env.sweep().kept == {"unpushed": 1}
    assert path.exists()


@pytest.mark.parametrize("detached", [False, True])
def test_long_idle_unpushed_worktree_goes_but_its_commits_stay(env, detached):
    path = env.add("topic")
    if detached:
        run(path, "checkout", "-q", "--detach")
    edit(path, '{"a":1}', "only local")
    sha = subprocess.check_output(["git", "-C", str(path), "rev-parse", "HEAD"], text=True).strip()
    env.sweep(now=OLD + 29 * dj.DAY)
    assert path.exists()
    env.sweep(now=OLD + 31 * dj.DAY)
    assert not path.exists()
    run(env.repo, "gc", "-q", "--prune=now")
    run(env.repo, "cat-file", "-e", sha)


def test_detached_merged_commit_survives_removal(env):
    path = env.add("topic")
    run(path, "checkout", "-q", "--detach")
    edit(path, '{"a":1}', "original")
    sha = subprocess.check_output(["git", "-C", str(path), "rev-parse", "HEAD"], text=True).strip()
    edit(env.repo, '{"a":1}', "squashed (#1)")
    run(env.repo, "push", "-q", "origin", "main")
    env.sweep()
    assert not path.exists()
    run(env.repo, "gc", "-q", "--prune=now")
    run(env.repo, "cat-file", "-e", sha)


def data_in_build(path):
    (path / "build").mkdir()
    (path / "build/results.csv").write_text("1")


def dirty(path):
    (path / "new.txt").write_text("x")


def commit(path):
    run(path, "commit", "-q", "--allow-empty", "-m", "local")


def ignored(path):
    (path / ".env").write_text("SECRET=1")


def hidden(path):
    (path / "package.json").write_text('{"a":1}')
    run(path, "update-index", "--assume-unchanged", "package.json")


def lock(path):
    run(path, "worktree", "lock", str(path))


@pytest.mark.parametrize(
    "change, reason",
    [(dirty, "dirty"), (commit, "unpushed"), (ignored, "ignored file"),
     (hidden, "hidden index flags"), (lock, "locked"),
     (data_in_build, "build output")],
)  # fmt: skip
def test_keeps_worktree_that_would_lose_something(env, change, reason):
    path = env.add("wip")
    change(path)
    assert env.sweep().kept == {reason: 1}
    assert path.exists()


def test_ignored_file_copied_from_main_checkout_does_not_block(env):
    (env.repo / ".env").write_text("SECRET=1")
    path = env.add("copy")
    (path / ".env").write_text("SECRET=1")
    env.sweep()
    assert not path.exists()


def test_recent_worktree_is_kept(env):
    path = env.add("new")
    assert env.sweep(now=OLD + dj.DAY).kept == {"recent": 1}
    assert path.exists()


def test_process_inside_keeps_worktree(env, monkeypatch):
    path = env.add("busy")
    monkeypatch.setattr(dj, "process_paths", lambda: {f"{path}/sub"})
    assert env.sweep().kept == {"in use": 1}
    assert path.exists()


def write_threads(env, path, **fields):
    thread = {
        "worktreePath": str(path), "settledAt": None, "archivedAt": None, "deletedAt": None,
        "updatedAt": "2020-01-01T00:00:00.000Z", **fields,
    }  # fmt: skip
    with sqlite3.connect(env.tmp / "t3.sqlite") as db:
        db.execute("create table orchestration_v2_projection_threads (payload_json)")
        db.execute(
            "insert into orchestration_v2_projection_threads values (?)", [json.dumps(thread)]
        )


def test_open_thread_keeps_worktree(env):
    path = env.add("t")
    write_threads(env, path)
    assert env.sweep().kept == {"open T3 thread": 1}
    assert path.exists()


def test_settled_thread_does_not_keep_worktree(env):
    path = env.add("t")
    write_threads(env, path, settledAt="2020-01-01T00:00:00.000Z")
    env.sweep()
    assert not path.exists()


def test_unreadable_thread_database_stops_the_sweep(env):
    path = env.add("t")
    (env.tmp / "t3.sqlite").write_text("not a database" * 100)
    with pytest.raises(dj.Unknown):
        env.sweep()
    assert path.exists()


def test_unpushed_submodule_commit_keeps_worktree(env):
    lib = env.tmp / "lib"
    lib.mkdir()
    run(lib, "init", "-q", "-b", "main")
    run(lib, "commit", "-q", "--allow-empty", "-m", "lib")
    allow = ("-c", "protocol.file.allow=always")
    run(env.repo, *allow, "submodule", "add", "-q", str(lib), "lib")
    run(env.repo, "commit", "-qm", "sub")
    run(env.repo, "push", "-q", "origin", "main")
    done, wip = env.add("done"), env.add("wip")
    for path in (done, wip):
        run(path, *allow, "submodule", "update", "--init", "-q")
    run(wip / "lib", "checkout", "-qb", "topic")
    run(wip / "lib", "commit", "-q", "--allow-empty", "-m", "only copy")
    run(wip / "lib", "checkout", "-q", "--detach", "origin/main")
    assert env.sweep().kept == {"unpushed submodule": 1}
    assert not done.exists()
    assert wip.exists()


def test_submodule_commit_fetched_by_hash_does_not_block(env):
    lib = env.tmp / "lib"
    lib.mkdir()
    run(lib, "init", "-q", "-b", "main")
    run(lib, "commit", "-q", "--allow-empty", "-m", "one")
    allow = ("-c", "protocol.file.allow=always")
    run(env.repo, *allow, "submodule", "add", "-q", str(lib), "lib")
    run(env.repo, "commit", "-qm", "sub")
    run(env.repo, "push", "-q", "origin", "main")
    fetched, local = env.add("fetched"), env.add("local")
    for path in (fetched, local):
        run(path, *allow, "submodule", "update", "--init", "-q")
        run(path / "lib", "checkout", "-q", "--detach")
        run(path / "lib", "branch", "-D", "main")
    run(local / "lib", "commit", "-q", "--allow-empty", "-m", "only copy")
    run(local, "commit", "-qam", "bump")
    run(local, "push", "-q", "origin", "local")
    for path in (fetched, local):
        run(path / "lib", "update-ref", "-d", "refs/remotes/origin/main")
        run(path / "lib", "symbolic-ref", "-d", "refs/remotes/origin/HEAD")
    assert env.sweep().kept == {"unpushed submodule": 1}
    assert not fetched.exists()
    assert local.exists()


def test_unlisted_submodule_blocks_only_when_it_has_files(env):
    sha = subprocess.check_output(["git", "-C", str(env.repo), "rev-parse", "HEAD"], text=True)
    run(env.repo, "update-index", "--add", "--cacheinfo", f"160000,{sha.strip()},vendored")
    run(env.repo, "commit", "-qm", "vendor")
    run(env.repo, "push", "-q", "origin", "main")
    (env.repo / "vendored").mkdir(exist_ok=True)
    empty, used = env.add("empty"), env.add("used")
    (used / "vendored").mkdir(exist_ok=True)
    (used / "vendored/notes.txt").write_text("x")
    env.sweep()
    assert not empty.exists()
    assert used.exists()


def test_strips_dependencies_from_a_kept_worktree(env):
    path = env.add("wip")
    dirty(path)
    (path / "node_modules").mkdir()
    (path / "node_modules/x").write_text("x")
    env.sweep()
    assert not (path / "node_modules").exists()
    assert path.stat().st_mtime == pytest.approx(OLD, abs=1)
    assert (path / "new.txt").exists()


def test_scratch_keeps_checkouts_with_local_work(env, monkeypatch):
    base = env.tmp / "claude" / "project"
    real = dj.glob.glob
    monkeypatch.setattr(
        dj.glob, "glob", lambda p, **k: real(f"{base}/*") if "/claude-" in p else real(p, **k)
    )
    for name in ("plain", "pushed", "commit", "dirty", "fresh"):
        (base / name).mkdir(parents=True)
        (base / name / "out.txt").write_text("x")
    for name in ("pushed", "commit", "dirty"):
        run(env.tmp, "clone", "-q", str(env.tmp / "origin.git"), str(base / name / "co"))
        run(base / name / "co", "checkout", "-qB", "main", "origin/main")
    commit(base / "commit/co")
    dirty(base / "dirty/co")
    for name in ("plain", "pushed", "commit", "dirty"):
        age(base / name)
    env.config["scratch"] = {"idle_days": 3}
    dj.Janitor(env.config, False).scratch()
    assert sorted(p.name for p in base.iterdir()) == ["commit", "dirty", "fresh"]


def test_cargo_removes_only_idle_tagged_dirs(env):
    build = env.home / ".cargo/build"
    for name in ("aa/idle", "aa/fresh", "aa/untagged"):
        (build / name).mkdir(parents=True)
        (build / name / "obj.o").write_text("x")
        if name != "aa/untagged":
            (build / name / "CACHEDIR.TAG").touch()
        if name != "aa/fresh":
            age(build / name)
    dj.Janitor(env.config, False).cargo()
    assert sorted(p.name for p in (build / "aa").iterdir()) == ["fresh", "untagged"]


def test_pressure_deletes_oldest_first_and_stops_at_target(env, monkeypatch):
    build = env.home / ".cargo/build/aa"
    for name, days in (("oldest", 4), ("older", 3), ("busy", 0)):
        (build / name).mkdir(parents=True)
        (build / name / "CACHEDIR.TAG").touch()
        (build / name / "obj.o").write_bytes(b"x" * 8192)
        age(build / name, time.time() - days * dj.DAY)
    env.config["pressure"] = {
        "start_percent": 15, "target_percent": 25, "cargo_idle_hours": 2, "nix_gc_every_hours": 6,
    }  # fmt: skip
    monkeypatch.setattr(dj, "free_percent", lambda path: 10)
    monkeypatch.setattr(dj, "bytes_to_target", lambda path, percent: 8192)
    janitor = dj.Janitor(env.config, False)
    monkeypatch.setattr(janitor, "alert", lambda: None)
    monkeypatch.setattr(janitor, "nix_gc", lambda needed: pytest.fail("target already met"))
    janitor.pressure()
    assert sorted(p.name for p in build.iterdir()) == ["busy", "older"]


def test_pressure_leaves_build_dirs_on_another_filesystem(env, monkeypatch):
    shard = env.home / ".cargo/build/aa/old"
    shard.mkdir(parents=True)
    (shard / "CACHEDIR.TAG").touch()
    age(shard)
    env.config["pressure"] = {
        "start_percent": 15, "target_percent": 25, "cargo_idle_hours": 2, "nix_gc_every_hours": 6,
    }  # fmt: skip
    collected = []
    monkeypatch.setattr(dj, "free_percent", lambda path: 10)
    monkeypatch.setattr(dj, "bytes_to_target", lambda path, percent: 8192)
    janitor = dj.Janitor(env.config, False)
    monkeypatch.setattr(janitor, "build_shares_home_disk", lambda: False)
    monkeypatch.setattr(janitor, "alert", lambda: None)
    monkeypatch.setattr(janitor, "nix_gc", collected.append)
    janitor.pressure()
    assert shard.exists()
    assert collected == [8192]
