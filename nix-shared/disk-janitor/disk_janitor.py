#!/usr/bin/env python3
"""Reclaim rebuildable disk space: idle git worktrees, Cargo build dirs, Nix garbage.

disk-janitor --config FILE [--dry-run] [--pressure-only]

A full run removes idle worktrees and Cargo build dirs. --pressure-only does
nothing until free space drops below `pressure.start_percent`, then deletes
idle Cargo build dirs, oldest first, and collects Nix garbage until
`pressure.target_percent` is free. Anything whose safety cannot be established
is kept.
"""

import argparse
import contextlib
import fcntl
import filecmp
import fnmatch
import getpass
import glob
import json
import os
import re
import shutil
import socket
import sqlite3
import subprocess
import sys
import time
import tomllib
import urllib.request
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path

HOUR = 3600
DAY = 24 * HOUR
GIB = 2**30
GIT_ENV = {**os.environ, "GIT_OPTIONAL_LOCKS": "0", "LC_ALL": "C"}
IDENTITY = ("-c", "user.name=disk-janitor", "-c", "user.email=disk-janitor@localhost")
IN_PROGRESS = (
    "rebase-merge", "rebase-apply", "MERGE_HEAD", "CHERRY_PICK_HEAD",
    "REVERT_HEAD", "BISECT_LOG", "sequencer",
)  # fmt: skip


class Unknown(Exception):
    """A safety check could not be completed."""


def git(cwd, *args, timeout=120, stdin=None):
    try:
        result = subprocess.run(
            ["git", "-C", str(cwd), *args],
            capture_output=True, text=True, timeout=timeout, env=GIT_ENV, check=False,
            input=None if stdin is None else "".join(f"{line}\n" for line in stdin),
        )  # fmt: skip
    except (OSError, subprocess.TimeoutExpired) as error:
        raise Unknown(f"git {args[0]}: {error}") from error
    if result.returncode:
        lines = result.stderr.strip().splitlines()
        raise Unknown(f"git {args[0]}: {lines[-1] if lines else 'failed'}")
    return result.stdout


def free_percent(path):
    st = os.statvfs(path)
    return 100 * st.f_bavail / (st.f_blocks - st.f_bfree + st.f_bavail)


def bytes_to_target(path, percent):
    st = os.statvfs(path)
    usable = (st.f_blocks - st.f_bfree + st.f_bavail) * st.f_frsize
    return max(0, int(usable * percent / 100) - st.f_bavail * st.f_frsize)


def process_paths():
    """Every path this user's processes have as cwd, exe, open file or mapping."""
    paths = set()
    if not os.path.isdir("/proc/self"):
        try:
            # lsof exits 1 when it could not inspect some process.
            out = subprocess.run(
                ["lsof", "-nP", "-u", getpass.getuser(), "-Fn"],
                capture_output=True, text=True, timeout=300, check=False,
            ).stdout  # fmt: skip
        except (OSError, subprocess.TimeoutExpired) as error:
            raise Unknown(f"lsof: {error}") from error
        paths = {line[1:] for line in out.splitlines() if line.startswith("n/")}
        if not paths:
            raise Unknown("lsof listed no files")
        return paths
    for proc in glob.glob("/proc/[0-9]*"):
        for link in (f"{proc}/cwd", f"{proc}/exe", *glob.glob(f"{proc}/fd/*")):
            with contextlib.suppress(OSError):
                paths.add(os.readlink(link))
        with contextlib.suppress(OSError), open(f"{proc}/maps", errors="replace") as maps:
            paths.update(line[line.index("/") :].rstrip() for line in maps if "/" in line)
    return paths


def in_use(path, paths):
    path = str(path)
    return any(p == path or p.startswith(path + "/") for p in paths)


def tree_stats(path):
    """(newest non-lock mtime, bytes freed by deleting the tree)."""
    newest = size = 0
    for root, _, files in os.walk(path):
        for name in files:
            with contextlib.suppress(OSError):
                st = os.lstat(os.path.join(root, name))
                if st.st_nlink == 1:
                    size += st.st_blocks * 512
                if "lock" not in name:
                    newest = max(newest, st.st_mtime)
    return newest, size


@dataclass
class Threads:
    """Worktree paths T3 Code knows about."""

    open: set = field(default_factory=set)
    updated: dict = field(default_factory=dict)


def t3_threads(database):
    threads = Threads()
    if not os.path.exists(database):
        return threads
    try:
        with contextlib.closing(
            sqlite3.connect(f"file:{database}?mode=ro", uri=True, timeout=30)
        ) as db:
            rows = db.execute(
                "select payload_json from orchestration_v2_projection_threads"
            ).fetchall()
        for (payload,) in rows:
            thread = json.loads(payload)
            if not thread["worktreePath"]:
                continue
            path = os.path.realpath(thread["worktreePath"])
            if not (thread["settledAt"] or thread["archivedAt"] or thread["deletedAt"]):
                threads.open.add(path)
            updated = datetime.fromisoformat(thread["updatedAt"]).timestamp()
            threads.updated[path] = max(updated, threads.updated.get(path, 0))
    except (sqlite3.Error, KeyError, TypeError, ValueError) as error:
        raise Unknown(f"cannot read T3 threads: {error!r}") from error
    return threads


@dataclass(frozen=True)
class Worktree:
    repo: str
    path: str
    locked: bool


def find_worktrees(config):
    """Linked worktrees of every repository matched by the configured globs."""
    commons = set()
    for pattern in config["repos"] + config["roots"]:
        for path in glob.glob(os.path.expanduser(pattern), include_hidden=True):
            if os.path.exists(f"{path}/.git"):
                with contextlib.suppress(Unknown):
                    out = git(path, "rev-parse", "--path-format=absolute", "--git-common-dir")
                    commons.add(os.path.realpath(out.strip()))
    found = {}
    for common in sorted(commons):
        try:
            listing = git(common, "worktree", "list", "--porcelain")
        except Unknown as error:
            print(f"SKIP  {common}: {error}")
            continue
        for block in listing.strip().split("\n\n")[1:]:
            lines = block.splitlines()
            path = os.path.realpath(lines[0].removeprefix("worktree "))
            if os.path.isdir(path):
                locked = any(line.split(" ")[0] == "locked" for line in lines)
                found[path] = Worktree(common, path, locked)
    return list(found.values())


def last_activity(tree, git_dir, threads):
    times = [os.lstat(tree.path).st_mtime, threads.updated.get(tree.path, 0)]
    for name in ("HEAD", "logs/HEAD"):
        with contextlib.suppress(OSError):
            times.append(os.lstat(f"{git_dir}/{name}").st_mtime)
    for name in git(tree.path, "ls-files", "-z", "-co", "--exclude-standard").split("\0"):
        with contextlib.suppress(OSError):
            times.append(os.lstat(f"{tree.path}/{name}").st_mtime)
    return max(times)


def ignored_entries(path):
    out = git(path, "status", "--porcelain", "-z", "--ignored")
    return [entry[3:].rstrip("/") for entry in out.split("\0") if entry.startswith("!! ")]


def is_rebuildable(name, patterns):
    base = os.path.basename(name)
    return any(fnmatch.fnmatch(name if "/" in p else base, p) for p in patterns)


def same_content(a, b):
    if os.path.islink(a) or os.path.islink(b):
        return os.path.islink(a) and os.path.islink(b) and os.readlink(a) == os.readlink(b)
    if os.path.isfile(a) and os.path.isfile(b):
        return filecmp.cmp(a, b, shallow=False)
    if os.path.isdir(a) and os.path.isdir(b):
        return all(same_content(f"{a}/{n}", f"{b}/{n}") for n in os.listdir(a))
    return False


def main_checkout(tree):
    with contextlib.suppress(Unknown):
        first = git(tree.repo, "worktree", "list", "--porcelain").splitlines()[0]
        return first.removeprefix("worktree ")
    return None


def unpushed(path, refs=("HEAD",)):
    return bool(git(path, "rev-list", "--max-count=1", *refs, "--not", "--remotes").strip())


def made_commits(path):
    """Whether HEAD ever moved by anything but checking out fetched commits.

    Submodule commits are often fetched by hash, leaving them outside every
    remote-tracking branch even though the remote has them.
    """
    git_dir = git(path, "rev-parse", "--absolute-git-dir").strip()
    try:
        with open(f"{git_dir}/logs/HEAD", errors="replace") as log:
            actions = [line.partition("\t")[2] for line in log]
    except OSError:
        return True
    return not all(action.startswith(("checkout:", "clone:")) for action in actions)


def submodules(path):
    """Submodule paths, recursively.

    Read from the index because `git submodule` fails on entries that
    .gitmodules does not list, as in vendored repositories.
    """
    for entry in git(path, "ls-files", "--stage", "-z").split("\0"):
        if entry.startswith("160000 "):
            module = f"{path}/{entry.partition(chr(9))[2]}"
            yield module
            if os.path.exists(f"{module}/.git"):
                yield from submodules(module)


def published_content(path):
    """Whether a remote already has HEAD's changes under other commit ids.

    Covers squash and rebase merges into main, and a branch that was rebased and
    force-pushed from somewhere else.
    """
    patterns = ["refs/remotes/*/main", "refs/remotes/*/master"]
    branch = git(path, "branch", "--show-current").strip()
    if branch:
        patterns.append(f"refs/remotes/*/{branch}")
    for ref in git(path, "for-each-ref", "--format=%(refname)", *patterns).split():
        try:
            base = git(path, "merge-base", "HEAD", ref).strip()
            # `git cherry` ignores merge commits, which can carry their own changes.
            if not git(path, "rev-list", "--merges", "--max-count=1", f"{ref}..HEAD").strip():
                commits = git(path, "cherry", ref, "HEAD").splitlines()
                if commits and all(line.startswith("-") for line in commits):
                    return True
            squashed = git(path, *IDENTITY, "commit-tree", "HEAD^{tree}", "-p", base, "-m", "x")
            if git(path, "cherry", ref, squashed.strip()).startswith("-"):
                return True
        except Unknown:
            continue
    return False


def orphaned_commits(path, git_dir):
    """Commits made in the worktree that only its own reflog still knows about."""
    try:
        with open(f"{git_dir}/logs/HEAD", errors="replace") as log:
            seen = dict.fromkeys(line.split(" ")[1] for line in log)
    except FileNotFoundError:
        return []
    if not seen:
        return []
    # Not --all: that includes HEAD, which goes away with the worktree.
    known = ("--not", "--glob=refs/*")
    out = git(path, "rev-list", "--ignore-missing", "--stdin", *known, stdin=seen)
    left = set(out.split())
    return [sha for sha in seen if sha in left]


def preserve_commits(tree, git_dir):
    """Keep otherwise lost commits as parents of one refs/disk-janitor/ commit."""
    orphans = orphaned_commits(tree.path, git_dir)
    if not orphans:
        return
    empty = git(tree.repo, "hash-object", "-w", "-t", "tree", "--stdin", stdin=()).strip()
    parents = [arg for sha in orphans for arg in ("-p", sha)]
    message = f"Commits from removed worktree {tree.path}"
    keeper = git(tree.repo, *IDENTITY, "commit-tree", empty, *parents, "-m", message).strip()
    name = re.sub(r"[^A-Za-z0-9_-]+", "-", os.path.basename(tree.path)).strip("-") or "worktree"
    git(tree.repo, "update-ref", f"refs/disk-janitor/{name}-{keeper[:10]}", keeper)


def precious_file(path, patterns):
    """A file under a build dir that may not be reproducible, or None."""
    for root, dirs, files in os.walk(path):
        if ".git" in dirs or ".git" in files:
            return f"{root}/.git"
        dirs[:] = [d for d in dirs if d != "node_modules"]
        for name in files:
            if any(fnmatch.fnmatch(name, p) for p in patterns):
                return f"{root}/{name}"
    return None


def keep_reason(tree, git_dir, config, age):
    """Why removing the worktree would lose something, or None."""
    rebuildable = config["rebuildable"]
    for name in IN_PROGRESS:
        if os.path.exists(f"{git_dir}/{name}"):
            return f"{name} in progress"
    status = ("status", "--porcelain", "--ignore-submodules=none", "--untracked-files=normal")
    if git(tree.path, *status).strip():
        return "dirty"
    # `git status` does not report edits to these.
    for line in git(tree.path, "ls-files", "-v", "-z").split("\0"):
        if line[:1].islower() or (line[:1] == "S" and os.path.lexists(f"{tree.path}/{line[2:]}")):
            return "hidden index flags"
    # The commits outlive the worktree, on their branch or through preserve_commits.
    if (
        age < config["unpushed_idle_days"] * DAY
        and unpushed(tree.path)
        and not published_content(tree.path)
    ):
        return "unpushed"
    # Submodule repositories live inside the worktree's git dir and go with it.
    for module in submodules(tree.path):
        if not os.path.exists(f"{module}/.git"):
            if os.path.isdir(module) and os.listdir(module):
                return f"files in uninitialised submodule {os.path.relpath(module, tree.path)}"
            continue
        if git(module, "stash", "list").strip():
            return f"stash in submodule {os.path.relpath(module, tree.path)}"
        refs = ("HEAD", "--branches") if made_commits(module) else ("--branches", "^HEAD")
        if unpushed(module, refs):
            return f"unpushed submodule {os.path.relpath(module, tree.path)}"
        module_git_dir = git(module, "rev-parse", "--absolute-git-dir").strip()
        if made_commits(module) and orphaned_commits(module, module_git_dir):
            return f"unpushed submodule {os.path.relpath(module, tree.path)}"
        if any(not is_rebuildable(name, rebuildable) for name in ignored_entries(module)):
            return f"ignored files in submodule {os.path.relpath(module, tree.path)}"
    main = main_checkout(tree)
    for name in ignored_entries(tree.path):
        if is_rebuildable(name, rebuildable):
            if os.path.basename(name) in config["inspect"]:
                found = precious_file(f"{tree.path}/{name}", config["precious"])
                if found:
                    return f"build output {os.path.relpath(found, tree.path)}"
            continue
        if main and same_content(f"{tree.path}/{name}", f"{main}/{name}"):
            continue
        return f"ignored file {name}"
    return None


def strippable(path, name, activity_age):
    """Dependency and build dirs that are safe to drop from a worktree being kept."""
    full = f"{path}/{name}"
    if os.path.islink(full) or not os.path.isdir(full):
        return False
    parent, base = os.path.split(full)
    if base == "node_modules":
        return os.path.exists(f"{parent}/package.json")
    if base == "target":
        return os.path.exists(f"{parent}/Cargo.toml")
    if base == ".venv":
        return os.path.exists(f"{full}/pyvenv.cfg")
    return base == ".direnv" and activity_age > 14 * DAY


def local_work(path):
    """A Git checkout under `path` with changes that exist nowhere else, or None."""
    for root, dirs, files in os.walk(path):
        bare = "HEAD" in files and "objects" in dirs and "refs" in dirs
        if ".git" in dirs or ".git" in files or bare:
            try:
                if not bare and git(root, "status", "--porcelain").strip():
                    return f"uncommitted changes in {root}"
                if git(root, "stash", "list").strip():
                    return f"stash in {root}"
                if unpushed(root, ("--branches", "HEAD")):
                    return f"unpushed commits in {root}"
            except Unknown as error:
                return f"cannot check {root}: {error}"
        dirs[:] = [d for d in dirs if d not in (".git", "node_modules")]
        if bare:
            dirs[:] = []
    return None


class Janitor:
    def __init__(self, config, dry_run):
        self.config = config
        self.dry_run = dry_run
        self.home = os.path.expanduser("~")
        self.build = os.path.expanduser("~/.cargo/build")
        self.now = time.time()
        self.freed = Counter()
        self.kept = Counter()
        self.errors = 0

    def log(self, action, size, what):
        prefix = "WOULD " if self.dry_run else ""
        print(f"{prefix}{action:8} {size / GIB:7.2f} GiB  {what}", flush=True)
        self.freed[action] += size

    # Worktrees

    def worktrees(self):
        config = self.config["worktrees"]
        if getpass.getuser() not in config["users"]:
            return
        database = os.path.expanduser(config["t3_database"])
        threads, used = t3_threads(database), process_paths()
        trees = find_worktrees(config)
        with ThreadPoolExecutor(8) as pool:
            plans = list(pool.map(lambda t: self.plan(t, threads, used), trees))
        checked = time.time()
        for tree, plan in zip(trees, plans):
            if not self.dry_run and (plan[0] == "remove" or plan[2]):
                # Deleting takes long enough for a worktree to be picked up again.
                if time.time() - checked > 30:
                    threads, used, checked = t3_threads(database), process_paths(), time.time()
                plan = self.plan(tree, threads, used)
            self.apply(tree, *plan)

    def plan(self, tree, threads, used):
        config = self.config["worktrees"]
        try:
            if tree.locked:
                return "keep", "locked", []
            if any(fnmatch.fnmatch(tree.path, os.path.expanduser(p)) for p in config["exclude"]):
                return "keep", "excluded", []
            if tree.path in threads.open:
                return "keep", "open T3 thread", []
            if in_use(tree.path, used):
                return "keep", "in use", []
            git_dir = git(tree.path, "rev-parse", "--absolute-git-dir").strip()
            age = self.now - last_activity(tree, git_dir, threads)
            if age < config["idle_days"] * DAY:
                return "keep", "recent", []
            reason = keep_reason(tree, git_dir, config, age)
            if reason is None:
                return "remove", f"idle {age / DAY:.0f}d", []
            strip = []
            if age > config["strip_idle_days"] * DAY:
                strip = [
                    name
                    for name in ignored_entries(tree.path)
                    if strippable(tree.path, name, age)
                    and not (
                        os.path.basename(name) in config["inspect"]
                        and precious_file(f"{tree.path}/{name}", config["precious"])
                    )
                ]
            return "keep", reason, strip
        except (Unknown, OSError) as error:
            return "keep", f"unknown: {error}", []

    def apply(self, tree, action, reason, strip):
        if action == "remove":
            _, size = tree_stats(tree.path)
            if not self.dry_run:
                try:
                    git_dir = git(tree.path, "rev-parse", "--absolute-git-dir").strip()
                    preserve_commits(tree, git_dir)
                    # Submodules make git demand --force; keep_reason has checked them.
                    git(tree.repo, "worktree", "remove", "--force", tree.path, timeout=1800)
                except Unknown as error:
                    self.errors += 1
                    print(f"ERROR    {tree.path}: {error}", file=sys.stderr)
                    return
            self.log("remove", size, f"{tree.path} ({reason})")
            return
        self.kept[
            re.sub(r"(ignored files?|submodule|build output|unknown)\b.*", r"\1", reason)
        ] += 1
        if reason.startswith(
            ("ignored", "unknown", "stash", "unpushed submodule", "build output", "files in")
        ):
            print(f"KEEP     {tree.path} ({reason})")
        for name in strip:
            path = f"{tree.path}/{name}"
            _, size = tree_stats(path)
            parent = os.path.dirname(path)
            before = os.stat(parent)
            if self.delete(path):
                self.log("strip", size, path)
                if not self.dry_run:
                    # Otherwise the deletion itself reads as recent activity.
                    os.utime(parent, ns=(before.st_atime_ns, before.st_mtime_ns))

    def delete(self, path):
        if self.dry_run:
            return True
        try:
            shutil.rmtree(path)
        except OSError as error:
            self.errors += 1
            print(f"ERROR    {path}: {error}", file=sys.stderr)
            return False
        return True

    # Cargo build dirs

    def shards(self):
        """Idle build dirs as (newest mtime, bytes, path), oldest first."""
        used = process_paths()
        paths = [p for p in glob.glob(f"{self.build}/??/*") if not in_use(p, used)]
        with ThreadPoolExecutor(6) as pool:
            stats = pool.map(tree_stats, paths)
            return sorted((newest, size, path) for (newest, size), path in zip(stats, paths))

    def remove_shard(self, size, path):
        if not os.path.exists(f"{path}/CACHEDIR.TAG"):
            return 0
        locks = []
        try:
            if not self.dry_run:
                for lock in Path(path).rglob(".cargo*lock"):
                    locks.append(open(lock))
                    fcntl.flock(locks[-1], fcntl.LOCK_EX | fcntl.LOCK_NB)
                # A new cargo process must not find a half-deleted build dir.
                trash = f"{self.build}/.trash-{os.path.basename(path)}"
                os.rename(path, trash)
            else:
                trash = path
        except OSError:
            return 0
        finally:
            for lock in locks:
                lock.close()
        if not self.delete(trash):
            return 0
        self.log("cargo", size, path)
        return size

    def cargo(self):
        for trash in glob.glob(f"{self.build}/.trash-*"):
            self.delete(trash)
        cutoff = self.now - self.config["cargo"]["idle_hours"] * HOUR
        for newest, size, path in self.shards():
            if newest < cutoff:
                self.remove_shard(size, path)

    # Agent scratch dirs

    def scratch(self):
        """Remove idle per-session dirs, except those holding a checkout with local work.

        What this keeps still falls to systemd's own /tmp expiry.
        """
        cutoff = self.now - self.config["scratch"]["idle_days"] * DAY
        used = process_paths()
        for path in sorted(glob.glob(os.path.realpath(f"/tmp/claude-{os.getuid()}") + "/*/*")):
            if os.path.islink(path) or not os.path.isdir(path) or in_use(path, used):
                continue
            newest, size = tree_stats(path)
            if max(newest, os.lstat(path).st_mtime) >= cutoff:
                continue
            work = local_work(path)
            if work:
                print(f"KEEP     {path} ({work})")
            elif self.delete(path):
                self.log("scratch", size, path)

    # Pressure

    def build_shares_home_disk(self):
        """Whether deleting build dirs frees space where it is needed."""
        with contextlib.suppress(OSError):
            return os.stat(self.build).st_dev == os.stat(self.home).st_dev
        return False

    def pressure(self):
        config = self.config["pressure"]
        free = free_percent(self.home)
        if free >= config["start_percent"]:
            return
        needed = bytes_to_target(self.home, config["target_percent"])
        print(f"{free:.1f}% free; {needed / GIB:.0f} GiB short of {config['target_percent']}%")
        cutoff = self.now - config["cargo_idle_hours"] * HOUR
        for newest, size, path in self.shards() if self.build_shares_home_disk() else ():
            if needed <= 0:
                break
            if newest < cutoff:
                needed -= self.remove_shard(size, path)
        if needed > 0:
            self.nix_gc(needed)
        if not self.dry_run and free_percent(self.home) < config["start_percent"]:
            self.alert()

    def stamp(self, name, hours):
        """True, and restart the clock, if `name` last happened over `hours` ago."""
        state = Path(os.environ.get("XDG_STATE_HOME", f"{self.home}/.local/state"), "disk-janitor")
        stamp = state / name
        with contextlib.suppress(OSError):
            if self.now - stamp.stat().st_mtime < hours * HOUR:
                return False
        state.mkdir(parents=True, exist_ok=True)
        stamp.touch()
        return True

    def nix_gc(self, needed):
        if self.dry_run:
            print(f"WOULD collect up to {needed / GIB:.0f} GiB of Nix garbage")
            return
        if not self.stamp("nix-gc", self.config["pressure"]["nix_gc_every_hours"]):
            return
        before = os.statvfs(self.home).f_bavail
        result = subprocess.run(
            ["nix-store", "--gc", "--max-freed", str(needed)],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, check=False,
        )  # fmt: skip
        if result.returncode:
            self.errors += 1
            print("ERROR    nix-store --gc failed", file=sys.stderr)
        st = os.statvfs(self.home)
        self.log("nix", max(0, st.f_bavail - before) * st.f_frsize, "/nix/store")

    def alert(self):
        config = self.config["alert"]
        if not config["url"] or not self.stamp("alert", config["every_hours"]):
            return
        dirs = [p for d in config["measure"] for p in glob.glob(os.path.expanduser(d))]
        result = subprocess.run(["du", "-skx", *dirs], capture_output=True, text=True, check=False)
        sizes = sorted(
            (
                (int(kib), path)
                for kib, path in (l.split("\t", 1) for l in result.stdout.splitlines())
            ),
            reverse=True,
        )
        host = socket.gethostname()
        body = f"{free_percent(self.home):.0f}% free after cleanup. Largest:\n" + "\n".join(
            f"{kib / 2**20:.0f} GiB {path}" for kib, path in sizes[:8]
        )
        request = urllib.request.Request(
            config["url"],
            body.encode(),
            {"Title": f"{host} is low on disk space", "Tags": "warning"},
        )
        try:
            urllib.request.urlopen(request, timeout=20).close()
        except OSError as error:
            self.errors += 1
            print(f"ERROR    alert: {error}", file=sys.stderr)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--config", required=True)
    parser.add_argument("--dry-run", action="store_true")
    parser.add_argument("--pressure-only", action="store_true")
    args = parser.parse_args()
    with open(args.config, "rb") as file:
        config = tomllib.load(file)
    janitor = Janitor(config, args.dry_run or config["dry_run"])

    cache = Path(os.environ.get("XDG_CACHE_HOME", f"{janitor.home}/.cache"))
    cache.mkdir(parents=True, exist_ok=True)
    with open(cache / "disk-janitor.lock", "w") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError:
            print("another run is in progress")
            return 0
        steps = [janitor.pressure]
        if not args.pressure_only:
            steps = [janitor.worktrees, janitor.cargo, janitor.scratch, janitor.pressure]
        for step in steps:
            try:
                step()
            except Unknown as error:
                janitor.errors += 1
                print(f"ERROR    {step.__name__}: {error}", file=sys.stderr)
    if janitor.kept:
        print("worktrees kept: " + ", ".join(f"{k} {n}" for k, n in janitor.kept.most_common()))
    for action, size in janitor.freed.most_common():
        print(f"total {action}: {size / GIB:.1f} GiB")
    return 1 if janitor.errors else 0


if __name__ == "__main__":
    sys.exit(main())
