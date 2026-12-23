#!/usr/bin/env python3
"""List or remove idle central Cargo build dirs (~/.cargo/build/<xx>/<hash>).

cargo_build_shards.py [--idle-hours 2] [--yes]

Skips dirs written recently, referenced by any process, or whose Cargo locks are
held. Do not run a scan of the same tree at the same time: its open directories
count as references. Without --yes it only reports.
"""
import argparse
import fcntl
import glob
import os
import subprocess
import time
from concurrent.futures import ThreadPoolExecutor

ap = argparse.ArgumentParser()
ap.add_argument("--idle-hours", type=float, default=2)
ap.add_argument("--yes", action="store_true")
args = ap.parse_args()
base = os.path.expanduser("~/.cargo/build")
trash = f"{base}/.cleanup-trash"

scan = r"""for p in /proc/[0-9]*; do readlink $p/cwd $p/exe $p/fd/* 2>/dev/null
awk '$6 ~ /^\//{print $6}' $p/maps 2>/dev/null; done | sort -u"""
refs = subprocess.run(["/run/wrappers/bin/sudo", "-n", "bash", "-c", scan],
                      capture_output=True, text=True, check=False).stdout.splitlines()
if not refs:
    raise SystemExit("could not read process references; refusing to continue")


def used(d):
    return any(r == d or r.startswith(d + "/") for r in refs)


def measure(d):
    newest = blocks = 0
    for root, _, files in os.walk(d):
        for f in files:
            try:
                st = os.lstat(f"{root}/{f}")
            except OSError:
                continue
            if st.st_nlink == 1:
                blocks += st.st_blocks
            if "lock" not in f:
                newest = max(newest, st.st_mtime)
    return (time.time() - newest) / 3600, blocks * 512 / 2**30


def handle(d):
    age, gib = measure(d)
    info = f"{gib:6.1f} GiB idle {age:6.1f}h {d}"
    if age < args.idle_hours:
        return f"KEEP recent  {info}"
    if used(d):
        return f"KEEP in use  {info}"
    if not os.path.exists(f"{d}/CACHEDIR.TAG"):
        return f"KEEP no tag  {info}"
    if not args.yes:
        return f"IDLE         {info}"
    held = []
    try:
        for lock in glob.glob(f"{d}/**/.cargo*lock", recursive=True, include_hidden=True):
            held.append(open(lock))
            fcntl.flock(held[-1], fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        return f"KEEP locked  {info}"
    os.makedirs(trash, exist_ok=True)
    moved = f"{trash}/{d[len(base) + 1:].replace('/', '-')}"
    os.rename(d, moved)
    for f in held:
        f.close()
    subprocess.run(["rm", "-rf", "--", moved], check=True)
    return f"REMOVED      {info}"


with ThreadPoolExecutor(6) as pool:
    for line in pool.map(handle, sorted(glob.glob(f"{base}/??/*"))):
        print(line, flush=True)
if os.path.isdir(trash):
    os.rmdir(trash)
