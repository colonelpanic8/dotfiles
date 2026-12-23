#!/usr/bin/env python3
"""Report processes using any of the given paths (cwd, exe, root, fds, maps, argv).

Run as root. This process and its ancestors are ignored, since their argv
contains the paths being checked. Exits 1 if any path is in use.
"""
import os
import sys


def ancestors():
    pids, pid = set(), os.getpid()
    while pid > 0:
        pids.add(str(pid))
        with open(f"/proc/{pid}/stat") as f:
            pid = int(f.read().rsplit(")", 1)[1].split()[1])
    return pids


def references(pid):
    refs = set()
    base = f"/proc/{pid}"
    links = [f"{base}/{name}" for name in ("cwd", "exe", "root")]
    try:
        links += [f"{base}/fd/{fd}" for fd in os.listdir(f"{base}/fd")]
    except OSError:
        pass
    for link in links:
        try:
            refs.add(os.readlink(link))
        except OSError:
            pass
    try:
        with open(f"{base}/maps") as f:
            refs.update(p[5].strip() for p in (l.split(None, 5) for l in f) if len(p) == 6)
    except OSError:
        pass
    try:
        with open(f"{base}/cmdline", errors="replace") as f:
            refs.add(f.read().replace("\0", " ").strip())
    except OSError:
        pass
    return refs


def main():
    paths = [os.path.abspath(p) for p in sys.argv[1:]]
    if not paths:
        sys.exit("usage: proc_refs.py PATH...")
    if os.geteuid() != 0:
        sys.exit("run as root: other users' processes are otherwise invisible")
    skip = ancestors()
    procs = {p: references(p) for p in os.listdir("/proc") if p.isdigit() and p not in skip}
    busy = False
    for path in paths:
        pids = [p for p, refs in procs.items() if any(path in r for r in refs)]
        busy |= bool(pids)
        print(f"{'BUSY ' + ','.join(pids) if pids else 'free'}\t{path}")
    print(f"scanned {len(procs)} processes", file=sys.stderr)
    sys.exit(busy)


if __name__ == "__main__":
    main()
