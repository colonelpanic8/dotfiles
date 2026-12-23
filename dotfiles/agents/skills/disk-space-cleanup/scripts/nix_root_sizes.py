#!/usr/bin/env python3
"""Rank Nix GC roots by the store space only they retain.

Follows references, derivers and derivation outputs, matching stores with
keep-outputs and keep-derivations enabled. Paths shared by several roots count
as unique to none, so pass substrings of root paths to estimate what removing
all matching roots together would free. Process and temp roots are ignored.
"""
import collections
import glob
import os
import sqlite3
import sys

GIB = 2**30


def main():
    db = sqlite3.connect("file:/nix/var/nix/db/db.sqlite?mode=ro", uri=True, timeout=20)
    size, by_path, deriver = {}, {}, {}
    for i, path, nar, drv in db.execute("select id, path, narSize, deriver from ValidPaths"):
        size[i], by_path[path], deriver[i] = nar or 0, i, drv
    edges = collections.defaultdict(list)
    for src, dst in db.execute("select referrer, reference from Refs"):
        edges[src].append(dst)
    for drv, out in db.execute("select drv, path from DerivationOutputs"):
        if out in by_path:
            edges[drv].append(by_path[out])
    for i, drv in deriver.items():
        if drv in by_path:
            edges[i].append(by_path[drv])

    groups = collections.defaultdict(set)

    def add(name, link):
        parts = os.path.realpath(link).split("/")
        store_path = "/".join(parts[:4])
        if store_path in by_path:
            groups[name].add(by_path[store_path])

    for link in glob.glob("/nix/var/nix/gcroots/auto/*"):
        src = os.readlink(link)
        head, sep, _ = src.partition("/.direnv/")
        add(head + "/.direnv" if sep else src, src)
    for pattern in ("profiles/*-link", "profiles/per-user/*/*-link", "gcroots/*"):
        for link in glob.glob(f"/nix/var/nix/{pattern}"):
            add(link, link)
    for link in ("/run/booted-system", "/run/current-system"):
        add(link, link)

    closures, count = {}, collections.Counter()
    for name, start in groups.items():
        seen, stack = set(start), list(start)
        while stack:
            for nxt in edges[stack.pop()]:
                if nxt not in seen:
                    seen.add(nxt)
                    stack.append(nxt)
        closures[name] = seen
        count.update(seen)

    def gib(ids):
        return sum(size[i] for i in ids) / GIB

    print(f"store {gib(size):.1f} GiB, rooted {gib(count):.1f} GiB")
    rows = [(gib(i for i in c if count[i] == 1), gib(c), n) for n, c in closures.items()]
    print("unique closure  root")
    for unique, total, name in sorted(rows, reverse=True)[:30]:
        print(f"{unique:6.1f} {total:7.1f}  {name}")

    patterns = sys.argv[1:]
    if patterns:
        gone = [n for n in closures if any(p in n for p in patterns)]
        kept = set().union(*(c for n, c in closures.items() if n not in gone))
        print(f"removing {len(gone)} matching roots frees {gib(set(count) - kept):.1f} GiB:")
        print("\n".join(f"  {n}" for n in gone))


if __name__ == "__main__":
    main()
