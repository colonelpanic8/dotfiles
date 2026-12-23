#!/usr/bin/env python3
"""Price keep-outputs/keep-derivations: logical GiB live and dead under each.

sudo -n nix-store --gc --print-roots > roots.txt
python3 -I nix_retention.py roots.txt
"""

import re
import sqlite3
import sys
from collections import defaultdict

db = sqlite3.connect("file:/nix/var/nix/db/db.sqlite?mode=ro", uri=True)
pid, nar, drv = {}, {}, {}
for i, p, n, d in db.execute("select id,path,narSize,deriver from ValidPaths"):
    pid[p] = i
    nar[i] = n or 0
    if d:
        drv[i] = d
name = {i: p for p, i in pid.items()}
refs = defaultdict(list)
for a, b in db.execute("select referrer,reference from Refs"):
    if a != b:
        refs[a].append(b)
outs = defaultdict(list)
for a, p in db.execute("select drv,path from DerivationOutputs"):
    if p in pid:
        outs[a].append(pid[p])
roots = set()
for l in open(sys.argv[1]):
    m = re.search(r'-> "?(/nix/store/[^/"\s]+)', l)
    if m and m.group(1) in pid:
        roots.add(pid[m.group(1)])


def live(kd, ko):
    s = set(roots)
    t = list(roots)
    while t:
        x = t.pop()
        n = list(refs.get(x, ()))
        if kd and drv.get(x) in pid:
            n.append(pid[drv[x]])
        if ko:
            n += outs.get(x, ())
        for y in n:
            if y not in s:
                s.add(y)
                t.append(y)
    return s


G = 2**30
tot = sum(nar.values())
print("paths", len(nar), "total %.1f" % (tot / G), "roots", len(roots))
L = {}
for kd, ko in ((1, 1), (1, 0), (0, 0)):
    L[kd, ko] = s = live(kd, ko)
    print(
        "keep-drv",
        kd,
        "keep-out",
        ko,
        f"live {sum(nar[i] for i in s) / G:.1f} dead {(tot - sum(nar[i] for i in s)) / G:.1f}",
    )
d = L[1, 1] - L[1, 0]
print("largest only-kept-by-keep-outputs:")
for i in sorted(d, key=lambda i: -nar[i])[:25]:
    print("%.2f" % (nar[i] / G), name[i][44:])
