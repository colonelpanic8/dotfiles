"""Text-only store behind agent-thread-backup.

Usage:
  agent-threads-store missing TEXT_DIR < LISTING > PATHS
  agent-threads-store ingest STAGE_DIR TEXT_DIR
  agent-threads-store merge STAGED.sqlite STORE.sqlite

`missing` picks the files in prepare.py's listing whose stored copy is absent
or has a different mtime. `ingest` strips embedded images and other base64
blobs from each staged file and stores the rest as zstd, keeping the source
mtime. `merge` upserts rows, so conversations a host deletes stay in the store.
"""

import argparse
import concurrent.futures
import os
import re
import sqlite3
import subprocess
import sys

B64 = rb"[A-Za-z0-9+/_-]"
# A run that follows a JSON escape such as \n must leave the escape's own
# letters in place.
BLOB = re.compile(
    rb"(?:(?<=\\)(u[0-9a-fA-F]{4}|[nrtbf])|(?<!\\)(?<!" + B64 + rb"))(" + B64 + rb"{1024,}={0,2})"
)
MEDIA = (".png", ".jpg", ".jpeg", ".gif", ".webp", ".pdf", ".mp4", ".webm", ".zip")


def strip_blob(m):
    # Separator lines and repeated text also form long runs, but use few characters.
    if len(set(m.group(2))) < 24:
        return m.group(0)
    return (m.group(1) or b"") + b"[removed %d bytes]" % len(m.group(2))


def strip_blobs(data):
    return BLOB.sub(strip_blob, data)


def stored_name(rel):
    # .json records are small and index.py reads them directly.
    if rel.endswith((".json", ".zst")):
        return rel
    return rel + ".zst"


def missing(text_dir):
    want = {}
    for line in sys.stdin:
        kind, _, rest = line.rstrip("\n").partition(" ")
        if kind != "p":
            continue
        mtime, _, rel = rest.partition(" ")
        if rel.lower().endswith(MEDIA):
            continue
        # Codex can leave both x.jsonl and x.jsonl.zst; the plain one is fuller.
        name = stored_name(rel)
        if name not in want or not rel.endswith(".zst"):
            want[name] = (int(mtime), rel)
    for name, (mtime, rel) in want.items():
        try:
            if os.stat(os.path.join(text_dir, name)).st_mtime_ns == mtime:
                continue
        except FileNotFoundError:
            pass
        print(rel)


def ingest_file(stage, text_dir, rel):
    src = os.path.join(stage, rel)
    dst = os.path.join(text_dir, stored_name(rel))
    st = os.stat(src)
    if rel.endswith(".zst"):
        data = subprocess.run(["zstd", "-dcq", src], stdout=subprocess.PIPE, check=True).stdout
    else:
        with open(src, "rb") as f:
            data = f.read()
    data = strip_blobs(data)
    os.makedirs(os.path.dirname(dst), exist_ok=True)
    tmp = os.path.join(os.path.dirname(dst), f".{os.path.basename(dst)}.part")
    if dst.endswith(".zst"):
        subprocess.run(["zstd", "-q", "-f", "-12", "-o", tmp], input=data, check=True)
    else:
        with open(tmp, "wb") as f:
            f.write(data)
    os.utime(tmp, ns=(st.st_mtime_ns, st.st_mtime_ns))
    os.replace(tmp, dst)


def ingest(stage, text_dir):
    rels = {}
    for d, _, names in os.walk(stage):
        for n in names:
            rel = os.path.relpath(os.path.join(d, n), stage)
            if rel.lower().endswith(MEDIA):
                continue
            if stored_name(rel) not in rels or not rel.endswith(".zst"):
                rels[stored_name(rel)] = rel
    failed = 0
    with concurrent.futures.ProcessPoolExecutor(max(1, (os.cpu_count() or 2) * 3 // 4)) as ex:
        jobs = {ex.submit(ingest_file, stage, text_dir, r): r for r in rels.values()}
        for job in concurrent.futures.as_completed(jobs):
            try:
                job.result()
            except (OSError, subprocess.CalledProcessError) as e:
                failed += 1
                print(f"ingest {jobs[job]}: {e}", file=sys.stderr)
    return failed


def merge(staged, store):
    db = sqlite3.connect(store)
    db.execute("attach ? as staged", (staged,))
    for name, sql in db.execute("select name, sql from staged.sqlite_master where type = 'table'").fetchall():
        db.execute(re.sub(r"(?i)^create table", "create table if not exists", sql))
        cols = ", ".join(r[1] for r in db.execute(f"pragma staged.table_info({name})"))
        db.execute(f"insert or replace into main.{name} ({cols}) select {cols} from staged.{name}")
    db.commit()
    db.close()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("command", choices=["missing", "ingest", "merge"])
    ap.add_argument("args", nargs="+")
    a = ap.parse_args()
    if a.command == "missing":
        missing(*a.args)
    elif a.command == "ingest":
        sys.exit(1 if ingest(*a.args) else 0)
    else:
        merge(*a.args)


if __name__ == "__main__":
    main()
