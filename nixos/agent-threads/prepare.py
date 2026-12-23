"""Runs on each fleet host: export conversation tables and list files to copy.

Prints one record per line, paths relative to $HOME:
  p MTIME_NS PATH   file to copy
  s NAME            exported database in STAGE
  e MESSAGE         something went wrong
"""

import glob
import os
import shutil
import sqlite3
import urllib.parse

STAGE = ".cache/agent-thread-backup"
TREES = [
    ".claude*/projects", ".codex*/sessions", ".codex*/archived_sessions",
    ".paseo/agents", ".paseo/projects", ".paseo/schedules", ".paseo/loops",
    ".paseo/creations", ".paseo/agent-requests",
]
FILES = [".claude*/history.jsonl", ".codex*/history.jsonl"]
# Only what index.py reads. The first column is the primary key.
DATABASES = {
    "t3.sqlite": (".t3/userdata/statev2.sqlite", {
        "projection_projects": "project_id, workspace_root",
        "orchestration_v2_projection_provider_threads": "provider_thread_id, payload_json",
        "orchestration_v2_projection_threads": "thread_id, payload_json",
        "orchestration_v2_projection_messages": "message_id, thread_id, role, created_at, payload_json",
    }),
    "opencode.sqlite": (".local/share/opencode/opencode-stable.db", {
        "session": "id, parent_id, directory, title, model, time_created, time_updated",
        "message": "id, session_id, time_created, data",
        "part": "id, message_id, time_created, data",
    }),
}


def export(src, dst, tables):
    db = sqlite3.connect(dst, timeout=60, uri=True)
    db.execute("attach ? as src", (f"file:{urllib.parse.quote(os.path.abspath(src))}?mode=ro",))
    db.execute("begin")
    for table, cols in tables.items():
        db.execute(f"create table {table} ({cols.replace(',', ' primary key,', 1)})")
        db.execute(f"insert into {table} select {cols} from src.{table}")
    db.commit()
    db.close()


def main():
    os.chdir(os.path.expanduser("~"))
    shutil.rmtree(STAGE, ignore_errors=True)
    os.makedirs(STAGE)
    for name, (src, tables) in DATABASES.items():
        if not os.path.isfile(src):
            continue
        try:
            export(src, f"{STAGE}/{name}", tables)
            print("s", name)
        except sqlite3.Error as e:
            if os.path.exists(f"{STAGE}/{name}"):
                os.remove(f"{STAGE}/{name}")
            print("e", f"export of {src} failed: {e}")
    paths = [p for pat in FILES for p in glob.glob(pat)]
    for pat in TREES:
        for tree in glob.glob(pat):
            for d, _, names in os.walk(tree):
                paths += [os.path.join(d, n) for n in names]
    for p in paths:
        try:
            st = os.lstat(p)
        except OSError:
            continue
        if os.path.isfile(p) and not os.path.islink(p) and "\n" not in p:
            print("p", st.st_mtime_ns, p)


if __name__ == "__main__":
    main()
