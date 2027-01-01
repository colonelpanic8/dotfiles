---
name: disk-space-cleanup
description: Investigate and safely reclaim disk space on this machine, especially on NixOS systems with heavy Nix, Rust/Haskell, Docker, and Podman usage. Use when disk is low, builds fail with no-space errors, /nix/store appears unexpectedly large, or the user asks for easy cleanup wins without deleting important data.
---

# Disk Space Cleanup

The job is to explain where all the space went, take the rebuildable part back,
and name what will refill it. Freeing enough to get past an error is not done.

## Rules that past runs got wrong

- **Account for the whole disk before choosing targets.** Index sizes must add
  up to `df` used within a few percent. Checking only the directories named in
  old notes misses whatever is new.
- **Rank by GiB.** Do not spend time on 1 GiB caches while a 100 GiB item is
  unexplained.
- **Report every item over 5 GiB**, including the ones you will not touch, so
  the user can decide about data only they can judge.
- **A finding needs an action or a question.** If something large is kept by a
  policy (GC settings, timer windows, backup retention), put that decision to
  the user. Do not only write it in a notes file.
- **Report `df` before and after.** Tool totals and `du` sums double-count
  hardlinks.

## 0. What already runs

`disk-janitor` (`nix-shared/disk-janitor/`) runs every 6 hours. It removes clean
worktrees (idle 2 days if pushed, 30 if not) and idle Cargo build dirs, and
frees more when the disk is filling up. `disk-janitor --dry-run` prints what it
would remove and why it kept the rest. When a cleanup finds something it should
have caught, fix it there.

## 1. Index once

```bash
cd /srv/dotfiles/dotfiles/agents/skills/disk-space-cleanup
df -h /; sudo tune2fs -l <root-dev> | grep -i 'reserved block count'   # ext4
scripts/disk_index.sh <scratch-dir>
```

It indexes every directory on `/` through a read-only bind mount, so it also
sees files hidden under other mounts. It prints the non-store total, the store
size and `df` used. Explain any large gap (deleted-but-open files, ext4 reserve). Then query `du.tsv`
instead of rescanning:

```bash
# directories over 4 GiB, up to 5 levels deep
awk -F'\t' '{p=$2; n=gsub("/","/",p)} $1>4*1048576 && n<=4 {printf "%.1f %s\n",$1/1048576,$2}' du.tsv | sort -k2
# totals by artifact type, wherever it is
awk -F'\t' '{n=split($2,a,"/"); for(i=1;i<=n;i++) if(a[i]~/^(node_modules|target|\.venv|\.gradle|build|\.git|dist-newstyle)$/){if(i==n)s[a[i]]+=$1;break}} END{for(k in s)printf "%.1f %s\n",s[k]/1048576,k}' du.tsv | sort -rn
```

Use the `disk-space-assessment` skill when a durable `ncdu` snapshot is wanted.

## 2. Clean, largest first

| Where | Check | Remove with |
| --- | --- | --- |
| `~/.cargo/build` (agent worktrees; tens of GiB each) | `scripts/cargo_build_shards.py` | same, `--yes` |
| `/nix/store` | `scripts/nix_retention.py roots.txt` | see below |
| `target/` dirs | `scripts/rust_target_dirs.py list`; idle time from newest file inside, not the dir's mtime | `... delete <path> --yes` |
| `node_modules` in idle worktrees | nothing tracked, no process inside, single-link bytes | `git clean -ndX`, then `-fdX`, on that path |
| Containers | `docker system df`, `podman system df`, `ps -a` | `docker`/`podman image prune -a` |
| Package caches | `pnpm store prune`, `npm cache clean --force`, `yarn cache clean`, `go clean -cache` | same |
| `/tmp`, `/tmp/claude-1000` | owner session, nested `.git`, results worth keeping | explicit paths |

### Nix

A host that still has `keep-outputs = true` (`nix config show`) keeps build-time
compilers, sources and wheels for everything rooted, and `--print-dead` does not
show them. Price it, then collect with the setting off for that run:

```bash
sudo nix-store --gc --print-roots > roots.txt
python3 -I scripts/nix_retention.py roots.txt
sudo systemd-run --unit=disk-cleanup-gc nix-store --gc --option keep-outputs false
```

Installed systems and dev shells stay; later rebuilds download more. Old
generations, `result*` links and stale `.direnv` dirs are the other levers. Rank
them by unique closure with `scripts/nix_root_sizes.py`; pass it substrings of
root paths to price removing several together, since what they share counts as
unique to none. Remove links first, then run one GC.

## 3. Safety

- Before deleting, look at what the directory holds. A `target/` or `/tmp` dir
  can contain logs, results or a Git checkout with the only copy of some work.
- Skip anything referenced from `/proc/*/{cwd,exe,fd,maps}` or written recently.
  Check paths with `scripts/proc_refs.py PATH...` as root.
  Do not scan a tree while running these checks on it, because your own scan
  counts as a reference.
- Count only single-link files as reclaimable. `~/.cache/uv` and pnpm trees
  look much larger than what deleting them frees.
- Never use `git worktree prune` for cleanup here, and never remove a dirty
  worktree.
- Always ask about datasets, evaluation caches, model runs, backups, VM or
  emulator disks, games and videos. State the size and the newest file date.
- At 0 bytes free, stop editing files. Free one large verified path first.

## 4. Report

1. `df` before and after.
2. What was removed, largest first.
3. Everything over 5 GiB that remains, and whether it is needed, rebuildable or
   the user's call.
4. What will refill the disk, and the setting that would stop it.

## References

- `references/history.md`: dated notes by host. Search it for a path or an error
  (GC lock pile-ups, ZFS datasets on `jimi-hendnix`, macOS, CI runners).
- `references/cleanup-patterns.md`: package cache details.
- `references/ignore-paths.md`, `references/rust-target-roots.txt`: scan config.

Update this file only when a rule or command changes, by editing the rule. Put a
host-specific note in `references/history.md` if it would change a later run. Do
not log routine cleanups.
