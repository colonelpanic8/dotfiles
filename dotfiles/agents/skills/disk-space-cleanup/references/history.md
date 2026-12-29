# Disk cleanup incident history

Verbatim run notes, moved out of SKILL.md on 2026-12-23. Search this file by host
or path name (`rg -n "ryzen-shine|uv cache" references/history.md`); do not read
it end to end. Where it conflicts with SKILL.md, SKILL.md wins.


## Disk Space Cleanup

Reclaim disk space with a safety-first workflow: investigate first, run obvious low-risk cleanup wins, then do targeted analysis for larger opportunities.

Bundled helpers:

- `scripts/rust_target_dirs.py`: inventory and guarded deletion for explicit Rust `target/` directories
- `scripts/proc_refs.py`: as root, report which paths running processes still use
- `scripts/nix_root_sizes.py`: rank Nix GC roots by unique retained size, and estimate the reclaim from removing a set of them
- `references/rust-target-roots.txt`: machine-specific roots for Rust artifact scans
- `references/ignore-paths.md`: machine-specific excludes for `du`/`ncdu`

### Execution Default

- Start with non-destructive investigation and quick sizing.
- Prioritize easy wins first (`nix-collect-garbage`, container prune, Cargo artifacts).
- Propose destructive actions with expected impact before running them.
- Run destructive actions only after confirmation, unless the user explicitly requests immediate execution of obvious wins.
- Capture new reusable findings by updating this skill before finishing.

### Workflow

1. Establish current pressure and biggest filesystems
2. Run easy cleanup wins
3. Inventory Rust build artifacts and clean the right kind of target
4. Investigate remaining heavy directories with `ncdu`/`du`
5. Investigate `/nix/store` roots when large toolchains still persist
6. Summarize reclaimed space and next candidate actions
7. Record new machine-specific ignore paths, Rust roots, or cleanup patterns in this skill

### Step 1: Baseline

Run a quick baseline before deleting anything:

```bash
df -h /
df -h /home
df -h /nix
```

Optionally add a quick home-level size snapshot:

```bash
du -xh --max-depth=1 "$HOME" 2>/dev/null | sort -h
```

### Step 2: Easy Wins

Use these first when the user wants fast, low-effort reclaiming:

```bash
sudo -n nix-collect-garbage -d
sudo -n docker system prune -a
sudo -n podman system prune -a
```

Notes:
- Add `--volumes` only when the user approves deleting unused volumes.
- Re-check free space after each command to show impact.
- 2026-10-21 `jimi-hendnix`: Docker initially reported 9.312 GB reclaimable;
  removing the approved six-week-old stopped test container with `docker rm`
  (without `-v`), then `docker image prune -a -f`, reclaimed 13.26 GB and
  preserved all 56 volumes. A stopped container can pin an additional image.
  Unprivileged `nix-store --gc` subsequently deleted 1,134 paths and reported
  23.3 GiB freed, with the system-generation symlinks verified unchanged.
  Concurrent builds caused free-space changes between measurements; report tool
  totals separately from the overall `df` change.
- Prefer `sudo -n` first so cleanup runs fail fast instead of hanging on password prompts.
- On macOS, a successful Xcode archive can still fail during `-exportArchive` with a generic `Copy failed` when the APFS data volume is full. Inspect the generated `.xcdistributionlogs` for `No space left on device`, and preserve several GiB of extra staging headroom for `XcodeDistPipeline` beyond the archive itself.
- If root is still tight after these, run app cache cleaners before proposing raw `rm -rf`:

```bash
uv cache clean
pip cache purge
yarn cache clean
npm cache clean --force
```

On current npm versions, `npm cache clean --force` leaves the separate
`~/.npm/_npx` package cache intact. When it is in scope and has no open files,
enumerate it with `npm cache npx ls` and remove the explicit listed keys with
`npm cache npx rm <key>...`; do not delete the directory directly.

For multiple pnpm store versions or older Yarn Berry caches, see
[package cache cleanup](references/cleanup-patterns.md#package-caches). Match
the pnpm executable to the store version before pruning.

#### Deduplication and ext4 reserve

- After GC, `sudo -n nix-store --optimise` can reclaim duplicate live store
  files without removing generations. On 2026-10-21 `jimi-hendnix`, it reported
  68.9 GiB freed by hard-linking 5,804,426 files. The full scan took about
  41 minutes, read 387 GiB, and peaked at 19.3 GiB RAM; allow for that load
  rather than treating it as an instant cleanup.
- For ext4, compare `df` with `tune2fs -l <verified-root-device>` before
  attributing unavailable space to files. This host's 5% reserve held about
  45 GiB. Reducing it to 1% with `tune2fs -m 1` exposed about 36 GiB while
  retaining about 9 GiB for root. Verify the mounted device, filesystem health,
  and current reserve first; this changes allocation policy, not used bytes.
- Run long maintenance under a named `systemd-run` service when the agent's
  server may restart. On NixOS use `/run/current-system/sw/bin/bash` and set
  `PATH=/run/current-system/sw/bin:/run/wrappers/bin`; `/bin/bash` may not exist
  and the default service PATH may omit `sh`. Check the unit and journal before
  restarting work: completed transient units can disappear. Use
  `RemainAfterExit=yes` for a oneshot that launches a detached container, or
  keep the container attached so systemd owns its actual lifetime.
- If `sudo` on PATH reports a missing setuid bit, check the real NixOS wrapper
  at `/run/wrappers/bin/sudo` before concluding privileged cleanup is unavailable.

### Step 3: Rust Build Artifact Cleanup

Do not start with a blind `find ~ -name target` or with hard-coded roots that may miss worktrees. Inventory explicit `target/` directories first using the bundled helper and the machine-specific root list in `references/rust-target-roots.txt`.

Inventory the biggest candidates:

```bash
python /srv/dotfiles/dotfiles/agents/skills/disk-space-cleanup/scripts/rust_target_dirs.py list --min-size 500M --limit 30
```

Focus on stale targets only:

```bash
python /srv/dotfiles/dotfiles/agents/skills/disk-space-cleanup/scripts/rust_target_dirs.py list --min-size 1G --older-than 14 --output tsv
```

Use `cargo-sweep` when the repo is still active and you want age/toolchain-aware cleanup inside a workspace:

```bash
nix run nixpkgs#cargo-sweep -- sweep -d -r -t 30 <workspace-root>
nix run nixpkgs#cargo-sweep -- sweep -r -t 30 <workspace-root>
nix run nixpkgs#cargo-sweep -- sweep -d -r -i <workspace-root>
nix run nixpkgs#cargo-sweep -- sweep -r -i <workspace-root>
```

Use direct `target/` deletion when inventory shows a discrete stale directory, especially for inactive repos or project-local worktrees. The helper only deletes explicit paths named `target` that are beneath configured roots and a Cargo project:

```bash
python /srv/dotfiles/dotfiles/agents/skills/disk-space-cleanup/scripts/rust_target_dirs.py delete /abs/path/to/target
python /srv/dotfiles/dotfiles/agents/skills/disk-space-cleanup/scripts/rust_target_dirs.py delete /abs/path/to/target --yes
```

Recommended sequence:

1. Run `rust_target_dirs.py list` to see the largest `target/` directories across `~/projects`, `~/org`, `/srv/dotfiles`, and other configured roots.
2. For active repos, prefer `cargo-sweep` from the workspace root.
3. For inactive repos, abandoned branches, and `.worktrees/*/target`, prefer guarded direct deletion of the explicit `target/` directory.
4. Re-run the list command after each deletion round to show reclaimed space.

On large JavaScript monorepos, the helper also traverses `node_modules`, `.git`,
and nested `.repos` directories before printing results. On `ryzen-shine`, a
full inventory spent over nine minutes in Paseo/T3 Code dependencies. Avoid
overlapping full scans; use a shared snapshot or `du` to locate a large target,
then validate that explicit path with the helper's dry-run `delete` command.

Machine-specific note:

- Project-local `.worktrees/*/target` directories are common cleanup wins on this machine and are easy to miss with the old hard-coded workflow.
- Check `/proc/*/maps` as well as cwd, executable, and file-descriptor links before deleting Rust caches. On 2026-10-22, an already-removed Keepbook build shard still had proc-macro libraries mapped by `rust-analyzer`; an fd-only check missed them. Treat an absent shard as already removed, and do not count its historical size as newly reclaimed space.
- `cargo-sweep` is installed through the NixOS `code.nix` package set, but stale manually-installed binaries under `~/.cargo/bin` can shadow `/run/current-system/sw/bin/cargo-sweep`. If `cargo sweep` fails with a missing loader or `No such file or directory`, run `type -a cargo-sweep` and remove the stale `~/.cargo/bin/cargo-sweep` entry.
- `cargo-sweep sweep -i/--installed` can fail when `rustup toolchain list` contains stale toolchains whose `rustc` no longer exists. On this machine, `1.68.2-x86_64-unknown-linux-gnu` caused `failed to determine fingerprint ... 'rustc': No such file or directory`.
- `/home/imalison/projects/codex/codex-rs/target` can be dominated by current-looking `target/debug/incremental` data that `cargo-sweep sweep -a` and `--maxsize` report as not removable. If it is stale and space pressure is high, use the guarded `rust_target_dirs.py delete ... --yes` workflow for that explicit target directory.
- `/home/imalison/projects/hypr-workspace-history/target` is a small non-Cargo false positive; the guarded delete workflow correctly rejects it because there is no Cargo project above the directory.
- `nixos/cargo-sweep.nix` defines a user timer for every user, `cargo-sweep-rust-targets.timer`, that every 6 hours runs `cargo-sweep sweep -r --hidden --time 2` across `$HOME/projects`, `$HOME/org`, `/srv/dotfiles`, and `$HOME/.cargo/build`, then deletes centralized cargo build dirs (`~/.cargo/build/<xx>/<hash>`) untouched for 2 days. `CARGO_BUILD_BUILD_DIR` (set system-wide in `nix-shared/system/essential.nix`) redirects cargo intermediate artifacts to `~/.cargo/build/`, so per-project `target/` dirs only hold final artifacts.
- `cargo-sweep` does not discover centralized `$HOME/.cargo/build/<xx>/<hash>` directories as Cargo workspaces; the timer's wrapper handles those separately. During acute pressure, a one-time 12-hour cutoff over those hash directories, skipping any directory with open files, reclaimed 19.57 GiB on 2026-07-20. Keep the persistent timer at its two-day safety window unless the user explicitly requests a configuration change.
- To map a `~/.cargo/build/<xx>/<hash>` shard to its workspace, run `cargo metadata --format-version 1 --no-deps --offline | jq -r .build_directory` in each candidate checkout. The hash is per workspace path, so every worktree gets its own full shard, and a project reached through a symlink (e.g. renamed `dominion-engine` -> `dominion-arena`) gets a separate shard for the old path. Shards no live checkout maps to are orphans; `deps/*.d` dep-info names their source paths.
- 2026-11-12 `ryzen-shine` (`/` 96%, 87G free -> 87%, 237G free; **+150G**): `~/.cargo/build` was 180G, ~178G of it `dominion-arena` shards (~9-19G each, debug + release + wasm) from 12 parallel T3 worktrees plus old-path orphans, all written within 27h, so the two-day timer could not touch them. The 12 T3 branches were merged and clean; deleting their 15 idle shards (no `/proc` refs, no writes in 60 min) freed 150G. Per-project `target/` dirs were only ~1.5G. Expect this whenever agents fan out many worktrees of a wasm-heavy workspace in one day.
- 2026-11-14 `ryzen-shine` follow-up, by tool: an abandoned 104G restic repo (a failed off-host backup with no snapshot referencing its packs) and a 19G phone-storage copy were removed on the user's go-ahead. `nix run nixpkgs#pnpm_11 -- store prune --store-dir ~/.local/share/pnpm/store` freed ~25G (45G -> 20G). Use the pnpm major matching the store's `vNN` dir, not `nixpkgs#pnpm`, which is newer. `uv cache clean` emptied a 19G cache but freed only ~0.9G because the cache is hardlinked into venvs. Stale Android/Gradle `app/build`, cabal `dist-newstyle`, `/tmp` verify checkouts, unused Gradle version dirs, and idle `~/.cache` entries freed ~65G more. Direnv `.direnv` dirs ≥14d old (skip any project with a live process cwd) plus `--delete-generations +5` on the system profile fed the GC, which deleted 18,207 paths and freed 122.6 GiB. Overall, `/` went from 227G free (88%) to 684G free (63%).
- `find` here is bfs: `-newermt "-1 day"` errors with "Invalid timestamp", and `2>/dev/null` turns that into a false "0 recent files". Use `-mmin -1440`, or `-printf '%T@'` and compare, for freshness checks. Under `bash -c`, `sudo` resolves to the non-setuid store copy; call `/run/wrappers/bin/sudo`.
- Later on 2026-07-20, repeating that acute-pressure workflow after verifying no active Cargo/Rust processes or open files reclaimed another 65.94 GiB from 32 centralized build shards and moved `/` from 98% used (18 GiB free) to 91% used (84 GiB free). Check freshness recursively within each hash directory, recheck immediately before deletion, and leave the persistent two-day timer unchanged.
- On 2026-07-20, `/` reached 100% with only 1.5 GiB free while all centralized build shards had recursive activity within 12 hours. After verifying no active Cargo/Rust processes or open files, a one-time six-hour cutoff removed the oldest 20 shards (last touched about 9.9 hours earlier) and reclaimed 29.24 GB of filesystem space, leaving 30 GB free. Reserve this shorter cutoff for acute pressure, validate the exact `<xx>/<hash>` paths, and leave the persistent two-day timer unchanged.
- 2026-11-11 `jimi-hendnix` (`/` 100%, 1.5G free -> 91%, 87G free). A T3 Code delegated task died with `SQLITE_FULL`. Another session's `nix-collect-garbage -d` was already running and freed about 14G; a second `nix-store --gc` would only wait on the GC lock, so let the existing one finish. The `cargo-sweep-rust-targets.service` freed nothing. The win was again `~/.cargo/build`: 24 shards with no file written in 12 hours and no `/proc/*/{fd,cwd,maps}` references held 76.3G, and removing them restored 72G of `df` space.
- 2026-11-12 `jimi-hendnix` (`/` 100%, 0 free -> 83%, 156G free). One session running many delegated agents on a single Rust repo filled the disk in hours: every worktree gets its own `~/.cargo/build/<xx>/<hash>` shard (about 3.5G each for that workspace), so 56 worktrees held 192G of 195G, all younger than the 12-hour cutoffs above. `git worktree add` then failed for a new agent, and Bash calls lost their output. Attribute shards to a project by crate name (`ls <shard>/debug/.fingerprint | grep '^<crate>-'`), then remove the ones with no file written in 30 minutes and no `/proc/*/{fd,cwd}` reference: 43 shards, 159G. An orchestrating session should delete each agent's shard when it merges that agent's work, and count 4G of disk per concurrent Rust worktree.
- 2026-11-12 `jimi-hendnix`, later that day (`/` 83%, 153G free): a follow-up "clean up the Rust stuff" request found Rust was no longer the problem. The total was about 54G: `~/.cargo/build` 41G, all project `target/` dirs 3.6G (`CARGO_BUILD_BUILD_DIR` keeps them small), registry 3.1G, and `~/.rustup` 6G. 16 of 20 shards had files written within 30 minutes, yet `pgrep` showed no cargo or rustc. Builds in sandboxed agents run in other PID namespaces, so trust shard mtimes over `pgrep`. Only four shards (3.8G) had gone eight or more hours without a write and had no `/proc` refs, and they were removed. Concurrent builds absorbed the gain in `df`. Home-wide, the larger levers were `~/projects` (136G), `~/.cache` (64G), `~/.local` (46G), `~/Games.ext4-old` (43G) and `~/.gradle` (22G). In the agent shell, `find` is a wrapper function, so call `/run/current-system/sw/bin/find` inside `bash -c` scans.
- 2026-11-16 `jimi-hendnix` (`/` 99%, 14G free -> 91%, 80G free; **+66G**). `~/.cargo/build` was 146G in 15 shards. One shard was 61G (`debug` + `release` + `wasm32` + `wasm-dev` + `wasm-release`, written 24 minutes earlier). Shard `deps/*.d` files list only registry paths, so attribute shards by `.fingerprint` crate names: 11 were dominion-arena and railbird-vision. Eleven shards had no write in at least 146 minutes and no `/proc` refs; deleting them freed 66G. A follow-up `nix-store --gc` freed nothing. The same day, `~/.cargo/build` and `~/.gradle` were moved onto the ZFS pool `tank` as `tank/cache/{cargo-build,gradle}` (`sync=disabled`, lz4, legacy mounts declared in `machines/jimi-hendnix.nix`). That took `/` to 81% (176G free). lz4 compressed cargo shards 2.6x and Gradle 1.6x. Copying 93G of small files took about 3.5 minutes. To move a live cache, stage-mount the dataset elsewhere and `cp -a` the idle contents. Then `mv` the old dir aside, mount the dataset at the real path, and copy in any shard that was busy during staging. Disk numbers for these caches now come from `zfs list -r tank/cache`, not `df /`.
- 2026-11-25 `ryzen-shine` (`/` 100%, 4.4G free -> 96%, 80G free; **+76G**). Several T3 dominion-arena worktree agents filled `~/.cargo/build` to 183G within the day; builds died with ENOSPC (cargo temp dir, `git add` index write). Another session's `sudo nix-collect-garbage -d` was already running, so it was left to finish. Ranking shards by their newest file's mtime (`find <shard> -type f -printf '%T@\n' | sort -n | tail -1`) found 39 untouched for 150+ minutes (~79G) and none referenced from `/proc/*/{cwd,exe,fd,maps}`; each was rechecked with `find -mmin -150` just before `rm -rf`. Concurrent builds took back about 17G within the hour.
- 2026-12-09 `ryzen-shine` (`/` 100%, 0.5G free -> 87%, 241G free; **+240G**). This time `~/.cargo/build` held only 6G in 7 shards, five of them busy. The Rust waste was in project `target/` dirs: 340 dirs totaling 59G under `~/projects/**/.worktrees` and `~/.t3/worktrees/{dominion-arena,dominion-engine,subtr-actor}`, so `CARGO_BUILD_BUILD_DIR` does not keep every target small. List them fast with `find <roots> -xdev -maxdepth 7 \( -name node_modules -o -name .git \) -prune -o -type d -name target -prune -print`, then size them with `xargs -P 16 du -sm`. Treat a target as idle if no file was written in 6h and nothing in `/proc/*/{cwd,exe,fd,maps}` points into it. The guarded helper removed 294 idle targets (54G). Caveats:
  - `rust_target_dirs.py delete` rejects the whole batch at the first non-Cargo path. Pre-filter for a `Cargo.toml` ancestor. The rejects were `Hyprland/src/layout/target` plus four `rmk*` worktree `target` dirs.
  - The maturin-built `railbird/railbird-vision/target` (9.1G) has no `CACHEDIR.TAG`, so don't use that tag as the only Cargo test.
  - At 0 free, a Claude Code Bash call returns a "Disk full" error and loses its output. Free a single large verified path first, then retry.
  - `systemctl is-active --quiet` fails for an `activating` oneshot, so a monitor loop on it ends while the GC is still running. Wait with `[ -d /proc/<pid> ]`, not `kill -0`, which fails with EPERM on root's GC process.
  - Other easy wins: `--delete-generations +5` (29 -> 5 generations) plus one `nix-store --gc` was the largest lever: 50,441 paths, 119.8 GiB. A second GC after removing the `.direnv` roots freed 12.9 GiB more. `pnpm_11 store prune` freed 3.5G. Gradle `caches/{8.14.3,8.9}` plus their wrapper dists, with no file touched in 14 days, freed 6.7G. Only 7 `.direnv` dirs were 14+ days idle.
- The Dec 10 follow-up on `ryzen-shine` reclaimed 108 GiB of Rust outputs.
  Check that Git tracks nothing under each target and inspect its immediate
  children before deleting it. Cargo profile names can be custom
  (`railbird-vision/target/climb` was a Cargo profile). In a mixed target,
  delete only verified profile directories. Centralized intermediate shards
  can contain only `debug/{build,incremental}` with a `.cargo-build-lock`.
  They may have no `deps` or `.fingerprint` directory.
- If an apparent orphan has only relative paths in its library dep-info,
  check integration test `debug/deps/*.d` files for an absolute workspace path.
  On `ryzen-shine`, `official_lifecycle-*.d` identified 7.9 GiB left by a
  removed Dominion Arena worktree. Check the path against live Cargo metadata
  and recheck recent writes and process references before removal.
- Size each central shard and its local target together in one `du -sxB1`
  call. Railbird Vision's two targets measured 7 GiB separately but added
  only 2.8 GiB after counting the shards. When clearing a busy project's
  cache, wait for an idle gap, check process references and take nonblocking
  exclusive locks on the existing Cargo build and artifact lock files.
  Keep the lock files in place while moving verified build directories
  aside on the same filesystem. Release the locks before removing the moved
  directories so a new build can start safely. When rechecking `/proc`
  after acquiring the locks, exclude only the cleanup process's own lock
  descriptors. They otherwise look like live references to every shard.
- Check both file mtime and ctime when sizing idle centralized Cargo caches.
  Sum allocated blocks for files with one hard link to get a conservative
  reclaim estimate. Profile directories containing `.cargo-build-lock`
  can exist at the shard root or one level below a target triple. On
  `ryzen-shine` on Dec 16, clearing outputs from 36 shards idle for at
  least six hours reclaimed 230 GiB in `df`, against 222 GiB of unshared
  file blocks in the preflight. Four recently written shards, including
  the 94 GiB largest shard, stayed in place.
- On Dec 21 on `ryzen-shine`, two idle central Cargo shards and three idle
  Freefall worktree `target/` directories held 93.5 GiB in unshared build
  outputs. Rechecking six hours of mtime and ctime, clean Freefall worktrees,
  and process references under the Cargo locks let the cleanup stage only
  generated files on the same filesystem. The caches were each under 40 KiB
  afterward, with their lock files in place. The root filesystem gained about
  109 GiB overall while a separate Nix garbage collection was running.
  A follow-up cleared 16.6 GiB from two more idle Freefall targets in dirty
  worktrees. Git tracked nothing under either `target/`. The before and after
  Git status and tracked diffs matched. An older target profile had only
  `.cargo-lock`, so lock the existing Cargo lock files for each profile.
  Two week-idle Dominion Arena Cargo caches under `/tmp` and two Railbird
  worktree `.venv` directories cleared another 36.5 GiB of file blocks.
  For a uv environment, confirm `pyvenv.cfg`, the project's `uv.lock`, and
  ignored environment contents. Take the existing `.venv/.lock` and recheck
  worktree process references before moving the environment aside. Compare
  Git status and tracked diffs after removal.
- A recent ctime on a central shard can come from deleting its worktree. On
  Dec 21 on `ryzen-shine`, three final artifacts showed a ctime 33 minutes
  newer than the last build because removing the worktree dropped their hard
  links. If the mtimes are old and the worktree is gone, the shard is an orphan.
- `git clean -fdX -- build/intermediates` deletes all of an ignored `build/`,
  including `build/outputs`. Git collapses a fully ignored directory to one
  entry, so narrower pathspecs do not protect its siblings. On Dec 21 on
  `ryzen-shine` this removed the APKs and one release `.aab` from nine idle
  Android checkouts. Always run the same command with `-n` first, and check
  `build/outputs` for release artifacts before cleaning an Android build.
- On Dec 21 on `ryzen-shine`, two unattached Docker registry volumes from an
  image-size experiment held 39 GB. The only system generation on an older
  nixpkgs revision held 68 GiB unique, while the newer ones shared nearly
  everything. Rank generations by unique closure before deleting several.

### Step 4: Investigation with `ncdu` and `du`

For worktree dependency cleanup, scope `git clean -ndX` and then
`git clean -fdX` to each explicit Git-ignored `node_modules` path.
Verify that Git tracks no files underneath and that the checkout has a
package manifest and lockfile. Preserve paths used by live processes or
shared through symlinks. Count a hardlinked inode as reclaimable only when
the deletion set includes every link.

On `ryzen-shine` on Dec 11, two React Native Android manifests appeared
recently edited in 12 Railbird Mobile worktrees because they shared inodes
with the primary checkout. Compare device and inode before treating a
file timestamp as local activity. With the primary copy retained and
no local writes or live references, cleaning those installs freed 12.6 GiB
from 38.2 GiB of summed per-install usage.

Avoid mounted or remote filesystems when profiling space. Load ignore patterns from `references/ignore-paths.md`.

Prefer the local `safe_ncdu` wrapper over raw `ncdu` invocations. It writes compressed exports under the predictable, shared `/srv/disk-space-assessments/` location (`users`-group readable, not a per-user `~/.cache` dir), records the exclude list beside each export, excludes mounted descendants of the scan root, and keeps a `latest-<root>.json.zst` symlink (plus `.excludes`/`.meta` sidecars) pointing at the most recent run for each root so later analysis and later sessions — and other accounts in the `users` group — never have to guess a path or rescan:

```bash
safe_ncdu /home/imalison
sudo -n env HOME=/home/imalison safe_ncdu /
safe_ncdu /nix/store
safe_ncdu top /srv/disk-space-assessments/latest-root.json.zst 30 /home/imalison
safe_ncdu open /srv/disk-space-assessments/latest-root.json.zst
```

Check the snapshot's `.meta` sidecar for its host, timestamp, and status before
using it. On `ryzen-shine` on Dec 21, a terminated scan left a 192 MiB export
with `status=failed`, and `latest-root.json.zst` still pointed to the Dec 11
scan. For urgent triage, size the likely cache directories directly with
bounded `du -x` probes while waiting for a fresh snapshot.

Only fall back to raw, non-persistent `ncdu -x "$HOME"` / `sudo ncdu -x /` for a quick interactive look when `safe_ncdu` itself is broken — never use it as the recorded evidence for an assessment. If `ncdu` is missing entirely, use `nix run nixpkgs#ncdu -- -x "$HOME"` the same way, as a one-off, not as a substitute for a `safe_ncdu` snapshot.

On 2026-10-20, `/srv/disk-space-assessments` on `jimi-hendnix` was
`root:users` mode `2750`: group-readable but not group-writable. Without sudo,
`safe_ncdu` failed to create its export and sidecars. Use an explicit persistent
fallback such as `SAFE_NCDU_DIR="$HOME/disk-space-assessments" safe_ncdu "$HOME"`
and report that exact location. For a snapshot rooted at home, query its top
level with `safe_ncdu top <snapshot> 30` (omit PATH); PATH traverses relative
to the snapshot root, so passing the absolute home path returns no rows.

For quick, non-blocking triage on very large trees, prefer bounded probes:

```bash
timeout 30s du -xh --max-depth=1 "$HOME/.cache" 2>/dev/null | sort -h
timeout 30s du -xh --max-depth=1 "$HOME/.local/share" 2>/dev/null | sort -h
```

Machine-specific heavy hitters seen in practice:

- 2026-11-06 `mac-demarco-mini` (4.9 GiB free -> 13 GiB): kat's
  `~/Library/Logs/git-sync-rs.log` was the cause again, 4.26 GB of `Authentication failed during
  git fetch` retries on every file change until git-sync panicked on ENOSPC
  on Oct 31. Commit `2f99245b` had already dropped git-sync from kat's
  account, but HM left four stale `org.nix-community.home.git-sync-*.plist`
  files in kat's `~/Library/LaunchAgents` that would reload at login. They
  were moved to `~/Library/LaunchAgents.disabled-git-sync/`. On a recurrence,
  check that directory first. The verified `gzip -1` archive was 54 MB.
  `pnpm store prune` (via `nix shell nixpkgs#pnpm_11`, store
  `~/Library/pnpm/store/v11`) freed 1.1 GB. CocoaPods and Homebrew caches
  freed about 2.5 GiB. The store was fully rooted: dropping three old system
  generations freed only 20 MiB. With approval, `xcrun simctl delete all` as
  kat (imalison is now the primary account) and
  `xcrun simctl runtime delete <iOS 18.4 UUID>` took free space from 13 to 26 GiB,
  arriving over about a minute after the commands returned. The 18.4 source
  asset `AssetsV2/.../6fb1e5fe...asset` (8.3G) stayed again, the same as on 2026-07-13.
  Still open: the t3code-assembly `refresh` worktree (8.9G `ios-release` +
  3.6G `node_modules`, active within a day).
  Run commands as imalison with
  `ssh kat@mac-demarco-mini 'sudo -n -u imalison -i bash -s' <<'EOF'`,
  because nested `bash -lc '...'` quoting breaks.
- 2026-12-11 `mac-demarco-mini` (8.2G free -> 22G, then ~27G mid-build). A
  nix-darwin 26.11 -> 27.05 bump needed ~16 GiB unpacked plus ~1,000 local
  builds, and the first attempt hit 0 bytes free. `min-free` is 10G and
  `max-free` 20G, and imalison isn't a trusted user, so `--option min-free 0`
  is ignored. Auto-GC ran mid-build. Get ~25G free before a nixpkgs-major
  switch. Wins, in order: stale `nix-darwin/result` link, `--delete-generations
  +3` then `+1`, and `nix-store --gc` (8.1 + 1.6 GiB). Then `pnpm_11 store
  prune` (`~/Library/pnpm/store`, 3.56 GB), `~/Library/Caches/CocoaPods`
  (1.4G), and 2-day-idle Xcode DerivedData. Also removed: `iOS DeviceSupport`
  (4.5G), idle `~/.cargo/build` shards (2.7G), and `~/.cache/nix` (1G). The
  biggest late win was idle DerivedData inside
  `~/dev/t3code-assembly/.worktrees/ios-railbird/ios-release/` (5.5G) and
  `~/projects/railbird-mobile/ios/build` (3.9G). Keep the `.ipa`, `.xcarchive`
  and provenance files next to that DerivedData. After a failed build, free
  non-Nix space rather than running GC, which deletes the paths already fetched.
- 2026-12-06 `mac-demarco-mini` (118 MiB free -> 18 GiB; **+18G**). An iOS
  `xcodebuild` died on ENOSPC and Claude Code Bash calls briefly failed too.
  `nix-store --gc --print-dead` was 0. Fast relief came from removing a 5-day-idle
  Xcode DerivedData dir (5.1G) and `~/Library/Caches/CocoaPods` (3.3G). After that,
  `sudo -n nix-env --profile /nix/var/nix/profiles/system --delete-generations +3`
  (16 nix-darwin generations, 252–267) plus `sudo -n nix-store --gc` freed
  12.0 GiB. imalison's `sudo -n` works on this host now. Nix lives on its own
  APFS volume (`disk3s7`, `/nix`) but shares the container's free space.
- 2026-10-08 `mac-demarco-mini`: kat's git-sync log reached 9,414,068,983
  bytes. Booting out `user/501/org.nix-community.home.git-sync-rs`, compressing
  the log on the Mac with `gzip -1`, and verifying decompressed size and SHA-256
  preserved it in a 114,667,965-byte archive. Truncating the verified original
  increased APFS free space from about 598 MiB to 9.3 GiB. Sample compression
  before starting when little space remains; keep private logs on their source
  machine unless cross-machine transfer is explicitly authorized. The running
  watcher still used an old configuration containing Claude history, while the
  updated dotfiles source had removed it; verify the loaded launchd job's actual
  arguments, not just the current source module.
- 2026-09-06 `mac-demarco-mini`: `~/Library/Logs/git-sync-rs.log` reached
  30.5 GiB and exhausted the shared APFS container, crashing Paseo with
  `ENOSPC`. The watcher repeatedly failed on missing Claude `plans` and
  `tasks` directories. Stop the watcher before archiving its log; streaming
  `gzip -1 -c` over SSH to another host preserved the entire log in 403 MiB.
  Verify the decompressed byte count and SHA-256 against the source before
  removing it. At 106 MiB free, both shell redirection and `truncate -s 0`
  failed with `ENOSPC`; unlinking the verified, archived log succeeded and
  recovered about 31 GiB. Restore the missing watch directories before
  restarting the watcher. The Linux `safe_ncdu` helper currently fails on
  this Mac because `findmnt` is unavailable; record that coverage gap.
- 2026-07-24 `ryzen-shine` online partition reclaim: GPT partition numbers
  were not in physical order. `/boot` (`nvme0n1p3`) and root
  (`nvme0n1p4`) physically preceded the obsolete Microsoft-reserved
  (`p1`) and `/shared` NTFS (`p2`) partitions. After preserving an
  `sfdisk` text dump and raw GPT sectors, unmounting `/shared`, and
  validating the exact replacement table with `sfdisk --no-act`, writing
  the table required `sfdisk --no-reread` because root was mounted.
  `partx --delete --nr 1:2 /dev/nvme0n1` removed the deleted, unmounted
  partition devices from the running kernel, and
  `partx --update --nr 4 /dev/nvme0n1` exposed the enlarged root boundary.
  `resize2fs /dev/nvme0n1p4` then grew ext4 online. Always revalidate the
  disk ID, partition starts, PARTUUIDs, mount state, and exact physical
  order before reusing this pattern.
- 2026-07-22 zero-free-space failure mode: with `/` reporting zero bytes
  available, `apply_patch` truncated an untracked shell function to zero bytes
  before reporting its write failure. Stop all source-file writes as soon as
  the filesystem reaches 100%, reclaim headroom first, and re-check the exact
  byte size of any file involved in the failed write before continuing.
- 2026-07-10 `railbird-sf` incident: K3s reported `DiskPressure` even with tens of GiB free because its container `imagefs` shares `/`, kubelet image GC used the default 85% high-water mark, and the K3s config overrode only `nodefs` eviction thresholds. `crictl imagefsinfo` showed only ~677M of images, so image GC could not reclaim its requested ~149G and repeatedly evicted application pods. Set matching `imagefs.available` values alongside `nodefs.available` in `eviction-hard`, `eviction-soft`, and `eviction-soft-grace-period`; verify via K3s eviction-manager logs rather than trusting `df` alone.
- `~/.cache/uv` can exceed 20G and is reclaimable with `uv cache clean`.
- If `uv cache clean` reports that the cache is currently in use, do not add `--force`; leave it for a later idle cleanup so an active environment or install is not disrupted.
- On 2026-07-21 this host had no `uv` executable on PATH; after confirming no open references or writes in the last hour, directly removing the idle `~/.cache/uv` directory reclaimed 8.2G.
- 2026-07-23 Railbird Mobile Yarn Berry/Nix rebuild: regenerating a large `fetchYarnBerryDeps` offline cache and then materializing `node_modules` exhausted the filesystem with only 299 MiB free. Removing 803 MiB of task-created conversion scratch and running unprivileged `nix store gc` reclaimed 15.4 GiB; the final `node_modules` derivation then succeeded with about 18 GiB free. Preserve roughly 18 GiB of headroom for this dependency build.
- `~/.cache/yarn` and `~/.cache/cabal` can together exceed 4G on this machine; after checking for open files and recent writes, clearing these dependency caches is a safe reclaiming step (dependencies will be redownloaded or rebuilt).
- `~/.cache/pypoetry` can exceed 7G across artifacts, repository cache, and virtualenvs; inspect first, then use Poetry cache commands or targeted virtualenv removal.
- `~/.cache/google-chrome` can exceed 8G across multiple Chrome profiles; close Chrome before clearing profile cache directories.
- `~/.cache/spotify` can exceed 10G; treat as optional app-cache cleanup.
- `~/.gradle` can exceed 8G, mostly under `caches/`; prefer Gradle-aware cleanup and expect dependency redownloads.
- `~/.local/share/picom/debug.log` can grow past 15G when verbose picom debugging is enabled or crashes leave a stale log behind; if `picom` is not running, deleting or truncating the log is a high-yield low-risk win.
- `~/.local/share/Trash` can exceed several GB; empty only with user approval.
- On the macOS Codex host, `~/.cache/keepbook-cargo-target` can grow to several GiB as a Rust target cache and is safe to remove when not actively building keepbook.
- On the macOS Codex host, `nix run github:ccusage/ccusage/v20.0.17` attempted a source build of 213 Rust derivations (about 1.5 GiB unpacked) and exhausted the nearly full APFS container. For ccusage-fleet remotes without `npx`, prefer `nix shell nixpkgs#nodejs --command npx --yes ccusage@<version> ...`; the npm package uses a prebuilt native binary. After aborting the Rust build, unprivileged `nix store gc` removed 670 dead paths (estimated at 4.5 GiB) and increased APFS free space from 207 MiB to 6.2 GiB.
- On the macOS Codex host, large low-risk cache wins have included `~/Library/Caches/Homebrew` via `brew cleanup --prune=all -s`, Yarn/npm/CocoaPods caches, `~/Library/Caches/com.spotify.client`, `~/Library/Caches/ms-playwright`, and stale app updater caches such as `~/Library/Caches/com.anthropic.claudefordesktop.ShipIt`.
- 2026-07-20 macOS cache cleanup: `yarn cache clean` reclaimed the 3.1 GiB `~/Library/Caches/Yarn/v6` cache. Removing stale Sparkle payloads under `~/Library/Caches/com.openai.codex/org.sparkle-project.Sparkle/Installation` (1.9 GiB) and `~/Library/Caches/com.anthropic.claudefordesktop.ShipIt/update.MKJITXP` (751 MiB) increased available Data-volume space from 4.1 GiB to 11 GiB.
- 2026-07-20 macOS Railbird iOS build: a clean signed simulator build used about 5 GiB of task-specific DerivedData and failed at `GenerateDSYMFile` when less than 1 GiB remained. Removing only that task's DerivedData before rebuilding, then running `sudo -n nix-collect-garbage -d`, provided enough headroom; preserve at least 6 GiB free for a clean build.
- 2026-07-21 macOS Railbird TestFlight archive: clearing the regenerable `~/Library/Caches/Google` cache reclaimed about 1.1 GiB while Xcode was archiving. Chrome may retain a live cache directory, so partial-removal "Directory not empty" messages are expected; remeasure reclaimed space rather than treating them as a cleanup failure.
- 2026-07-21 macOS Railbird worktree release: symlinking `node_modules` to the primary checkout caused Xcode duplicate React-Fabric copy outputs. A worktree-local hard-link copy (`cp -al <primary>/node_modules node_modules`) kept CocoaPods paths local while adding minimal data volume.
- On the macOS Codex host, allowing `direnv` in a fresh `railbird-mobile/.worktrees/*` worktree can materialize the full Android SDK dev shell even for workflow-only edits. When free space is already low, use the existing root worktree's tools or direct formatters first; a failed shell realization followed by `sudo -n nix-collect-garbage -d` reclaimed about 6.3 GiB on 2026-07-12.
- 2026-07-13 macOS Railbird worktree cleanup: a fresh Android dev-shell realization repeatedly filled the disk while unpacking NDK r23b. After the failed build exited, 463 paths were dead; `sudo -n nix-collect-garbage -d` reclaimed 12.0 GiB. Avoid retrying that worktree shell and reuse the main worktree's dependencies/toolchain when the task only needs formatting, linting, or TypeScript checks.
- 2026-07-09 macOS runner cleanup: `sudo -n nix-collect-garbage -d` removed 11,455 unreferenced store paths and reclaimed 24.4 GiB, increasing shared APFS container free space from about 3 GiB to 30 GiB. The preflight estimate from the Nix DB reported only 15.6 GiB of dead-path `narSize`, so actual reclaimed filesystem space can be materially larger.
- 2026-07-09 Xcode runner update: `mas outdated` correctly detected Xcode 16.3 -> 26.6, but `mas upgrade 497799835` stalled when no active App Store purchase account was present (`needsAuthentication because appleID is nil` in unified logs). Verify App Store sign-in before relying on unattended `mas` upgrades.
- On the macOS Codex host, `/private/var/folders/*/*/X/*.code_sign_clone` can accumulate stale app framework copies, especially Chrome and Codex clones. Remove only stale clone directories after checking age; avoid blind deletion of the whole `/private/var/folders` tree.
- On the macOS Codex host, `~/Library/Developer/CoreSimulator/Caches/dyld` can exceed several GiB. Clean it only after confirming simulator shutdown is acceptable, because CoreSimulator services may be running.
- On the macOS Codex host, `xcrun simctl runtime delete <UUID>` can remove an installed simulator runtime while its source MobileAsset remains under `/System/Library/AssetsV2/com_apple_MobileAsset_iOSSimulatorRuntime`. In a 2026-07-13 iOS 18.4 cleanup, the runtime and its mounted Cryptex image disappeared but the 8.3 GiB source asset remained; do not raw-delete system-managed `AssetsV2` content, and measure actual APFS free-space change rather than assuming the runtime's displayed size is fully reclaimed.
- 2026-12-28 `mac-demarco-mini` (macOS 26.5.2): Apple Intelligence had already been turned off, and the foundation, image, and Xcode predictive completion assets still totaled 27.6 GiB in `du`. Review and build the pinned [UAF reset helper](https://github.com/pmorgaonkar/Apple-AI-remover/blob/137da48e7ae440003616cb3abdb4b620c52e06b3/uaf-reset.m) with `xcrun clang -fobjc-arc -framework Foundation -framework CoreFoundation`. As the logged-in user, reset `com.apple.modelcatalog` and `com.apple.MobileAsset.UAF.FM.Visual`. Reset `com.apple.MobileAsset.UAF.FM.CodeLM` if the Xcode model is also in scope. The asset service removed all active `.asset` directories and APFS free space increased by 11.8 GiB. About 8 GiB remained in `.asset.purged` directories. The `mobileassetd` log reported `EROFS` when it tried to remove them. A reset can succeed despite those residual files. Measure with `df -k /System/Volumes/Data` and check for newly downloaded `.asset` directories. The reset does not block future downloads.
- `/var/lib/private/gitea-runner` can exceed 50G and is not visible to an unprivileged `ncdu /` scan; use `sudo -n env HOME=/home/imalison safe_ncdu /` when `/var` looks undercounted.
  - Validated cleanup pattern: stop `gitea-runner-nix.service`, remove cache/work directories under `/var/lib/private/gitea-runner` (`.cache`, `.gradle`, `action-cache-dir`, `workspace`, stale nested `gitea-runner`, and nested `nix/.cache`/`nix/.local`), recreate `action-cache-dir`, `workspace`, and `.cache` owned by `gitea-runner:gitea-runner`, then restart the service.
  - Preserve registration/config-like files such as `/var/lib/private/gitea-runner/nix/.runner`, `/var/lib/private/gitea-runner/nix/.labels`, `/var/lib/private/gitea-runner/.docker/config.json`, and SSH/Kube material.
- On the macOS runner, state is split between `/private/var/lib/gitea-runner` and `/Users/gitea-runner`; the daemon label is `org.nixos.gitea-runner-nix`. Stop it with `sudo -n launchctl bootout system /Library/LaunchDaemons/org.nixos.gitea-runner-nix.plist`, clear only regenerable action clones/caches/temp data, recreate required directories as `gitea-runner:staff`, then restore it with `launchctl bootstrap` and verify it is running.
  - The iOS workflow may mount `/Volumes/Extreme SSD/railbird-mobile-ci/build.sparseimage` inside an action worktree. A failed cleanup can delete the sparse-image pathname while leaving its disk image attached. If `hdiutil info` shows that missing path under `mounting user: gitea-runner`, unmount the exact stale worktree mount, identify the parent disk device from the same `hdiutil info` image block, and detach that device with `sudo -n hdiutil detach /dev/diskN`. Never infer or detach a disk from its number alone.
  - Preserve `.runner`, configuration, SSH material, keychains, and provisioning profiles. Validated regenerable targets include `action-cache-dir`, runner `.cache` and `tmp` contents, Cargo registry cache, CocoaPods repos, and runner-owned Xcode caches/DerivedData when no job is active.
  - `/Volumes/Extreme SSD` is ExFAT with `noowners`, so it is not a safe direct home or worktree filesystem for Git, Nix, CocoaPods, or Xcode. Use a capped APFS sparse bundle stored on the SSD, keep registration and credential state internal, and make runner startup fail closed rather than falling back to the internal disk when the image is unavailable.
  - 2026-07-22 external SSD audit: stale Cargo `target` directories and JavaScript `node_modules` under `/Volumes/Extreme SSD/Projects` occupied about 60 GiB. These are the first candidates for creating runner-image headroom, but delete them only after approval and after checking for active builds.
  - 2026-07-22 validated migration: deleting seven approved `target`/`node_modules` trees reclaimed 59.1 GiB and moved the external SSD from 46 GiB to 105 GiB free. A 64 GiB APFS sparse bundle at `/Volumes/Extreme SSD/railbird-runner/runner.sparsebundle` mounted successfully at `/private/var/lib/gitea-runner-external`; its initial physical size was 37 MiB. The live runner used the external `work` directory plus external Cargo, Rustup, Gradle, CocoaPods, Yarn, npm, Go, pip, uv, XDG, runtime, and temp caches, while registration and credential state stayed internal.
  - 2026-07-22 internal cleanup: clearing inactive user build/package caches, deleting the superseded nix-darwin generation, and running `nix-collect-garbage` moved the internal APFS pool from about 3.4 GiB to 17 GiB free; the final Nix GC alone reported 8.6 GiB reclaimed. The active configuration schedules daily GC and optimisation at 04:15 and reserves free space so future builds trigger cleanup before the disk reaches zero.
  - 2026-07-22 T3 Code rebuild: compressing the pnpm dependency store exhausted the APFS pool even after a failed build had recovered 5.3 GiB free. `sudo -n nix-collect-garbage -d`, `brew cleanup --prune=all -s`, and `npm cache clean --force` reclaimed another 4.3 GiB. A subsequent rebuild that needed both the active and replacement T3 closures was unblocked by `pnpm store prune`, which removed 133,104 files / 1,795 packages and reclaimed 5.32 GiB. Preserve roughly 10 GiB of build headroom for this derivation.
  - 2026-08-02 runner-image cleanup: with no active job or open files, stale `nix-shell.*` scratch under `/private/var/lib/gitea-runner-external/cache/tmp` occupied 8.8 GiB. Boot out `org.nixos.gitea-runner-nix`, terminate any orphaned `mount-gitea-runner-storage` or job `log stream` processes that still reference the mount, clear only the validated temp contents, detach the exact device identified by the `runner.sparsebundle` block in `hdiutil info`, and run `hdiutil compact` before bootstrapping the runner again. Compaction reclaimed 18.3 GB of physical SSD space; verify both the mount and runner PID afterward.
  - 2026-08-02 external Paseo cleanup: `/Volumes/Extreme SSD/Projects/paseo/node_modules` consumed 70 GiB on ExFAT because its 1 MiB allocation units massively amplified a dependency tree of small files. After confirming the running Paseo app and daemon came from installed Nix paths and that no process or open file referenced the checkout, deleting that exact regenerable directory reclaimed 70 GiB. Long ExFAT deletions may outlive an `exec` yield while continuing under the session manager; locate and monitor the original `rm` PID to completion instead of starting a competing deletion.
- 2026-08-05 `railbird-sf` remote cleanup (`/` at 100%, 109 MiB free → 86%, 124 GiB free): the three big reclaimable pools were podman image storage, agent worktrees, and Nix-store roots those worktrees pinned. `sudo -n podman system prune -a -f` reclaimed 31.5 GB (three 10.5 GB registry-tagged `railbird-full` images plus stale `org-agenda-api` tags — all re-pullable from `us-central1-docker.pkg.dev`; running kokoro/org-agenda-api containers kept their images). The validated worktree sweep over `~imalison/projects/{paseo,subtr-actor,rocket-sense,t3code}/.worktrees` removed ~60 clean worktrees (~85 GiB apparent; paseo `rebase-pr-*` worktrees are ~3 GiB each from node_modules) and skipped 13 with real uncommitted work. Rerunning `nix-collect-garbage -d` AFTER the worktree sweep freed 10.4 GiB vs 0.4 GiB before it — removed worktrees' `.direnv` profiles were the roots, so always GC again after a worktree purge. Left intact: 144 GiB of live k3s PVCs under `/var/lib/rancher/k3s/storage` (rocket-sense postgres + storage — application data, never deletable), gitea-runner `.gradle` (33 GiB, an Android CI job was actively running — Gradle/Kotlin daemons visible in `ps`), and `/tmp/paseo-*` agent caches. `journalctl --vacuum-size=500M` freed 0B (all 4 GiB was active journals). New failure pattern: `git worktree remove --force` can FAIL and leave an orphan when the checkout contains root-owned files (container-run `__pycache__`); the fix is `sudo rm -rf` of the verified-clean leftover, then `git worktree prune`.
- On `mac-demarco-mini`, imalison historically needed a password for `sudo -n`
  and root SSH was denied. As verified 2026-10-08, `ssh kat@mac-demarco-mini`
  has working passwordless sudo and can administer both users. Remaining large
  admin-only candidates seen 2026-08-05: `AssetsV2` Apple Intelligence models
  ~21 GiB (system-managed, do not raw-delete), iOS simulator runtimes 16 GiB
  (18.4 + 26.5), kat's `.yarn` cache 6.3 GiB (already empty on 2026-10-08).
- On macOS, `safe_ncdu scan` currently assumes Linux `findmnt` and cannot make a fresh snapshot. Use `ncdu -0 -x -c -o <snapshot>.json.zst /System/Volumes/Data`, then use `safe_ncdu top` with `zstdcat` available to query it.
- `~/projects/*/target` directories can dominate home usage. Recent example candidates included stale `target/` directories under `scrobble-scrubber`, `http-client-vcr`, `http-client`, `subtr-actor`, `http-types`, `subtr-actor-py`, `sdk`, and `async-h1`.
- 2026-05-26 cleanup: deleting explicit Cargo-backed targets under `~/projects/{keepbook,subtr-actor,rlru,rocket-sense,boxcars,rumno}` plus stale `subtr-actor/.worktrees/*/target` reclaimed about 65G by helper sizing and moved `/` from 100% used to 89% used. A final all-depth scan left no `~/projects` Rust `target/` directories over 500M.
- 2026-05-26 cleanup: when `cargo test` is actively running in `~/projects/subtr-actor`, leave `subtr-actor/target` alone and delete only inactive Cargo-backed targets. Deleting `keepbook`, `rlru`, `rocket-sense`, `rumno`, and stale `subtr-actor/.worktrees/*/target` reclaimed about 24.5G by helper sizing.
- 2026-05-26 cleanup: `~/projects/nixpkgs/.worktrees/*/result` symlinks pinned several GiB of Nix closures, and clean registered nixpkgs worktrees were about 460M each. Removing stale `result` symlinks, running GC, and removing clean worktrees while preserving dirty ones moved `/` from 100% used to about 90% used.
- 2026-05-27 cleanup: under `~/projects`, `hypr-workspace-history/target` can be a Rust-style build cache even though the guarded helper rejects it because no `Cargo.toml` is present; inspect and remove that explicit cache manually if present. Preserve `~/projects/Hyprland/src/layout/target`, which is source code, not a build artifact.
- 2026-07-18 agent-worktree purge (`railbird/.agents/worktrees`, `railbird-mobile/.worktrees`+`.claude/worktrees`, `subtr-actor/.worktrees`, `rocket-sense/.claude/worktrees`): validated safety workflow for bulk `git worktree remove` across many agent-generated worktrees:
  - **Check for an active session first, before checking git state.** Scan `/proc/*/cwd` for every candidate worktree path; a live Claude/Codex agent process with cwd inside one (e.g. `railbird-mobile/.claude/worktrees/pr-1840-ci-comments-7df0a9` in this run) means skip it outright — removing the worktree out from under a running agent is a correctness hazard regardless of git state.
  - `git worktree remove` (even `--force`) never deletes the branch or its commits, only the linked checkout — so a clean worktree on an *unpushed* named branch is still safe to remove; the commits remain reachable in the main repo's refs afterward. Only **uncommitted working-tree changes** are actually at risk of being lost.
  - For a clean worktree in **detached HEAD**, check `git branch --contains <commit> -a` before removing — if the commit is already an ancestor of `master` or another branch (pushed or local), it's safe; if not, it's only reflog-recoverable and riskier.
  - A single-line `M <submodule-path>` diff (e.g. `M gql`, `M vendor/subtr-actor`) is routine submodule-pointer drift from a stale checkout, not real work — treat it as safe to discard, unlike a real source-file diff.
  - Some worktree directories can be **orphaned**: still present on disk but no longer in `git worktree list --porcelain` (their `.git` gitdir file points at a `.git/worktrees/<id>` entry git has already forgotten, so `git status` fails with `fatal: not a git repository`). These can't be cleaned with `git worktree remove`; `rm -rf` the directory directly, then `git worktree prune`.
  - Result: 4/5 `railbird/.agents/worktrees` removed (28G), 6/7 `railbird-mobile` worktrees removed (skipped the active session and a `/tmp` worktree with unexplained untracked credential-like files: `access_tokens.db`, `credentials.db`, `legacy_credentials/`), 2/3 `subtr-actor/.worktrees` removed, 13/15 `rocket-sense/.claude/worktrees` removed (2 were already-orphaned). Net effect on this run: `/` went from 94% used (54G free) to 82% used (155G free), combined with rancher/gradle/tmp/node_modules cleanup below.
- 2026-07-18 cleanup: `/var/lib/rancher` (4.7G) was orphaned state from a fully uninstalled `rancher-desktop`/`containerd`/`k3s` (all `systemctl is-enabled` returned `not-found`) — safe to `sudo rm -rf` outright, no service to stop first.
- 2026-07-18 cleanup: root `/tmp` (not `$HOME/tmp`) had accumulated 9,450 `nix-shell.*` ephemeral TMPDIR dirs (4.6G, almost all empty) plus ~500 named agent/session scratch dirs (`codex-*`, `t3code-*`, `*-audit`, `*-validation-*`, installer `.dmg`s) totaling ~12G. Before bulk-deleting `/tmp`, cross-check `git worktree list` output for entries rooted in `/tmp` (a `railbird-mobile-rebase` worktree lived at `/tmp/railbird-mobile-rebase` in this run) and check `/proc/*/cwd` / `lsof +D /tmp` for live processes (found an active `rumno` service writing `rumno.pid`/`.out`/`.err`, and 730 small live `com.google.Chrome.*` sandbox dirs from running Chrome/Electron apps) — exclude those from the sweep. Some extracted scratch dirs (from `.asar` unpacking, tarball extraction) have read-only directory bits (`dr-xr-xr-x`, mtime epoch-0) that make plain `rm -rf` fail with `Permission denied`; `chmod -R u+rwX <dir>` before retrying `rm -rf` fixes it.
- 2026-07-20 acute unblock: when manual shard deletion is unavailable, `systemctl --user start cargo-sweep-rust-targets.service` is a sanctioned first move — one run swept project `target/` dirs and freed 43G (`/` 100% -> 95%) in under a minute, without touching the 2-day `~/.cargo/build` window.
- 2026-10-18 `jimi-hendnix` acute unblock (`/` 100%, 1001M free -> 85%, 134G free; **+133G**), entirely unprivileged because the agent shell had no sudo (setuid stripped, same as `railbird-sf`):
  - Unprivileged `nix-store --gc` goes through the daemon and still works without sudo: 6,977 paths, 21.4 GiB, in about a minute. It's the fastest first move when `--print-dead` is non-zero.
  - **The cargo-sweep timer can silently skip a huge stale target.** `keepbook/target` held 86.7G (`target/debug/deps` 60G, `incremental` 18G) with no file modified in 9 days, yet the 6-hourly `--time 2` sweep removed nothing and `rust_target_dirs.py list` reported age `0d`. The helper's age uses the target directory's own mtime, not recursive file freshness (verified in its source on 2026-10-22). Check `find <target> -type f -newermt '-2 days' | wc -l` for real write activity; with zero writes and no `/proc/*/fd` references, the guarded `delete --yes` was safe and reclaimed the full 86.7G.
  - A `/tmp/rmk-bughunt.*` dir mixed build subdirs with irreplaceable repro material (`README.md`, `reproduce.sh`, crate copies, `capacities*.toml`). List each scratch dir's top level and delete only the large build subdirs instead of the whole dir. The other `/tmp/rmk-judgment-*-build` and `moergo-rmk-*-cargo` dirs were pure Cargo output (`CACHEDIR.TAG`, `debug/`) and went entirely.
  - `bc` isn't on PATH, and zsh mangles multi-field `printf` loops. Run survey loops under `bash -c` with integer `du -m`.
  - `~/projects/paseo/.worktrees`: these may be Paseo-registered workspaces, so keep the worktrees and drop only their dependencies. Run `git -C <wt> clean -fdxq -- <each node_modules path>` (8–10 per worktree in the monorepo). With user approval, doing this in 13 clean worktrees whose last commit was 34+ days old freed 43G of measured `df` space against 44.8G apparent. Paseo uses npm, not pnpm, so nearly nothing is hard-link shared and the reclaim matches `du`. `assembled-voice` is detached on a commit no ref contains, so it's reflog-only.
- 2026-10-22 `jimi-hendnix` worktree sweep (`/` 14G free -> 73.7G; peaked at 4.6G free mid-assessment while a keepbook Cargo build ran, so `nix-store --gc` went first for +23.6 GiB):
  - Paseo's workspace registry is `~/.paseo/projects/workspaces.json`, and it lists only `~/.paseo/worktrees/<project-id>/<name>` paths, not `~/projects/paseo/.worktrees`. Treat `~/.paseo/worktrees/*` as Paseo-owned (drop `node_modules` only: 4 workspaces, 3.4G -> ~125M each). Ordinary `~/projects/*/.worktrees` are safe to `git worktree remove`.
  - Rank by unshared bytes (`find <wt> -xdev -type f -links 1 -printf '%b\n'`), not `du`. t3code pnpm worktrees showed 4.5G apparent but 0.4–1.5G unshared. npm/Gradle worktrees (paseo, eva) were ~85–100% unshared.
  - A clean `git status` hides gitignored files. Run `git status --porcelain --ignored=matching` and filter out build/dependency names to catch `.env`, local DBs, or IaC state (for example an `infra/relay/.alchemy/` dir) before removal. Here the hits were all generated.
  - Submodule worktrees (`t3code-assembly/t3code/.worktrees`, `glove80-config/.worktrees/rmk-*`) don't appear in the superproject's `git worktree list`; their `.git` file points into `.git/modules/.../worktrees`. Get the owning main worktree from the first line of `git -C <wt> worktree list --porcelain` and run `worktree remove --force` from there.
  - Directories inside a `.worktrees/` container that lack `.git` are not always junk. `rmk/.worktrees/{prompts,asm-tools}` held hand-written agent prompts and helper scripts; keep them unless the user says otherwise.
  - `find` in the agent's zsh is `bfs`, which rejects `-newermt '-2 days'` ("Invalid timestamp"). Use `command find ... -mmin -2880`.
  - Run the `nix-store --gc`/`nix-collect-garbage -d` follow-up anyway, but here it freed only 3.8 GiB, because worktree dev shells shared nearly everything with the main checkouts. `pnpm store prune` (pnpm 11 via `nix run nixpkgs#pnpm_11`, store `~/.local/share/pnpm/store/v11`) freed about 2.7G.
- 2026-10-20 `jimi-hendnix` zero-free-space failure mode inside Claude Code: with `/` at 100% (83M free), **every Bash tool call failed before running anything** (even `mkdir`), because the harness captures stdout under `/tmp/claude-1000/<project>/<session>/tasks/` and the ENOSPC write aborted the call. `run_in_background` and T3 `delegate_task` (returned `parent_not_active`) did not help either. Reads still worked, so a bare `df -h /tmp` eventually got through once a few MB freed up. The unblock was the unprivileged `nix-store --gc` (no sudo in the agent shell): 13,902 dead paths, 39.2 GiB, `/` 100% -> 95% (49G free) in under two minutes. `/tmp` itself was 12G and left untouched.
- 2026-07-19 cleanup: inactive `/tmp/rmk-*`, `/tmp/glove80-*`, and `/tmp/codex-asar.*` build/extraction directories accumulated about 85G in one day. Before deleting these explicit top-level patterns, scan `/proc/*/{cwd,root,exe,fd/*}` for references and check the candidates for nested `.git` entries; with neither present, removing them reduced `/tmp` from 63G to 4.2G and restored 85G of filesystem headroom.
- 2026-07-22 T3 Code review-worktree unblock: many detached `.worktrees/pr-*` checkouts each materialized about 2.7G of `node_modules` while repeated PR review cycles were running. After checking `/proc/*/cwd` and selecting only completed, inactive worktrees, `git -C <worktree> clean -fdx -- node_modules` on five explicit targets restored about 1.9G of physical space. Preserve source and foreign/active worktrees, and prefer relinking the repository's existing dependencies over creating another independent install.
- 2026-07-24 T3 Code stack cleanup: deleting all 174 `node_modules` directories under `/home/imalison/src/t3code` (including workspace-local link farms) removed about 30.7G of apparent data but reclaimed only 1.7G of filesystem space because the large pnpm trees shared content/hard links. Enumerate exact paths first, verify `/proc/*/{cwd,maps,fd/*}` has no `node_modules` users, and use `git -C <worktree> clean -fdx -- <relative-node_modules-path>` for each validated path. The Nix package/system rebuild remained reproducible without repository-local dependencies.
- 2026-07-29 abandoned-git-tempfile pattern (highest-yield find of that run): `~/projects/nixpkgs/.git/objects` was 40G against only 6.36 GiB of real packs. `git count-objects -vH` reported `garbage: 3288 / size-garbage: 33.05 GiB` — abandoned `.git/objects/pack/tmp_pack_*` files left behind by interrupted fetches/repacks over months. Always run `git count-objects -vH` on any repo whose `.git` dwarfs its worktree; git names the waste itself. Check `ps` for a live `git` fetch/gc and the newest `tmp_pack_*` mtime before clearing, since an in-flight fetch legitimately owns one. Some `tmp_pack_*` files are mode `-r--------`, so `rm` needs `-f` or a prior `chmod`. A scan of every other repo under `~/projects` found this pattern essentially unique to nixpkgs (t3code had a single 0.1G stray), so scan broadly but expect one offender. Validated removal: `find .git/objects/pack -maxdepth 1 -name 'tmp_pack_*' -delete` reclaimed **33.8 GiB** in seconds and left the repo intact (`garbage: 0`, all 9,581,748 objects still `in-pack`, `git rev-parse HEAD` and `git status` fine). This is far cheaper than `git gc`, which would repack 9.5M objects to remove data git already classifies as garbage — prefer the targeted delete.
- 2026-07-29 counterexample worth remembering: a large `.git` is not automatically waste. `~/projects/railbird/.git` is 6.7G but reports `garbage: 0` with 6.42 GiB of legitimate packs across only 54,745 objects — i.e. large binary blobs committed to history, nothing to reclaim. Run `git count-objects -vH` to tell the two cases apart instead of assuming; the `in-pack` vs `size-pack` ratio is the tell (tiny object count + huge pack = real blobs, not garbage).
- 2026-07-29 `/tmp` caveat that overrides the "ephemeral scratch" assumption: descriptively-named `/tmp` dirs can be full git checkouts holding the only copy of real work. `t3-integ`, `t3-integ2`, and `t3-4506-compat` each contained a nested `.git` with **staged and untracked source changes and no remote at all** (`git remote get-url origin` empty), so deletion would have been unrecoverable. Always run `find <dir> -maxdepth 3 -name .git` on each `/tmp` candidate and then `git status --porcelain` plus `git remote get-url origin` on every hit — the registered-worktree scan (`git worktree list --porcelain | grep ^worktree /tmp`) does NOT catch these, because standalone clones are not worktrees of anything.
- On `ryzen-shine`, `/tmp` also held a 31 GiB Marquee VM disk beside its
  keys and about 21 GiB of reproducible Cargo outputs inside Dominion Arena
  smoke-test directories. Inspect for VM and test state before clearing a
  scratch directory. Cargo outputs can be identified by `CACHEDIR.TAG` and
  the build or artifact lock in each profile directory.
- 2026-07-29 validated safe `/tmp` subset on this machine: `metro-cache`, `node-compile-cache`, a stray `tmp.*/app-release.apk`, and 4078 `nix-shell.*` dirs (no `.git` in any) together reclaimed 1.5 GiB. The `nix-shell.*` dirs are individually tiny but a handful reach ~100M each.
- 2026-07-29 hard-link accounting reminder: `safe_ncdu top` reported railbird-mobile at 49.3 GiB and t3code at 38.4 GiB where `du -x` said 27G and 15G. The gap is pnpm/node_modules hard links. Trust `du -x` (or measured `df` deltas) for *reclaimable* space and treat ncdu's apparent sizes as an upper bound only.
- 2026-07-29 agent-worktree accumulation recheck: `.worktrees` dominated every large JS/Python repo — railbird-mobile 22G/5, t3code 14G/41, org-agenda-api 5.8G/1, railbird 2.3G/26. Also on this machine: `railbird/.venv` 7.1G, `railbird/.git` 6.7G, `influence-sensitivity/.lake` 6.9G + `.elan` 2.6G (Lean toolchain/build, regenerable). Preserve `subtr-actor-mechanics/ml` (9.3G) and `data` (1.2G) — those are ML datasets/checkpoints, not build output.
- 2026-07-29 worktrees live OUTSIDE the repo more often than expected, and `du` on the repo will not find them. Always cross-check `git worktree list --porcelain` against on-disk `.worktrees/`, because the registry is the only thing that reveals external checkouts. Found this run: 8 registered t3code worktrees under `~/.t3/worktrees/t3code/` (5.4G, the T3 Code desktop app's own state dir, 11 dirs on disk so 3 orphans), and two registered railbird worktrees at sibling paths `~/projects/railbird-agents-architecture` and `~/projects/railbird-alert-tuning`. Assign these to the agent that already owns the parent repo — never a second writer, or the two race on `.git/worktrees` metadata.
- 2026-07-29 `railbird/.claude` is a symlink to `.agents`, so `.claude/worktrees/` and `.agents/worktrees/` are the SAME directory (same inode). Check with `ls -ld` before reporting them as two separate cleanup targets or double-counting their size.
- 2026-07-29 detached-HEAD reachability: `git branch --contains -a` is NOT sufficient — it misses tags. Use `git for-each-ref --contains <commit>` as well. In t3code this distinguished `thread-picker-build` (reachable only via `refs/tags/t3code-thread-picker/*`, so safe to remove) from six worktrees whose commits no ref contained at all (reflog-only — correctly skipped).
- 2026-07-29 orphan verification without git: when an orphan's gitdir pointer targets a parent repo that no longer exists at all (here `~/dotfiles/dotfiles/emacs.d/straight/repos/org-agenda-api/.git`, a deleted straight.el package clone), `git status` cannot help. The validated technique is to content-hash every file in the orphan and check blob presence in a surviving object store: 54/54, 34/35, and 29/29 matched, with the only misses being generated artifacts (`.elc` bytecode whose `.el` source was present, and a gitignored `expo-env.d.ts`). For a nested submodule whose blobs correctly do NOT live in the superproject, trace `.gitmodules` to the canonical repo and verify the pinned gitlink commit exists and is reachable there. This is much stronger evidence than an mtime heuristic.
- 2026-07-29 `git worktree remove` can fail with `fatal: working trees containing submodules cannot be moved or removed` even on a completely clean worktree. `--force` is correct there — it is overriding a submodule-mechanics objection, not discarding uncommitted work. Do not read that particular `--force` as risky, but do confirm `git status --porcelain` was empty first, and verify branches still resolve afterward.
- 2026-07-29 measured yields, one agent per repo (df deltas are cross-contaminated when agents run concurrently — always have each report an attributable `du -sk` taken immediately BEFORE deleting): t3code 26 of 33 worktrees removed (7 skipped: 1 real diff, 6 reflog-only detached), railbird-mobile 5 of 5, railbird 22 of 24 (2 skipped for genuine uncommitted source work), org-agenda-api 4 of 4 (5.73 GiB attributable, of which 100% was `mova/node_modules` 3.9G + `mova/android` 1.9G). Expect roughly 1 in 8 worktrees to hold real unpushed work — the skip rate is not zero, so never bulk-remove without the per-worktree status check.
- 2026-07-29 `~/.t3` (T3 Code desktop app) is 9.0G: `worktrees/` 5.4G and `userdata/logs/` 2.8G, of which `logs/provider/` is 2.6G across 332 per-session `<uuid>.log` files. Only ~45 files (377M) were older than 7 days. The app rotates `desktop.trace.ndjson.N` / `server.trace.ndjson.N` / `server-child.log.N` at 10M each. Check `ps` for a running T3 Code node process and scan `/proc/*/fd/*` before touching any of it; leave `userdata/secrets`, `attachments`, and `chats` alone entirely.

- 2026-09-10 `railbird-sf` privileged easy-wins cleanup (`/` 89% used, 98G free -> 84%, 146G free; **+48G measured**). `podman system df` reported 61.88 GB reclaimable across 15 images while two containers were active; `sudo -n podman system prune -a -f` removed three unused images and actually reclaimed 31.52 GB, leaving both `kokoro` and `org-agenda-api` running. It still reported 30.36 GB reclaimable afterward, so do not promise the headline estimate or force-delete the remainder. `nix-store --gc --print-dead` found 2,690 paths / 10.77 GiB logical NAR size; `sudo -n nix-collect-garbage -d` removed two old system generations and 2,784 paths, reported 13.8 GiB freed, and produced a roughly 19.0 GB `df` delta. Active K3s/Rancher state was 151.1 GiB and intentionally untouched.
- 2026-10-12 `railbird-sf` CI-failure triage (`/` 94%, 60G free -> 90%, 93G free; **+33G**). Railbird Mobile Android Build/Tests jobs failed intermittently: one with `java.io.IOException: No space left on device` in Gradle/CMake, others with logs silently stopping mid-Gradle (both concurrent jobs froze at the same second) and the step failing ~15 min later. The tell in the job logs is repeated `running auto-GC to free ~110-117G bytes` (nix `min-free` firing) that never recovers. Only 6G was dead: 445G of valid store vs a 305G runtime closure — the gap is build-time closures retained by `keep-outputs`/`keep-derivations` under ~70G-each system generations. `/var/lib/kubelet` (183G) double-counts the k3s local-path PVCs bind-mounted from `/var/lib/rancher/k3s/storage` (~148G real rocket-sense data). `podman system prune -a -f` reported 36G reclaimable but freed only 5.95G; `nix-collect-garbage -d` (dropping 8 system generations from the previous 3 days) freed 23.9 GiB. With no running job (only idle Gradle daemons under `gitea-runner`), both ran safely alongside CI.
- 2026-10-22 `railbird-sf` (`/` 96%, 40G free -> 89%, ~100G free; **+60G**). `nixos-upgrade.service` and several CI `nix develop` workers were each looping `running auto-GC to free ~118G` and freeing almost nothing, because 24 system generations from five days pinned everything. Deleting the generations was the unblock: `nix-collect-garbage -d` dropped them instantly, then queued on `waiting for the big garbage collector lock...`. Whichever auto-GC took the lock next did the deletion; the final `-d` run reported only 868.7 MiB, so read the reclaim from `df`, not from its summary. Find the lock holder with `sudo lsof /nix/var/nix/gc.lock` (the `W` lock), and map daemon workers to clients through the `nix-daemon <client-pid>` argv. Do not run your own `nix-store --gc --print-dead` while auto-GC is waiting: it takes the lock and stalls everyone. `podman system prune -a` reclaimed 0B because every "reclaimable" image was a tag of an in-use image. `just switch` stops `nixos-upgrade.service` only when it starts; the hourly timer can start a competing upgrade mid-build (see 2026-11-01).
- 2026-11-01 `railbird-sf` switch unblock (`/` 100%, 4.6G free -> 90%, 93G free before the switch; 41G free after it). A `just switch` across a ten-day nixpkgs bump failed four ways:
  - `error: reference '<x>' of path '<y>' is not a valid path`, naming a different package each time (`hyprtoolkit`/`aquamarine`, then `parser-combinators`/`-doc`), right after `running auto-GC to free ~120G` in the log. This is `min-free` auto-GC deleting paths the build had just substituted, not a broken binary cache. `just switch --option min-free 0` disables it for that build, since root's `nixos-rebuild` uses the local store directly.
  - The hourly `system.autoUpgrade` timer started a second `nixos-upgrade` build of the same system mid-switch, and its daemon auto-GC fought the first. Run `sudo systemctl stop nixos-upgrade.timer nixos-upgrade.service` for the duration; activation re-enables the timer.
  - With both fixed, the new closure still filled the 44G that was free (`No space left on device` in `tor-browser`). The 22 system generations were all the same nixpkgs revision from hourly upgrades. Deleting 596–614 with `nix-env --profile /nix/var/nix/profiles/system --delete-generations`, keeping the newest three, then `nix-store --gc` freed 31.9 GiB. After that the switch succeeded.
  - After each failed attempt, `nix-store --gc` reclaims what that attempt downloaded (41.9 GiB once), so free space bounces between runs. `podman system df` claimed 51 GB reclaimable, but all six `org-agenda-api` tags were one in-use 3 GB image.
  - `pkill -f <pattern>` over SSH matches the remote shell's own argv and kills the command running it. Use `pgrep` and then kill by PID.
- 2026-12-04 `railbird-sf` (`/` 96%, 42G free -> 87%, 119G free; **+77G**). Auto-GC (`min-free` 50G) had looped for 80+ minutes freeing nothing; the `W` holder on `gc.lock` was a daemon worker whose client had already exited. 38 system generations from eight days of hourly upgrades pinned everything. `nix-env -p /nix/var/nix/profiles/system --delete-generations +5` was the unblock: the next auto-GC deleted the closures within minutes, with no manual GC run. My own `nix-store --gc --print-dead` hung behind the lock again, so skip it here. `podman image prune -a -f` freed 0B, and `podman rmi` of eight stale `org-agenda-api` tags only untagged them, yet `/var/lib/containers` held 56-61G for two images totalling about 7G: `overlay-layers/layers.json` listed 684 layers against 114 referenced by images. `podman system check` (read-only, about 10 minutes) reported them plus "layer content modified" damage. `podman system check --repair` (no `--force`, so in-use images survive) removes unreferenced layers older than 24h but runs for well over 10 minutes, so launch it under `systemd-run` rather than a foreground SSH call. The gitea-runner Gradle `caches/9.3.1/transforms` (23G) had every entry read within seven days, so it was left alone. The rocket-sense postgres PVC is 113G of live `base/` data against a 10Gi claim (local-path does not enforce capacity).
- 2026-10-23 `railbird-sf` follow-up (`/` 95%, 51G free -> 88%, 105G free; **+54G**). Rust caches were only about 1.5G thanks to the cargo-sweep timer; Nix roots were the lever. Rank them by **unique** closure size: run `sudo nix-store --gc --print-roots`, group roots by project, run `nix-store -qR` per group, count paths referenced by exactly one group, and sum `narSize` from a read-only `db.sqlite` open. Top wins: a leftover standalone home-manager profile at `~/.local/state/nix/profiles/home-manager-19-link` (16G unique; home-manager now runs through the NixOS module's `gcroots/current-home`, and `~/.nix-profile` points elsewhere), one T3 railbird worktree (9.6G unique), the stale taffybar `.direnv` in `/srv/dotfiles` (7.3G), and a `/tmp/t3media/*/android-sdk-result` link (4G). Removing nine clean, pushed worktrees plus these roots let a plain `nix-collect-garbage` free 47.8 GiB. Other users' homes (e.g. dean, 13G unique) were left alone.
- 2026-11-01 `jimi-hendnix` (`/` 97%, 34G free -> 73%, 241G free; **+207G**). Stale out-links did most of the work. Removing 25 `/tmp` result links older than a day (nixos-family ISOs, scrobble-scrubber, mova, `t3-keyboard-repro/sdk`), `~/dotfiles/nixos/result` (Feb 2026, from the superseded checkout), `/srv/sn770-migration/system`, and `/srv/dotfiles/nixos/result-rescue-family`, followed by `sudo -n nix-collect-garbage -d` dropping 54 system generations, deleted 84,713 paths and reported 132.3 GiB freed. Rank roots with a closure that follows `deriver` and `DerivationOutputs` edges, not plain `nix-store -qR` (see the assessment skill's heavy-hitters note). Every user's `~/.local/state/nix/profiles/home-manager-*-link` here is a single 2025-07-02 standalone-HM generation that differs from `gcroots/current-home`. `--delete-generations old` cannot remove a profile's only generation, so retiring these (about 13 GiB unique) needs an explicit decision. A `sudo -u <user>` fails for removed accounts (`mike`), so run `nix-env --profile <path> --delete-generations old` as root. Also cleared were systemd coredumps (4G, 15k from a crash-looping `nvidia-smi`), `~/.cache/drkonqi/crashes` (11G), `~/.gradle/caches` (20G), and a re-fetchable vendored Lean/Mathlib clone (`.lake` 8.4G). `pnpm store prune` freed only about 1.8G, because ncdu's 13G figure double-counts hard links.
- 2026-11-03 `jimi-hendnix` (`/` 81%, 177G free -> 68%, 291G free; **+114 GiB**, no pressure, user-approved cleanup). Measured `df` deltas:
  - Moving `/home/kat/Downloads` to the existing copy on `/mnt/intel-root`: +33 GiB. First verify `sudo rsync -rlnci --delete <src>/ <dst>/` prints nothing, and that `du -sb` and the entry counts match. Then empty the source with `find -mindepth 1 -delete`, keeping the directory, and leave a symlink to the archive.
  - Stale `result*` links: +30.4 GiB on the following `nix-store --gc`. Remove only paths that pass `[ -L ]`. `--print-roots` quotes its paths, so strip the `"` before filtering.
  - Six Rust targets: +15 GiB. `gocryptfs-tray/target` also holds a Go module cache with read-only directories, which makes the guarded delete fail with `PermissionError`. Run `chmod -R u+w <target>` and retry.
  - `go clean -cache`, `yarn cache clean` and `npm cache clean --force`: about +9 GiB.
  - Orphaned `/var/lib/invokeai` and `/var/lib/rancher`: +9.5 GiB.
  - `pnpm store prune`: +3.5 GiB.
  - `journalctl --vacuum-size=1G`: about +3 GiB.
  - Initial dead-path GC: +5.8 GiB.
  - Deleting `node_modules` from a pnpm-installed source export in `/tmp` freed about 0.1 GiB of 3 GiB apparent, because pnpm hard-links into its store.
  - Yarn Berry's global `cache` was left alone, because Plug'n'Play projects read its zips directly.
- 2026-11-03 `strixi-minaj` project dependency sweep (`/` 18G free -> 51G; **+34.7G measured**). Every candidate under `~/projects` (then still `~/Projects` here) and `~/.t3/worktrees` had zero writes in 7 days and no `/proc` cwd/fd/maps refs. Deleting 699 explicit `node_modules`, Android `build`/`.gradle`, and Cargo-backed `target` dirs matched the unshared-byte estimate (~26G), plus hard-linked pnpm data. Python `.venv`s (~15.7G) were left at the user's request. Before deleting, run `git ls-files -- <dir>` for each candidate: `rust/src/tools/rustfmt/tests/**/target` and two `rbnm/**/android/{build,.gradle}` dirs are tracked source. `~/projects/rbnm` is a git repo of a committed node tree whose package dirs are read-only (`dr-xr-xr-x`). Its nested `node_modules` contents delete, but the empty stubs stay unless you `chmod u+w` the parent.
- 2026-11-03: a dir under `/nix/var/nix/gcroots/` created by an earlier agent (`agent-partial-build`, 14,772 roots protecting a failing switch's closure) pinned 65 GiB unique for two months. If you create GC roots to protect a build, delete them in the same session once the build lands.
- 2026-11-03 `strixi-minaj` store cleanup (`/` 64.7G free -> 384.5G; **+320G**). The cleanup removed `agent-partial-build`, the stale standalone `~/.local/state/nix/profiles/home-manager{,-26-link}`, 57 `result*` links, and 38 `.direnv` dirs, each with nothing inside touched in 90 days. One unprivileged `nix-store --gc` then deleted 106,187 paths and reported 300.8 GiB freed. The DB attribution (references + `deriver` + `DerivationOutputs`) predicted 302.5 GiB, so trust that method for reclaim estimates. Keep `git ls-files --error-unmatch` on result links: `scrobble-scrubber/app/result` is tracked. Delete a whole `.direnv` dir rather than individual `flake-profile-*` links, so nix-direnv cannot reuse a cached `.rc` that points at deleted paths. `nixos/nix-gcroot-sweep.nix` now runs that 90-day policy as a daily user timer.
- 2026-11-03: `strixi-minaj` had never run `migrate-projects-dir`, so its projects lived in `~/Projects`. The cargo-sweep timer only scans `$HOME/projects`, so it had silently skipped this host. If a host's Rust `target/` dirs pile up, check `ls -ld ~/projects ~/Projects` first. After running the script, repair worktree links with `git --git-dir=<common-dir> worktree repair <new-path>`. Carry direnv approvals over only when `sha256(<old path>\n<current .envrc contents>)` exists under `~/.local/share/direnv/allow/`.
- 2026-10-26 `strixi-minaj` (`/` 100%, 0 free -> 94%, 60G free; **+57.8 GiB**). A `just switch` 95 commits behind failed building qemu with `No space left on device`; the running system dated from 2026-09-23, so the nightly `nixos-upgrade` had likely been failing on the full disk. An unprivileged `nix-store --gc` (no generations touched) deleted 28,137 dead paths in a few minutes and was enough to retry the switch.
- 2026-09-05 `railbird-sf` unprivileged cleanup (`/` 95% used, 45G free -> 90%, 91G free; **+46G**). This host is a shared multi-user box and the agent shell has **no sudo** (`sudo must be owned by uid 0 and have the setuid bit set` — setuid is stripped in the agent's namespace), so the entire run was unprivileged. Establish that constraint first; it removes most of this skill's usual levers.
  - **Accounting gap to expect:** `df` said 812G used but readable dirs summed to ~526G. The missing ~286G is in other users' `0700` homes (`dean`, `wgester`, `kat`, `alex`, `ben`, `mike`, `railbird`, ...), which `du` silently reports as `4.0K` each. `ls -la /home` reveals them; `du` alone makes the box look far emptier than it is. Root-only `/var/lib/private`, `/root`, `/opt` behave the same way.
  - `du -xh --max-depth=1 /` produced **completely empty output** (all children unreadable). A per-directory `for d in nix var srv tmp ...; do du -xsh "/$d"; done` loop worked and is the right probe on a locked-down host.
  - **`nix-store --gc --print-dead` returned 0 with zero `{temp:...}` roots** — a genuinely fully-rooted 401G store (`keep-outputs`/`keep-derivations` both true, 14 root-owned system generations, 4662 roots of which most are `/proc/<pid>` live-process roots). Unlike the 2026-08-14 case, this zero was real, not a temp-root artifact. Check the roots breakdown before concluding either way.
  - Ranked yields for the unprivileged home (99G):
    1. **pnpm store `~/.local/share/pnpm/store/v11`, 13G -> 3.2G.** Best single win. `pnpm` was not on PATH; `PNPM_HOME=~/.local/share/pnpm nix run nixpkgs#pnpm -- store prune` removed 16360 files / 444 packages (5.67 GB) and also pruned stale project-registry entries pointing at already-deleted worktrees.
    2. **`uv cache clean`, 11.4 GiB.** Critically, `uv cache prune` first removed only **85 MiB** — prune is near-useless here because uv counts `archive-v0` entries reachable from venvs as live. Predict the real reclaim by measuring unshared bytes: `find ~/.cache/uv/archive-v0 -type f -links 1 -printf '%s\n' | awk '{s+=$1} END {print s/1073741824}'` (4.57 GiB unique vs 6.51 GiB hardlinked into venvs). Safe to run against a live `uv run --no-sync` uvicorn service — venvs hardlink, so they keep working; only future syncs re-download.
    3. **Duplicate project checkouts.** `~/railbird` (active, `.venv` touched Jul 26, backs the running API) vs `~/projects/railbird` (`.venv` 7.0G, stale since 2026-07-02). Compare `.venv` mtimes to pick the dead one; check `/proc/*/maps` for the exact path before deleting.
    4. **`~/.yarn/berry` 6.4G** (`cache` 3.1G + `store` 3.3G), 4.52 GiB unshared. No berry project handy, so direct removal of `cache`/`store`/`index` was correct.
    5. **`~/.android/avd/<name>.avd` 5.9G** — a full emulator image sitting on a headless server, untouched for 6 weeks.
    6. **`~/.codex/archived_sessions`: 1111 of 1165 entries were >60 days old; 2.2G -> 59M** via `find ... -mtime +60 -exec rm -rf {} +`. Confirm the retention window with the user; these are agent transcripts, not cache.
    7. Stale `rustup` toolchains 3.7G (`1.96.1`, `1.97.0`, `nightly-2026-06-22`). Verify nothing pins them first: `find ~/projects ~/code ~/railbird -maxdepth 3 -name 'rust-toolchain*'` found none, so `rustup toolchain uninstall` was safe.
  - **Rust `target/` dirs were already clean** (`rust_target_dirs.py list --min-size 200M` found nothing, `~/.cargo/build` only 1.0G) because `cargo-sweep-rust-targets.timer` runs every 6h. Do not budget time for Rust artifacts on this host.
  - **The git `tmp_pack_*` garbage pattern did not reproduce here.** A 10-repo `git count-objects -vH` sweep found only 53.62 MiB of garbage (in `projects/t3code`); nixpkgs was clean. That pattern appears specific to the workstation's nixpkgs checkout — still cheap to check, but do not expect it.
  - **Worktree sweep freed far less Nix space than on other hosts.** Removing 12 verified-clean worktrees (~3.5G of checkouts) flipped `--print-dead` from 0 to 1977 paths, but `nix-collect-garbage` then freed only **964 MiB** — the released `.direnv` roots pinned almost nothing unique. Still run the GC after a sweep, but do not promise a large second-order win.
  - Two `.codex/worktrees/{6bc5,f60f}/rocket-sense` were both detached at the **same** commit `a4802d2e`, contained by no ref — correctly skipped as reflog-only. Duplicate agent worktrees sharing one orphan commit is a normal Codex pattern; skipping both is right, and neither is "redundant with" the other.
  - Roughly half the worktrees (14 of 26) had real uncommitted work — a much higher dirty rate than the ~1-in-8 seen on 2026-07-29. Never bulk-remove on this host.
  - Left for an interactive root session: 14 system generations, `/var/log` 4.8G, `/var/lib/rancher` 2.1G, `/var/lib/private`, other users' ~286G, and any podman/k3s image pruning.

- 2026-11-04 `ryzen-shine` (`/` 82%, 332G free -> 57%, 796G free; **+464G**). Worktree removal and 12 stale Rust targets gave about 96G. Then removing 43 `/tmp` and repo result links, the standalone `home-manager-3-link`, one 105-day-old T3 `.direnv`, and 71 of 77 system generations (kept the booted one plus the newest five) let one `sudo -n nix-store --gc` delete 89,839 paths and free 295.4 GiB. The store went from 637 to 343 GiB logical.
  - **`~/Projects` → `~/projects` rename breakage.** Worktree `.git` files, `.git/worktrees/*/gitdir` back-links, and `t3code-assembly/.git/modules/t3code/objects/info/alternates` still named `/home/imalison/Projects/...`. Plain `git -C <wt>` fails, so worktrees look orphaned. The broken alternate also hides objects, so `for-each-ref --contains` and `update-ref` reported real, tag-reachable commits as missing. Fix the alternate path first (backup kept as `alternates.bak-20261104`). Then, per worktree, run `git -C <main> worktree repair <wt>` before `git worktree remove --force <wt>`. **Never run `git worktree prune` in these repos**: every stale-path worktree counts as prunable, so prune would drop all their registrations.
  - In fork-assembler stacks, `<assembly>/.worktrees/source` is the source clone and `.worktrees/build` is the build worktree. Keep both. The `refresh-*` worktrees under `.worktrees/` and `.worktrees/source/.worktrees/` were safe once their HEADs were reachable; detached refresh HEADs were usually in `android-assembly-*`/`t3code-assembled/*` tags.
  - zsh does not word-split `$var`, so `nix-env --delete-generations $del` got one argument and failed with `invalid generation number '1186 1187 ...'`. Run it under `bash -c`.
- 2026-11-17 `ryzen-shine` "where did it go" triage (684G free on 11-14 -> 20G free). Three causes, all from agent fan-out:
  - `~/.cargo/build`: 310G in 60 shards, nearly all created 11-14 to 11-16 and idle 27–48h, so the two-day timer hadn't reached them yet. About 170G was dominion-arena/dominion-engine (one shard alone was 70G, with debug + release + wasm32 + wasm-release). About 120G was glove80-config/moergo-rmk worktrees, each `.worktrees/<topic>` checkout getting several `thumbv7em` + host shards. Attribute rmk shards with `grep -rhoa -m1 '/home/imalison/[^ :]*' <shard>/*/deps/*.d`, and dominion shards by `.fingerprint` crate names.
  - System generations: 58 `just switch` runs in four days (count `switching to system configuration` in the journal). Someone's `sudo nix-collect-garbage -d` freed about 244G mid-investigation, leaving one generation. On a host that repins often, expect generations to be the largest Nix lever.
  - `t3code-assembly/t3code/.worktrees`: 51 worktrees, 135G unshared (`-links 1`), 45 of them created 11-12 to 11-16.
  - Files modified in the last 24h that still existed totaled only about 40G. The biggest were the active dominion shard (21G) and `~/Backups/agent-threads` (13G). Most of the agent-threads figure is not growth: `nixos/agent-threads/backup.sh` rewrites each host's uncompressed `databases/latest/*.sqlite` every night, then writes a daily zstd snapshot (~2.5G/day for the whole fleet) and keeps 14 (`AGENT_THREAD_BACKUP_KEEP`). The 52G total stays roughly flat once 14 snapshots exist, so a "modified in 24h" scan overstates growth for any rewrite-in-place backup. Most of the daily growth came from short-lived Nix build outputs.
- 2026-11-25 `ryzen-shine` (`/` 97%, 58G free -> 91%, 180G free; **+122G**). The user suspected Rust, but `~/.cargo/build` (119G, ~22 shards) had every shard written within 100 minutes by running dominion/glove80 agents, so nothing there was safe to take. The win was the same `t3code-assembly/t3code/.worktrees` set from 11-17: 51 worktrees, 148G, all idle 9+ days, 31 of them holding ~3.5G each of **unshared** (`-links 1`) `node_modules`. The assembly's guide says to preserve T3 Code worktrees, so only their ignored deps went: per clean, idle worktree with no `/proc` cwd/fd refs, `git clean -fdxq -- <every node_modules path>` (44 per worktree). That cleaned 46 worktrees and took the tree from 148G to 28G; `git clean` cannot touch tracked files, so the checkouts stay usable. `pnpm_11 store prune` freed another 8G (27G -> 19G). Check this tree first on this host; it regrows whenever the refresh skill reinstalls deps across topics. Other notes: the day's `safe_ncdu` root snapshot was over 128 MiB compressed, so `safe_ncdu top` refused it; plain `du -xm --max-depth=1` per top-level dir took ~15 minutes under build load. `~/Downloads` held a 213G personal download made the day before, and that, not builds, was most of the recent drop.
- 2026-11-26 `ryzen-shine` follow-up (`/` 106G free -> 407G; **+300G**). Overnight agent builds had grown `~/.cargo/build` from 119G to 219G (dominion shards 11–44G each; debug + release + wasm). By morning, every shard had gone 8.5–17h without a write, so a 12-hour cutoff, rechecked per shard just before `rm`, removed 26 shards (214G) and kept two. A shard that looks busy in the evening is often idle by morning, so recheck before giving up on Rust. Then `.direnv` for 19 idle (14d+) agent worktrees (railbird-vision, railbird, dominion-engine T3) plus `rbw/result*` fed a `nix-store --gc` that freed 47.7 GiB. Dropping `node_modules` from repos idle 14+ days (paseo, paseo-assembly, mova, t3code ios-refresh worktrees, one Paseo workspace) freed about 30G. Small extras: `npm cache clean` (5.4G), `go clean -cache`, journal vacuum to 1G (3G). The removal safety check rejects `rmdir */` after a `cd`; use absolute paths in `rm`. Several `.worktrees/*` under rocket-sense, subtr-actor, railbird and glove80-config are orphans whose gitfile still points into `~/Projects`; `git` refuses them, so they were skipped.

- 2026-12-02 `jimi-hendnix` auto-GC pile-up (`/` 97%, 28G free). Every Nix store write had been blocked since 01:14: `nix-store --gc --print-dead` and even `nix run nixpkgs#pnpm_11` printed `waiting for the big garbage collector lock...`. Free space was below `min-free` (50G), so each daemon worker that added a path started its own auto-GC. About 1,530 workers queued on `gc.lock`, and the holder spent about 9 hours in SQLite liveness queries (`strace` showed only `pread64` on `db.sqlite` and shm `fcntl`) with the store path count unchanged. Killing it just passed the lock to the next queued auto-GC.
  - **Detect it.** `/proc/locks` lists the holder and the queued waiters for `gc.lock`'s inode. Read it with `sudo cat /proc/locks | grep <dev>:<inode>`, because piped greps on the 8k-line file gave false zeros. `lsof` shows no lock flags. Stuck workers are `nix-daemon <client-pid>` processes whose client is gone, all aged since the trigger time.
  - **Unblock it.** `nix-daemon.service` has `KillMode=process`, so restarting it leaves the workers in place. Workers blocked in `flock` ignore SIGTERM. SIGKILL every worker holding or waiting on `gc.lock` that is older than 30 minutes, then kill any fresh auto-GC holder, and start one explicit `nix-store --gc` so it wins the lock. Before you do that, free enough space outside Nix to get above `min-free`, or new workers keep firing auto-GC. With the explicit GC holding the lock, deletion began within seconds. It took about 25 minutes and freed only 3.1 GiB (2,855 paths). Most of the store was live, with just four system generations. Deleting stale `/tmp` scratch (+15.7G) did more, and the two together took `/` from 28G to 51G free. A root `nix-channel --update` from the hourly upgrade was also queued on `gc.lock`, and it took the lock next.
  - Same day, home data was moved to `tank` (`/` 51G -> 257G free) as datasets with legacy mounts at the original paths, declared with the `tankFs` helper in `machines/jimi-hendnix.nix`. Regenerable caches went under `tank/cache` (sync=disabled), other data under `tank/data`, and repos and T3 worktree dirs under `tank/work`. Each directory went through the same steps:
    1. Check `/proc` cwd, fd and maps for references.
    2. `rsync -aHx` into the stage-mounted dataset.
    3. If anything changed during the copy, resync. Then verify with an `rsync -n --delete -i` dry run.
    4. `mv` the original to `<path>.pre-zfs`, mount the dataset at the path, and delete the original right away. Root stays above `min-free` throughout.
  - About 22 minutes moved 230G of `du`, which became 115G on tank. Repos compressed 1.9–2.8x.
  - Only add a `fileSystems` entry after its mount is live. If another session's `just switch` mounts a dataset over a directory that hasn't been copied yet, the data underneath is hidden.
  - A FUSE mount nested inside a directory blocks root, which can't stat it. `~/.cache/victory-runtime/remote` was an sshfs mount and failed the copy. `fusermount3 -u` returns EPERM from the agent shell, so use `sudo umount`, then rerun the original `sshfs` command afterward.
  - Skip any directory with live references, and come back once its agent is idle. Leave `~/.cache/uv` and the pnpm store on `/`, because they hard-link into venvs and `node_modules` there.
- 2026-11-25 `jimi-hendnix` (`/` 99%, 14G free -> 76%, 222G free; **+208G**). Deleting the ZFS-migration rollback copies (`/var/lib/rocket-sense/*.ext4-old`, `/home/kat/Downloads.ext4-old`) freed 146G in 12 seconds. First confirm that `podman inspect` mounts point at the live paths, and that `rsync -rlnci <old>/ <live>/` lists no `>f` lines; on a live dataset, `--delete` lines only show files added since the migration. A 2.2G dead-path GC ran first. Stale scratch and caches freed 26G; `~/.cache/railbird-vision/work` held `dr-x------` dirs that needed `chmod -R u+w`. Dropping 47 of 49 system generations (kept current + booted) and 34 result/`.direnv` roots ≥14 days old with no live cwd, then `sudo nix-store --gc` (took >10 min), freed 33G against the 43.6G estimate. The estimate also included `other:` roots that were left alone: standalone `home-manager-53-link` (511d), root's `home-manager-13-link` (1055d), and the eva/pseva SDK links.
- 2026-12-09 `jimi-hendnix` (`/` 100%, 5.6G free -> 87%, 122G free; **+116G**). Measured `df` deltas:
  - **The GC lock holder was the hourly `nixos-upgrade` build.** It was root's `nix build ... --refresh`, which uses the local store directly, so its auto-GC ran in-process and held `gc.lock` for 49+ minutes with almost nothing freed. `sudo systemctl stop nixos-upgrade.service` released the lock, but the timer restarted the service within seconds, so stop `nixos-upgrade.timer` as well. Start one explicit GC with `systemd-run --unit=disk-cleanup-gc nix-store --gc` so it wins the lock, and start the timer again once `/` is above `min-free`.
  - Rust `target/` dirs inside T3 Code worktrees (`~/.t3/worktrees/railbird-vision/*/target`, 86 dirs with no writes in 24h and no `/proc` refs): **+53G**, the biggest lever. `~/.t3/worktrees` is now listed in `references/rust-target-roots.txt`. The cargo-sweep timer does not cover it, and only some `~/.t3/worktrees/*` subdirs are on `tank`.
  - Week-idle Claude Code session dirs under `/tmp/claude-1000/<project>/<session>` (9,925 dirs, skipping the current session and any `/proc` cwd/fd refs): **+16G**. List candidates into a file and `xargs rm -rf` absolute paths. The removal safety check rejects `cd` plus a relative glob or `rmdir */`.
  - Deleting system generations 824–860 (kept 861–864, which included booted and current), then the explicit GC: 26,094 paths, 18.5 GiB. Those 37 generations shared most of their closure.
  - `pnpm_11 store prune` plus clearing `~/.cache/go-build`: about +3G.
  - Left alone: `~/projects/dominion-zero/runs` (51G of training runs in a checkout with uncommitted work), `/tmp/parity-pairs2-air1` (6.4G), `~/.cache/subtr-actor/demo` (8.9G), `~/.cache/uv` (18G, hard-linked into venvs).
- 2026-12-13 `jimi-hendnix` (`/` 96%, 37G free -> 84%, 142G free, **+105G**; `tank` 338G -> 550G free, **+212G**):
  - **Shared old-channel system closure pinning:** Dropping 39 old system generations (`861–900`, keeping booted `878` + `901–903`) alone only unlocked 17.8 GiB because two Nov 30 staging/deploy symlinks (`~/dominion-arena-stage.DsrXi7Kv/system` and `/tmp/dominion-deploy-5a294f92.rJsfcI/system`) also pinned `26.11` system closures. Removing those links together with old generations, Nov 6 `/tmp/hypr-demo/roots/*`, `t3code-assembly/result`, Dec 2–3 `~/.cache/subtr-actor/*` links, and 26 idle `.direnv` dirs (including `taffybar/.direnv`, 11.8 GiB unique GHC 9.10.3) fed two `sudo nix-store --gc` passes that deleted 33,266 paths (63.3 GiB reported, ~+82G on `df`). Always use `ls -1d` when listing `system-*-link` symlinks so `ls` does not expand their target directories.
  - **Rust cleanup:** Removing all 18 idle `~/.cargo/build` shards (12–38h idle, no `/proc` refs) took `tank/cache/cargo-build` from 174G to 120K; guarded deletion of 58 idle Cargo `target/` dirs (≥6h idle, 51.8G total across `/` and `tank`) freed +6G on `/` and the rest on `tank`.
  - **Worktree `node_modules` & caches:** `t3code-assembly/t3code/.worktrees/*` contains tracked test-fixture `node_modules` under `.repos/alchemy-effect/.../test/fixtures/.../node_modules`, so check `git ls-files -- <relpath>` per `node_modules` directory rather than in one batch before calling `git clean -fdxq --`. Invoke an existing `/nix/store/*pnpm*11*/bin/pnpm` directly for `store prune` when `gc.lock` is busy. Also reclaimed: `journalctl --vacuum-size=1G` (+3G), `/var/log/nginx/access.log.1` (+1.4G), `npm cache clean --force`, `~/.local/share/yarn` (+4.4G), and two idle Nov 16 `railbird` worktree `.venv`s (`uv cache clean` was skipped because another `uv` process held `.lock`).
  - **ZFS migration follow-up (`/` 140G -> 204G free, 77%):** Migrated `~/projects/dominion-zero/runs` (65.5G logical of `.dzdata`/`.pt`/`.dat` training artifacts, zero `/proc` refs) to `tank/data/dominion-zero-runs` (`mountpoint=legacy`, declared via `tankFs` in `machines/jimi-hendnix.nix`). lz4 compressed it **3.24x** to 20.2G physical on `tank`.
- 2026-12-14 `jimi-hendnix` (`/` 99%, 14G free -> 72%, 250G free; **+236G measured**):
  - **Files hidden under ZFS mountpoints (+177G):** `du -x` across `/` plus Nix DB `narSize` left ~155–180G unaccounted for. A read-only bind mount of `/` (`sudo mount --bind -o ro / "$TMPMNT"`) revealed **177G** of Dec 6 Cargo `target/` directories masked behind the live ZFS mounts `tank/work/projects-dominion-arena` (`target/` 72G) and `tank/work/t3-worktrees-dominion-arena` (`generalize-view-determi-df1492fd62cc23f1/target` 58G, `t3-41b1c654-affadd461e0ec2ca/target` 47G), completely invisible to `du -x` and `safe_ncdu`. After verifying zero `/proc` refs and zero git-tracked files under `target/`, removing only those three verified Cargo `target/` directories via a temporary rw bind mount (leaving surrounding hidden source/git files untouched) reclaimed ~177G. Check for hidden files under legacy ZFS mountpoints whenever `df` used bytes greatly exceed `du -x` + `/nix/store`.
  - **Idle Cargo targets & standard caches:** Guarded deletion via `rust_target_dirs.py delete --yes` removed idle `keepbook/target` (39.2G) and `rmk/rmk/target` (4.0G). Also ran `/nix/store/*pnpm*11*/bin/pnpm store prune` (509 MB), `npm cache clean --force`, `sudo podman image prune -a -f`, and `sudo journalctl --vacuum-size=1G` (842 MB).
  - **Orphaned `gc.lock` daemon workers + explicit GC:** Four `nix-daemon <client-pid>` workers aged 32–40m whose client PIDs were dead held/queued on `gc.lock`. Once `/` was above `min-free` (50G), SIGKILLing those four dead-client workers freed `gc.lock`, and `sudo nix-store --gc` deleted 5,172 store paths (13.7 GiB reported; +32G `df` delta including unused `.links`).
  - **`/tmp/claude-1000` ephemeral pnpm stores (47.8G):** One idle session dir (`/tmp/claude-1000/-home-imalison-projects-t3code-assembly/cab5e619-.../scratchpad/`) held eight 5.5–6.2G `v11/` pnpm stores (~45.3G apparent, 15.7G unshared). When `/tmp` has 60k+ entries (`nix-shell*`, `nix-develop*`, `eva-managed-git*`), `du -xm --max-depth=1 /tmp` stalls; size `/tmp/claude-1000/*` directly and bucket the rest by prefix.
- 2026-12-15 `jimi-hendnix` (`/` 98%, 25G free -> 79%, 188G free; **+163G**):
  - **Rust `target/` dirs on `/`: 197G across 69 dirs**, mostly `~/.t3/worktrees/freefall/*/target` (3–16G each) from a live agent fan-out. Many targets had several `debug/examples/*.d` files touched at the same second, so measure freshness with `! -name '*.d' ! -name .rustc_info.json`. Then sort by `git status --porcelain`: dirty worktrees had been built 2–17 minutes earlier and were left alone. Clean worktrees had been idle 107–177 minutes. The guarded helper removed 8 clean freefall targets, plus `brass-token-era/{,.worktrees/simplify-play-entry/}target` (26h idle) and `railbird-vision/target`: 107.5G.
  - **Auto-GC pile-up again (see 2026-12-02).** 40+ `gc.lock` waiters, 38 of them `nix-daemon` workers whose clients had exited. The hourly `nixos-upgrade`'s `nix-channel --update` was queued as well. After freeing space above `min-free`, SIGKILLing only the dead-client workers let the upgrade's in-process auto-GC take the lock, and it actually deleted paths. My queued explicit GC then found only 3 paths. Don't run `nix-store --gc --print-dead` here: it just joins the queue. Run the kill loop under `bash`, because zsh's `set -- $a` does not split words.
  - The Dec 14 `/tmp/claude-1000/...t3code-assembly/cab5e619-.../scratchpad/*-store/v11` pnpm stores were still there, idle 40h with no `/proc` refs. Removing just the eight `v11` dirs, while keeping the session's logs and reports, plus the concurrent auto-GC moved `df` by +45G. The removal safety check needs `"${D:?}/${s:?}/v11"`-style paths in loops.
- 2026-12-20 `jimi-hendnix` (`/` 95%, 48G free -> 83%, 151G free from Rust alone; **+103G**):
  - The freefall fan-out happened again: `~/.t3/worktrees/freefall` held 107G. Its 19 `target/` dirs were in clean worktrees idle 3–5 days, with no `/proc` refs and no tracked files. The guarded helper removed all 19. Check this tree first on this host.
  - Free space sat just under `min-free` (50G), so 6 auto-GC workers queued on `gc.lock` and `nixos-upgrade` stalled. Another session SIGKILLed the dead-client workers before this one did. Re-read `/proc/locks` before killing anything. Root's `nix-channel --update` (from `nixos-upgrade`) then held the lock with an in-process auto-GC that was really deleting paths (`strace -c` showed `fchmodat2`/`getdents64`). It was left to finish, with an explicit `systemd-run ... nix-store --gc` queued behind it.
  - **`/nix/store/.links` hit the ext4 htree limit.** The directory file is 1 GiB, and the root filesystem lacks the `large_dir` feature. Each new dedup link fails with `cannot link ... No space left on device` whatever the free space: 12,188 times in `nixos-upgrade`'s journal that day. The failures are harmless, but they disable `auto-optimise-store` for new paths. The fix is `tune2fs -O large_dir <root dev>`, which still needs the user's go-ahead. Don't treat these messages as real disk exhaustion.
  - Dropped generations 932–987 (kept booted 989 and 988–992), and removed 25 `.direnv` dirs idle 18–21 days (23 `railbird-vision` T3 worktrees, `lastfm-edit`). The deliberate roots under `~/.local/state/{railbird,dominion}`, `eva/build`, `~/.cache/pseva` and `glove80-config/.../vendor` were left alone. The upgrade's auto-GC, which already held the lock, did most of the deletion, and the explicit GC after it took the store from about 133k to 130k paths. Over the roughly 40-minute GC, `/` went from 151G to 185G free (80%), even with concurrent builds writing. The explicit GC's `deleting unused links...` pass over the oversized `.links` directory ran for many minutes after its last path deletion.
- 2026-12-21 `strixi-minaj` (`/` 96%, 40G free -> 85%, 136G free; about 82G from this run, the rest from concurrent activity). `/run/wrappers/bin/sudo -n` works here. Measured wins:
  - Two `~/.cargo/build` shards idle 49h (17G `df`), then four idle Rust targets in `~/projects/{dominion-arena,freefall}` and their `~/.t3/worktrees` copies (10.4G).
  - Deleting 17 of 23 system generations (kept booted 1001 + newest five) and one `sudo nix-store --gc`: 4,333 paths, 22.0 GiB, about 10 minutes. `--print-dead` was 0 beforehand, so generations were the only Nix lever.
  - `uv cache clean`: 4.7 GiB, which matched the `-links 1` estimate (4.6 GiB of an 18G cache). `go clean -modcache` took `~/go/pkg` (5.9G). nixpkgs `tmp_pack_*` garbage was only 233M here.
  - Biggest consumer: `~/projects/dominion-zero/runs`, 185G across 85 run dirs, untouched since Dec 11 and not in git. The user approved deleting it the next day (no writes in 7 days, no `/proc` refs); `/` went from 129G to 310G free (66%). Next: `~/projects/railbird` (`.venv` 7.2G, `.git` 6.8G), `subtr-actor-mechanics` (10.7G, ML data), `~/google-drive` (12.8G).

### Step 5: `/nix/store` Deep Dive

When `/nix/store` is still large after GC, inspect root causes instead of deleting random paths.

Measure `/nix/var/nix/builds` separately. On `ryzen-shine`, 19.5 GiB of
Nix build sandboxes from interrupted builds were still present after two
store GC runs. Group `nix-<pid>-*` directories by PID, check recursive
write times, and check mount and process references (including cwd, root,
fd, and maps) before proposing any specific sandbox for removal.

On 2026-12-16, `jay-lenovo` went from 14 GiB free to over 118 GiB.
The approved cleanup removed 27 week-idle sandboxes (32.8 GiB allocated)
from two exited Nix processes and three idle Git-ignored Cargo targets
in `codex-src/codex-rs` and `rmk` (8.1 GiB). The 19 GiB centralized Cargo
shard had recent writes, and a running process referenced `freefall/target`.
Inspect `/proc/<pid>/mountinfo` for a process in each distinct mount
namespace. Host `findmnt` covers only its own namespace. Compare
`/run/booted-system` and `/run/current-system` with the profile links
before selecting generations for removal. A concurrent
`nix-collect-garbage -d` removed the booted generation's profile link
while its store path was still rooted by `/run/booted-system`. Use the
allocated sizes for the manual cleanup because the `df` gain includes
the concurrent collection.

2026-12-23 `jay-lenovo` (`/` 98%, 24G free -> 69%, 282G free). A
`nix-collect-garbage -d` from another session accounted for the first 87G.
The approved cleanup then freed about 171G:

- Rust, 71G: two `target/` dirs in clean, five-day-idle freefall T3
  worktrees (34G), 15 day-old `~/.cargo/build` shards, mostly rmk (35G),
  and `/tmp/moergo-rmk-go60-cargo` (2G). Shards written within 12 hours were
  kept.
- Nix roots: a standalone `home-manager-5-link`, root's
  `home-manager-4-link`, `/tmp/marquee-*`, a `/tmp/railbird-validation.*`
  image link, `taffybar/taffybar/.direnv` and
  `nixos/result-rescue-usb-image`. `nix_root_sizes.py` predicted 95 GiB for
  the set; most of it was shared between roots, so per-root unique sizes
  understate a combined removal.
- uv, npm, Go and Yarn Berry caches.

`proc_refs.py` ignores its own ancestors, but not a sibling subshell or
another command whose argv names the path. Resolve a `BUSY` PID before
acting on it.

Useful commands:

```bash
nix path-info -Sh /nix/store/* 2>/dev/null | sort -h | tail -n 50
nix-store --gc --print-roots
```

Avoid `du -sh /nix/store` as a first diagnostic; it can be very slow on large stores.

For repeated GHC/Rust toolchain copies:

```bash
nix path-info -Sh /nix/store/* 2>/dev/null | rg '(ghc|rustc|rust-std|cargo)'
nix-store --gc --print-roots | rg '(ghc|rust)'
```

Resolve why a path is retained:

```bash
/srv/dotfiles/dotfiles/lib/functions/find_store_path_gc_roots /nix/store/<store-path>
nix why-depends <consumer-store-path> <dependency-store-path>
```

Common retention pattern on this machine:

- Many `.direnv/flake-profile-*` symlinks under `~/projects` and worktrees keep `nix-shell-env`/`ghc-shell-*` roots alive.
- On the macOS host, `.direnv` symlinks on mounted external volumes still register roots for the internal `/nix/store`. A 2026-07-13 audit found seven direnv profiles across the active home and `/Volumes/Extreme SSD` retaining 17.3 GiB of store paths unique to direnv roots; clearing the external direnvs reclaims internal Nix space, not meaningful space on the external volume.
- 2026-07-13 macOS direnv cleanup: preserving only the main `~/railbird-mobile/.direnv` while removing six other profiles plus `scrobble-scrubber` result roots made 6,262 paths dead; `nix-collect-garbage -d` reported 8.3 GiB actually freed versus a 12.9 GiB preflight `narSize` estimate.
- Old taffybar constellation repos under `~/projects` can pin large Haskell closures through `.direnv` and `result` symlinks. Deleting `gtk-sni-tray`, `status-notifier-item`, `dbus-menu`, `dbus-hslogger`, and `gtk-strut` and then rerunning `nix-collect-garbage -d` reclaimed about 11G of store data in one validated run.
- `find_store_path_gc_roots` is especially useful for proving GHC retention: many large `ghc-9.10.3-with-packages` paths are unique per project, while the base `ghc-9.10.3` and docs paths are shared.
- NixOS system generations and a repo-root `nixos/result` symlink can pin multiple Android Studio and Android SDK versions. Check `/nix/var/nix/profiles/system-*-link`, `/run/current-system`, `/run/booted-system`, and `/srv/dotfiles/nixos/result` before assuming Android paths are pinned by project shells.
- `~/projects/railbird-mobile/.direnv/flake-profile-*` can pin large Android SDK system images. Removing stale direnv profiles there is a more targeted first step than deleting Android store paths directly.
- 2026-05-27 Railbird GHC audit: the Railbird backend flake did not explicitly reference Haskell, but its dev shell had derivation-time GHC edges through `inputs.secrets.devShells.${system}.default -> agenix -> shellcheck -> ShellCheck -> ghc` and through `shell-packages.nix`'s `rdma-core -> pandoc-cli -> ghc`. Railbird Mobile had similar non-app-code GHC edges through `inputs.secrets`/`agenix` and `nixGLIntel -> shellcheck`. The `railbird/gql` and `railbird-mobile/src/gql` shells did not show GHC edges in their derivation graphs, only Rust/Cargo build tooling from packages such as `just`.
- For a repeatable `/nix/store` `ncdu` snapshot without driving the TUI, use `safe_ncdu` rather than a one-off `/tmp` export, so the snapshot lands at the predictable `/srv/disk-space-assessments/latest-nix_store.json.zst` path instead of a location later sessions won't know to check:

```bash
safe_ncdu /nix/store
safe_ncdu top /srv/disk-space-assessments/latest-nix_store.json.zst 30
```

- `nix-store --gc --print-dead` plus the Nix SQLite database is a fast way to estimate immediate GC wins before deleting anything:

```bash
nix-store --gc --print-dead > /tmp/nix-dead-paths.txt
printf '%s\n' '.mode list' '.separator |' 'create temp table dead(path text);' \
  '.import /tmp/nix-dead-paths.txt dead' \
  'select count(*), sum(narSize) from ValidPaths join dead using(path);' \
  | nix shell nixpkgs#sqlite --command sqlite3 /nix/var/nix/db/db.sqlite
```

- Quantify before acting:

```bash
find ~/projects -type l -path '*/.direnv/flake-profile-*' | wc -l
find ~/projects -type d -name .direnv | wc -l
nix-store --gc --print-roots | rg '/\\.direnv/flake-profile-' | awk -F' -> ' '{print $1 \"|\" $2}' \
  | while IFS='|' read -r root target; do \
      nix-store -qR \"$target\" | rg '^/nix/store/.+-ghc-[0-9]'; \
    done | sort | uniq -c | sort -nr | head
```

- If counts are high and the projects are inactive, propose targeted `.direnv` cleanup for user confirmation.
- 2026-08-14 `jimi-hendnix` (multi-user railbird box) — single largest validated win in this skill's history: **251.8 GiB freed by one `nix-collect-garbage -d`**, moving `/` from 90% used (94G free) to 44% (499G free). Three cleanup classes fed that single GC, and none of them freed meaningful space until the GC ran:
  - **Dead nixtheplanet macOS VM, ~167 GiB.** Three plain symlinks (`/home/imalison/macos-ventura-base-image.qcow2`, `/home/kat/macos-ventura-base-image.qcow2`, `/var/lib/private/nixtheplanet-macos-ventura/macos-ventura-base-image.qcow2`) each pinned a ~40 GiB `mac_hdd_ng.qcow2`. Because this host sets `keep-derivations = true` and `keep-outputs = true`, they also transitively pinned four `InstallAssistant.iso`/`.pkg` build inputs (45 GiB) and `BaseSystem.img` (3 GiB). Those build inputs have **zero referrers** — `nix-store --query --referrers-closure` returns only the path itself — so only `nix-store --query --roots <path>` reveals the retention. Use `--query --roots`, not referrers, whenever a huge store path looks unrooted but is not in `--print-dead`. `services.macos-ventura.enable` was already `false` and the 19 GiB runtime disk was last touched 2024-11-01.
  - **13 stale `.direnv` dirs across six users' homes, ~56 GiB collectively direnv-only**, all 600–800 days old. On disk they were only 76–248 KiB each — the size is entirely what they pin. The four per-user `railbird` checkouts each had a ~14.8 GiB closure but ~3 MiB marginal-unique, so they only paid off removed together.
  - **`/var/lib/private/gitea-runner`, 32 GiB**, removed outright along with the service (see below).
- 2026-08-14 `nix-store --gc --print-dead` returned **zero** dead paths on the first run because a concurrent nix process held ~15k temp GC roots (`nix-store --gc --print-roots` was dominated by `{temp:NNNN}` entries). After that process died and its `temproots` file went stale, the same command found 345 dead paths. If `--print-dead` says zero on a store you have reason to believe is dirty, check the roots listing for `{temp:...}` domination and re-run.

### Removing a Service Entirely (not just its caches)

Validated 2026-08-14 on `jimi-hendnix` for gitea-runner. When the user wants a service gone rather than trimmed, disable it in Nix and rebuild *before* deleting state, so nothing recreates the directory:

1. Confirm no job is mid-flight: `systemctl status <unit>` should show the bare daemon with no child job processes, and `pgrep -a -u <service-user>` should list only the daemon.
2. Flip the flag in the host config (`nixos/machines/<host>.nix`) to `false` rather than deleting the line — this host already expresses `services.macos-ventura.enable = false` and `myModules.railbird-k3s.enable = false` the same way.
3. `just switch` from `/srv/dotfiles/nixos`. A successful run prints `removing user 'gitea-runner'`.
4. Only then `rm -rf` the state tree.
5. Note the server-side consequence: the runner's registration (`.runner` token) is destroyed, so the runner will show as offline in the Gitea instance and must be re-registered if ever reinstated.

#### `just switch` gotchas hit during that run

- If a switch's output was lost, read it with `just switch-log` and verify with `readlink /run/current-system` plus a `systemctl is-enabled` check rather than trusting log output alone.
- `/boot` on this host is deliberately kept `ro` by another workflow (the journal shows a `mount -o remount,rw /boot` immediately followed by `remount,ro`). `switch-to-configuration` then fails with `OSError: [Errno 30] Read-only file system: '/boot/loader/entries/...'` and `Failed to install bootloader` **after** the config has already built. Before assuming corruption, check `dmesg` for `fat-fs`/device errors against the actual `/boot` device — in this run the I/O errors were all on `sdd`/`sdc3` (removable rescue media), and boot-time `systemd-fsck` reported `/dev/nvme1n1p1` clean. Remount rw, re-run the switch, then restore `ro` to leave the machine as found.

### Safety Rules

- Do not delete user files directly unless explicitly requested.
- Prefer cleanup tools that understand ownership/metadata (`nix`, `docker`, `podman`, `cargo-sweep`) over `rm -rf`.
- For Rust build artifacts, deleting an explicit directory literally named `target` is acceptable when it is discovered by the bundled helper; Cargo will rebuild it.
- Present a concise “proposed actions” list before high-impact deletes.
- If uncertain whether data is needed, stop at investigation and ask.

### Learning Loop (Required)

Treat this skill as a living playbook.

After each disk cleanup task:

1. Add newly discovered mountpoints or directories to ignore in `references/ignore-paths.md`.
2. Add newly discovered Rust repo roots in `references/rust-target-roots.txt`.
3. Add validated command patterns or caveats discovered during the run to this `SKILL.md`.
4. Keep instructions practical and machine-specific; remove stale guidance.
