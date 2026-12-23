#!/usr/bin/env bash
# Index every directory on / (including files hidden under mountpoints) once,
# so later questions are awk queries instead of rescans.
# Usage: disk_index.sh <out-dir>   ->  <out-dir>/du.tsv: "<KiB>\t<path relative to />"
# Subtrees are measured in parallel, so an inode hardlinked across two of them
# (pnpm store/node_modules, cargo build/target) is counted once in each.
set -euo pipefail
out=${1:?out-dir}
mkdir -p "$out"
out=$(realpath "$out")
sudo=/run/wrappers/bin/sudo
mnt=$(mktemp -d)
cleanup() { cd / && $sudo umount "$mnt" && rmdir "$mnt"; }
$sudo mount --bind / "$mnt"
trap cleanup EXIT
$sudo mount -o remount,bind,ro "$mnt"
cd "$mnt"
split=(home/imalison home/imalison/projects home/imalison/.cache home/imalison/.t3 home/imalison/.cargo)
{
  $sudo find . -mindepth 1 -maxdepth 1 ! -name home ! -name nix -printf '%P\0'
  $sudo find home -mindepth 1 -maxdepth 1 ! -name imalison -print0
  for d in "${split[@]}"; do
    [[ -d $d ]] || continue
    $sudo find "$d" -mindepth 1 -maxdepth 1 -print0 | while IFS= read -r -d '' p; do
      [[ " ${split[*]} " == *" $p "* ]] || printf '%s\0' "$p"
    done
  done
} | $sudo xargs -0 -P 12 -I{} sh -c 'o=$(du -xk -- "$1" 2>/dev/null); printf "%s\n" "$o"' _ {} > "$out/du.tsv.tmp"
mv "$out/du.tsv.tmp" "$out/du.tsv"
df -k / > "$out/df.txt"
awk -F'\t' '{n=$2; while (sub("/[^/]*$","",n)) if (n in seen) next; if (!($2 in seen)) roots[$2]=$1; seen[$2]=1} END{for(r in roots) s+=roots[r]; printf "non-store total (approx): %.1f GiB\n", s/1048576}' <(sort -t$'\t' -k2,2 "$out/du.tsv")
python3 -I - <<'PY'
import sqlite3
db = sqlite3.connect("file:/nix/var/nix/db/db.sqlite?mode=ro", uri=True)
print("nix store (logical): %.1f GiB" % (db.execute("select sum(narSize) from ValidPaths").fetchone()[0] / 2**30))
PY
awk 'NR==2{printf "df used: %.1f GiB\n",$3/1048576}' "$out/df.txt"
