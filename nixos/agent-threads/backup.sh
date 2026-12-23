# Usage: agent-thread-backup NAME=SSH_TARGET...
#
# Pulls T3 Code, Paseo, Claude Code, Codex, and opencode thread history from
# each host into $AGENT_THREAD_BACKUP_DIR/NAME, then rebuilds index.sqlite.
# Only text is kept: NAME/text holds the transcripts without embedded images,
# NAME/databases the conversation tables. Both only ever gain threads, so what
# a host prunes stays in the backup.

dest_root="${AGENT_THREAD_BACKUP_DIR:-$HOME/Backups/agent-threads}"
keep_snapshots="${AGENT_THREAD_BACKUP_KEEP:-7}"
local_host="$(uname -n)"
local_host="${local_host%%.*}"
today="$(date +%F)"

control_dir="$(mktemp -d)"
staging="$dest_root/.staging"
trap 'rm -rf "$control_dir" "$staging"' EXIT
ssh_opts=(
  -o BatchMode=yes
  -o ConnectTimeout=15
  -o ServerAliveInterval=30
  -o ControlMaster=auto
  -o "ControlPath=$control_dir/%C"
  -o ControlPersist=120
)

backup_host() {
  local name="$1" target="$2"
  local host_dir="$dest_root/$name"
  local -a run
  local src listing kind rest status=0

  if [[ "$name" == "$local_host" ]]; then
    run=(bash -c)
    src="$HOME/"
  else
    run=(ssh "${ssh_opts[@]}" "$target")
    src="$target:"
  fi

  rm -rf "$staging"
  mkdir -p "$staging/files" "$staging/databases" "$host_dir/text" "$host_dir/databases"
  listing="$staging/listing"
  "${run[@]}" "python3 -I -" <"$AGENT_THREAD_PREPARE" >"$listing" || return 1

  agent-threads-store missing "$host_dir/text" <"$listing" >"$staging/paths" || return 1
  if [[ -s "$staging/paths" ]]; then
    rsync -a -e "ssh ${ssh_opts[*]}" --files-from="$staging/paths" "$src" "$staging/files/" || status=1
    agent-threads-store ingest "$staging/files" "$host_dir/text" || status=1
  fi

  while read -r kind rest; do
    case "$kind" in
      s)
        rsync -a -e "ssh ${ssh_opts[*]}" "$src.cache/agent-thread-backup/$rest" "$staging/databases/" &&
          agent-threads-store merge "$staging/databases/$rest" "$host_dir/databases/$rest" &&
          mkdir -p "$host_dir/databases/$today" &&
          zstd -q -f -T0 -10 "$host_dir/databases/$rest" -o "$host_dir/databases/$today/$rest.zst" ||
          status=1
        ;;
      e)
        echo "$name: $rest" >&2
        status=1
        ;;
    esac
  done < <(grep -v '^p ' "$listing")
  # shellcheck disable=SC2016
  "${run[@]}" 'rm -rf "$HOME/.cache/agent-thread-backup"' || true

  find "$host_dir/databases" -mindepth 1 -maxdepth 1 -type d \
    -name '????-??-??' -print | sort -r | tail -n "+$((keep_snapshots + 1))" |
    xargs -r rm -rf
  return "$status"
}

failed=()
reached=()
for spec in "$@"; do
  name="${spec%%=*}"
  target="${spec#*=}"
  echo "Backing up $name ($target)"
  if backup_host "$name" "$target"; then
    reached+=("$spec")
  else
    echo "Backup of $name failed" >&2
    failed+=("$name")
  fi
done

echo "Indexing"
agent-threads-index build --root "$dest_root" || failed+=(index)
for spec in "${reached[@]}"; do
  agent-threads-index resolve-repos "${spec%%=*}" "${spec#*=}" --root "$dest_root" || true
done
agent-threads-index repos --root "$dest_root" || failed+=(index)

if ((${#failed[@]})); then
  echo "Failed: ${failed[*]}" >&2
  exit 1
fi
