#!/bin/bash
# Run nix-darwin activation inside a transient system launchd job so that
# restarting a caller's own daemon (such as org.nixos.t3code, org.nixos.paseo,
# or org.nixos.dotfiles-auto-upgrade) cannot reap the activation mid-flight.
set -euo pipefail

if [ "$(id -u)" -ne 0 ]; then
  echo "error: $0 must be run as root" >&2
  exit 2
fi

if [ "$#" -ne 2 ]; then
  echo "usage: $0 <darwin-system-path> <primary-uid>" >&2
  exit 2
fi

system="$1"
primary_uid="$2"

if [ ! -x "$system/activate" ]; then
  echo "error: activation script is not executable: $system/activate" >&2
  exit 2
fi

case "$primary_uid" in
  ''|*[!0-9]*)
    echo "error: primary uid must be numeric: $primary_uid" >&2
    exit 2
    ;;
esac

label="org.nixos.darwin-switch-activate"
run_id="$(date +%Y%m%d-%H%M%S)-$$"
plist="/var/run/${label}.plist"
runner="/var/run/${label}.sh"
status_file="/var/run/${label}.${run_id}.status"
log_file="/var/log/darwin-switch-activate.log"

if state_out="$(/bin/launchctl print "system/${label}" 2>/dev/null)"; then
  if printf '%s\n' "$state_out" | /usr/bin/grep -qE '^[[:space:]]*state = (running|spawning|spawn scheduled)$'; then
    echo "error: ${label} is already running; inspect with 'just switch-log'" >&2
    exit 1
  fi
  /bin/launchctl bootout "system/${label}" 2>/dev/null || true
fi

rm -f "$plist" "$runner" /var/run/"${label}".*.status
: > "$log_file"
chmod 644 "$log_file"

printf -v q_system '%q' "$system"
printf -v q_status '%q' "$status_file"
printf -v q_plist '%q' "$plist"
printf -v q_runner '%q' "$runner"

cat > "$runner" <<EOF
#!/bin/bash
set -u
status=0
/bin/launchctl asuser ${primary_uid} /usr/bin/env HOME=/var/root ${q_system}/activate || status=\$?
printf '%s\n' "\$status" > ${q_status}.tmp
/bin/mv -f ${q_status}.tmp ${q_status}
/bin/rm -f ${q_plist} ${q_runner}
exit "\$status"
EOF
chmod 700 "$runner"
chown root:wheel "$runner"

cat > "$plist" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>
  <string>${label}</string>
  <key>ProgramArguments</key>
  <array>
    <string>/bin/bash</string>
    <string>${runner}</string>
  </array>
  <key>RunAtLoad</key>
  <true/>
  <key>StandardOutPath</key>
  <string>${log_file}</string>
  <key>StandardErrorPath</key>
  <string>${log_file}</string>
</dict>
</plist>
EOF
chmod 644 "$plist"
chown root:wheel "$plist"

tail_pid=""
cleanup_tail() {
  if [ -n "$tail_pid" ]; then
    kill "$tail_pid" 2>/dev/null || true
    wait "$tail_pid" 2>/dev/null || true
    tail_pid=""
  fi
}
on_interrupt() {
  cleanup_tail
  echo >&2 "Detached: activation continues in system/${label}; run 'just switch-log' to inspect it."
  exit 130
}
trap cleanup_tail EXIT
trap on_interrupt INT TERM

/usr/bin/tail -n +1 -f "$log_file" &
tail_pid=$!

/bin/launchctl bootstrap system "$plist"

idle_checks=0
while [ ! -f "$status_file" ]; do
  if ! state_out="$(/bin/launchctl print "system/${label}" 2>/dev/null)" || \
     ! printf '%s\n' "$state_out" | /usr/bin/grep -qE '^[[:space:]]*state = (running|spawning|spawn scheduled)$'; then
    if [ -f "$status_file" ]; then
      break
    fi
    idle_checks=$((idle_checks + 1))
    if [ "$idle_checks" -ge 15 ]; then
      cleanup_tail
      echo "error: ${label} exited without writing a status file; check ${log_file}" >&2
      /bin/launchctl bootout "system/${label}" 2>/dev/null || true
      rm -f "$plist" "$runner"
      exit 1
    fi
  else
    idle_checks=0
  fi
  sleep 0.2
done

exit_code="$(cat "$status_file")"
sleep 0.2
cleanup_tail

/bin/launchctl bootout "system/${label}" 2>/dev/null || true
rm -f "$status_file" "$plist" "$runner"

exit "$exit_code"
