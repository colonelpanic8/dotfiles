{
  config,
  lib,
  pkgs,
  ...
}: let
  # Peers that enable myModules.cache-server (keep in sync with machines/*.nix).
  cacheHosts = [
    {
      name = "ryzen-shine";
      port = 3090;
    }
    {
      name = "strixi-minaj";
      port = 3090;
    }
  ];
  peers = builtins.filter (h: h.name != config.networking.hostName) cacheHosts;
  # Bare hostnames resolve over tailscale MagicDNS (and LAN DNS when home).
  peerUrl = h: "http://${h.name}:${toString h.port}";

  monitorPeers = config.myModules.cache.monitorPeers;
  stateDir = "/var/lib/nix-peer-caches";
  nixPeerCache = pkgs.writeShellApplication {
    name = "nix-peer-cache";
    runtimeInputs = with pkgs; [coreutils curl diffutils gnugrep systemd util-linux];
    text = ''
      state_dir=${stateDir}
      disabled_file="$state_dir/disabled"
      unhealthy_file="$state_dir/unhealthy"
      conf_file="$state_dir/nix.conf"
      declare -A urls=(${lib.concatMapStrings (h: "[${h.name}]=${peerUrl h} ") peers})

      usage() {
        echo "usage: nix-peer-cache [status | urls | render | probe | enable|disable|toggle <peer>...]" >&2
        echo "peers: ''${!urls[*]}" >&2
        exit 2
      }

      is_disabled() { [ -f "$disabled_file" ] && grep -qxF "$1" "$disabled_file"; }
      is_unhealthy() {
        ${lib.boolToString monitorPeers} && [ -f "$unhealthy_file" ] && grep -qxF "$1" "$unhealthy_file"
      }
      is_available() { ! is_disabled "$1" && ! is_unhealthy "$1"; }

      lock_state() {
        mkdir -p "$state_dir"
        exec 9>"$state_dir/lock"
        flock 9
      }

      render() {
        local enabled=() name
        for name in "''${!urls[@]}"; do
          is_available "$name" && enabled+=("''${urls[$name]}")
        done
        printf 'extra-substituters = %s\n' "''${enabled[*]}" > "$conf_file.tmp"
        if cmp -s "$conf_file.tmp" "$conf_file"; then
          rm "$conf_file.tmp"
          return
        fi
        chmod 0644 "$conf_file.tmp"
        mv "$conf_file.tmp" "$conf_file"
        if [ "''${1:-}" = reload ]; then
          printf 'Enabled peer caches: %s\n' "''${enabled[*]:-(none)}"
          # KillMode=process leaves daemon children running.
          systemctl try-restart nix-daemon.service
        fi
      }

      probe() {
        local failed=() name status
        for name in "''${!urls[@]}"; do
          is_disabled "$name" && continue
          if ! status="$(curl --silent --fail --output /dev/null --write-out '%{response_code}' \
            --connect-timeout 3 --max-time 5 --retry 1 --retry-delay 1 --retry-all-errors \
            "''${urls[$name]}/nix-cache-info")" || [ "$status" != 200 ]; then
            failed+=("$name")
          fi
        done
        printf '%s\n' "''${failed[@]}" > "$unhealthy_file.tmp"
        chmod 0644 "$unhealthy_file.tmp"
        mv "$unhealthy_file.tmp" "$unhealthy_file"
        render reload
      }

      as_root() {
        if [ "$(id -u)" -ne 0 ]; then
          exec /run/wrappers/bin/sudo "$0" "$@"
        fi
      }

      cmd="''${1:-status}"
      [ $# -gt 0 ] && shift
      case "$cmd" in
        status)
          for name in "''${!urls[@]}"; do
            if is_disabled "$name"; then state=disabled
            elif is_unhealthy "$name"; then state=unreachable
            else state=enabled
            fi
            printf '%-16s %-11s %s\n' "$name" "$state" "''${urls[$name]}"
          done
          ;;
        urls)
          for name in "''${!urls[@]}"; do
            is_available "$name" && echo "''${urls[$name]}"
          done
          exit 0
          ;;
        render)
          as_root "$cmd" "$@"
          lock_state
          render
          ;;
        probe)
          as_root "$cmd" "$@"
          ${lib.boolToString monitorPeers} || exit 0
          lock_state
          probe
          ;;
        enable | disable | toggle)
          [ $# -gt 0 ] || usage
          for name in "$@"; do
            [ -n "''${urls[$name]+x}" ] || { echo "unknown peer: $name" >&2; usage; }
          done
          as_root "$cmd" "$@"
          lock_state
          touch "$disabled_file"
          for name in "$@"; do
            action="$cmd"
            if [ "$action" = toggle ]; then
              if is_disabled "$name"; then action=enable; else action=disable; fi
            fi
            grep -vxF "$name" "$disabled_file" > "$disabled_file.tmp" || true
            [ "$action" = disable ] && echo "$name" >> "$disabled_file.tmp"
            chmod 0644 "$disabled_file.tmp"
            mv "$disabled_file.tmp" "$disabled_file"
            echo "$name: ''${action}d"
          done
          render reload
          ;;
        *) usage ;;
      esac
    '';
  };
in {
  options.myModules.cache.monitorPeers = lib.mkEnableOption "automatic health checks for peer Nix caches";

  config = {
    environment.systemPackages = [nixPeerCache];

    system.activationScripts.nix-peer-caches = "${lib.getExe nixPeerCache} render";

    nix.extraOptions = ''
      !include ${stateDir}/nix.conf
    '';

    nix.settings = {
      # Lets `just switch` pass the enabled peers explicitly.
      extra-trusted-substituters = map peerUrl peers;
      extra-trusted-public-keys = [(lib.fileContents ./secrets/cache-pub-key.pem)];
      # Skip unreachable peer caches after a few seconds instead of hanging.
      # Nix retries failed downloads with backoff, so a dead peer costs
      # download-attempts * connect-timeout once per invocation.
      connect-timeout = 3;
      download-attempts = 2;
      # If substitution fails (peer offline mid-download), build locally.
      fallback = true;
    };

    systemd.services.nix-peer-cache-health = lib.mkIf monitorPeers {
      description = "Check peer Nix caches";
      after = ["tailscaled.service"];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${lib.getExe nixPeerCache} probe";
      };
    };
    systemd.timers.nix-peer-cache-health = lib.mkIf monitorPeers {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnBootSec = "30s";
        OnUnitInactiveSec = "1min";
      };
    };
  };
}
