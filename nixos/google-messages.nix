# google-messages.nix - Google Messages multi-device bridge.
#
# The desktop client runs everywhere; the bridge server runs on exactly one
# host, because it owns the bbolt database and the single Google connection.
# Both halves read their secrets from agenix files rather than `pass`: the GPG
# key is passphrase-protected, so a `pass`-backed unit would fail-loop after a
# reboot until someone unlocked the agent.
{
  config,
  inputs,
  lib,
  pkgs,
  makeEnable,
  ...
}:
let
  # The host that owns the database. Two servers on one database would fight
  # over the lock and the Google connection.
  bridgeHost = "jimi-hendnix";
  isBridgeHost = config.networking.hostName == bridgeHost;
  # Loopback only; Tailscale Serve terminates TLS and proxies in.
  bridgePort = 45012;
  servePort = 8443;
  # A second instance of the same bridge binary carries the WhatsApp linked
  # device. It owns its own database, secrets, port, and HTTPS origin, so the
  # two networks never share a lock or a token.
  whatsappPort = 45013;
  whatsappServePort = 8444;
  pairingHelperManifest = builtins.fromJSON (
    builtins.readFile "${inputs.google-messages-bridge}/internal/api/pairinghelper/manifest.json"
  );
  pairingHelperId = "epobdoolljeefagfcdolcadallpopeon";
  # Pulls the bridge host's snapshots so a lost disk doesn't take the archive
  # with it. The storage key needed to restore them is the agenix secret above.
  backupHost = "ryzen-shine";
  isBackupHost = config.networking.hostName == backupHost;
  snapshotKeep = 7;
  offHostKeep = 14;
  bridgeSnapshotPull = pkgs.writeShellApplication {
    name = "messaging-bridge-snapshot-pull";
    runtimeInputs = with pkgs; [
      coreutils
      findutils
      openssh
      rsync
    ];
    text = ''
      dest_root="$HOME/Backups/messaging-bridges"
      status=0
      for pair in google-messages:google-messages-multidevice-bridge whatsapp:google-messages-multidevice-bridge-whatsapp; do
        name="''${pair%%:*}"
        dest="$dest_root/$name"
        mkdir -p "$dest"
        chmod 700 "$dest_root" "$dest"
        # Finished snapshots are never rewritten, and in-progress ones are dotfiles.
        if ! rsync -a --ignore-existing --include='bridge-*.db' --exclude='*' \
          -e "ssh -o BatchMode=yes -o ConnectTimeout=15" \
          "${bridgeHost}:.local/share/''${pair#*:}/backups/" "$dest/"; then
          echo "pull of $name snapshots failed" >&2
          status=1
          continue
        fi
        find "$dest" -maxdepth 1 -name 'bridge-*.db' -printf '%f\n' | sort | head -n -${toString offHostKeep} |
          while read -r old; do rm -f -- "$dest/$old"; done
      done
      exit "$status"
    '';
  };
  # The bridge host also uploads its newest snapshots to Google Drive. They are
  # compressed and encrypted to the keys that can already decrypt the storage
  # keys, so Drive sees neither record metadata nor anything decryptable. To
  # restore: age -d -i ~/.ssh/id_ed25519 FILE | zstd -d > bridge.db
  driveKeep = 30;
  driveRecipients = pkgs.writeText "messaging-bridge-backup-recipients" (
    lib.concatLines (import ../nix-shared/keys.nix).agenixKeys
  );
  bridgeSnapshotUpload =
    rcloneSecret:
    pkgs.writeShellApplication {
      name = "messaging-bridge-snapshot-upload";
      runtimeInputs = with pkgs; [
        age
        coreutils
        findutils
        gnugrep
        rclone
        zstd
      ];
      text = ''
        conf_dir="''${XDG_RUNTIME_DIR:?}/messaging-bridge-snapshot-upload"
        mkdir -p "$conf_dir"
        trap 'rm -f "$conf_dir/rclone.conf"' EXIT
        # rclone writes refreshed access tokens back, so it needs a writable copy.
        install -m 600 "${rcloneSecret}" "$conf_dir/rclone.conf"
        rc() { rclone --config "$conf_dir/rclone.conf" -q "$@"; }
        status=0
        for pair in google-messages:google-messages-multidevice-bridge whatsapp:google-messages-multidevice-bridge-whatsapp; do
          name="''${pair%%:*}"
          src="$HOME/.local/share/''${pair#*:}/backups"
          dest="gdrive:Backups/messaging-bridges/$name"
          newest="$(find "$src" -maxdepth 1 -name 'bridge-*.db' -printf '%f\n' | sort | tail -n 1)"
          if [ -z "$newest" ]; then
            echo "no $name snapshot to upload" >&2
            status=1
            continue
          fi
          remote="$newest.zst.age"
          if ! rc mkdir "$dest" || ! existing="$(rc lsf --files-only "$dest")"; then
            echo "listing $dest failed" >&2
            status=1
            continue
          fi
          if ! grep -qxF "$remote" <<<"$existing"; then
            # Upload under a temporary name so a failed stream never looks finished.
            if zstd -q -T0 -c "$src/$newest" | age -R ${driveRecipients} | rc rcat "$dest/$remote.partial" &&
              rc moveto "$dest/$remote.partial" "$dest/$remote"; then
              echo "uploaded $name/$remote"
            else
              echo "upload of $name/$remote failed" >&2
              rc deletefile "$dest/$remote.partial" 2>/dev/null || true
              status=1
              continue
            fi
          fi
          { rc lsf --files-only "$dest" || true; } | { grep -E '^bridge-[0-9TZ]+\.db\.zst\.age$' || true; } |
            sort | head -n -${toString driveKeep} |
            while read -r old; do rc deletefile "$dest/$old" || echo "could not delete $name/$old" >&2; done
        done
        exit "$status"
      '';
    };
in
makeEnable config "myModules.googleMessages" config.myUsers.imalison.has.full {
  imports = [ inputs.google-messages-bridge.nixosModules.default ];

  # Encrypted to every host (keys.agenixKeys) so the client unlocks without
  # typing anything on any machine.
  age.secrets.google-messages-bridge-api-token = {
    file = ./secrets/google-messages-bridge-api-token.age;
    owner = "imalison";
    group = "users";
    mode = "0400";
  };

  age.secrets.google-messages-bridge-storage-key = lib.mkIf isBridgeHost {
    file = ./secrets/google-messages-bridge-storage-key.age;
    owner = "imalison";
    group = "users";
    mode = "0400";
  };

  age.secrets.whatsapp-bridge-api-token = lib.mkIf isBridgeHost {
    file = ./secrets/whatsapp-bridge-api-token.age;
    owner = "imalison";
    group = "users";
    mode = "0400";
  };

  age.secrets.whatsapp-bridge-storage-key = lib.mkIf isBridgeHost {
    file = ./secrets/whatsapp-bridge-storage-key.age;
    owner = "imalison";
    group = "users";
    mode = "0400";
  };

  services.google-messages-multidevice-bridge.client = {
    enable = true;
    bridgeUrl = "https://${bridgeHost}.taileb3aad.ts.net:${toString servePort}";
    apiTokenFile = config.age.secrets.google-messages-bridge-api-token.path;
  };

  # `gmessages` and `gmessages mcp` for scripts and agents. The default profile
  # follows the client settings above.
  services.google-messages-multidevice-bridge.cli = {
    enable = true;
    profiles.whatsapp = lib.mkIf isBridgeHost {
      url = "https://${bridgeHost}.taileb3aad.ts.net:${toString whatsappServePort}";
      tokenFile = config.age.secrets.whatsapp-bridge-api-token.path;
    };
  };

  # The bridge is a user service, so it only comes back after a reboot if the
  # user session outlives logout.
  users.users.imalison.linger = lib.mkIf isBridgeHost true;

  home-manager.users.imalison = hm: {
    imports = [ inputs.google-messages-bridge.homeManagerModules.default ];

    services.google-messages-multidevice-bridge = lib.mkIf isBridgeHost {
      enable = true;
      package = pkgs.google-messages-multidevice-bridge;
      listen = "127.0.0.1:${toString bridgePort}";
      storageKeyFile = config.age.secrets.google-messages-bridge-storage-key.path;
      apiTokenFile = config.age.secrets.google-messages-bridge-api-token.path;
      backup = {
        enable = true;
        keep = snapshotKeep;
      };
      instances.whatsapp = {
        enable = true;
        package = pkgs.google-messages-multidevice-bridge;
        network = "whatsapp";
        listen = "127.0.0.1:${toString whatsappPort}";
        storageKeyFile = config.age.secrets.whatsapp-bridge-storage-key.path;
        apiTokenFile = config.age.secrets.whatsapp-bridge-api-token.path;
        backup = {
          enable = true;
          keep = snapshotKeep;
        };
      };
    };

    systemd.user.services.messaging-bridge-snapshot-pull = lib.mkIf isBackupHost {
      Unit.Description = "Copy messaging bridge database snapshots from ${bridgeHost}";
      Service = {
        Type = "oneshot";
        ExecStart = lib.getExe bridgeSnapshotPull;
        TimeoutStartSec = "1h";
      };
    };
    systemd.user.timers.messaging-bridge-snapshot-pull = lib.mkIf isBackupHost {
      Unit.Description = "Daily copy of messaging bridge database snapshots";
      Timer = {
        OnCalendar = "daily";
        Persistent = true;
        RandomizedDelaySec = "1h";
      };
      Install.WantedBy = [ "timers.target" ];
    };

    systemd.user.services.messaging-bridge-snapshot-upload = lib.mkIf isBridgeHost {
      Unit = {
        Description = "Upload messaging bridge database snapshots to Google Drive";
        After = [ "agenix.service" ];
        Wants = [ "agenix.service" ];
      };
      Service = {
        Type = "oneshot";
        ExecStart = lib.getExe (bridgeSnapshotUpload hm.config.age.secrets.google-drive-rclone.path);
        TimeoutStartSec = "2h";
        Nice = 10;
        # Drive rate limits are transient; files already uploaded are skipped.
        Restart = "on-failure";
        RestartSec = "30min";
      };
    };
    # Snapshots are taken around 03:15, a day after the previous one.
    systemd.user.timers.messaging-bridge-snapshot-upload = lib.mkIf isBridgeHost {
      Unit.Description = "Daily upload of messaging bridge database snapshots";
      Timer = {
        OnCalendar = "*-*-* 05:30";
        Persistent = true;
        RandomizedDelaySec = "30m";
      };
      Install.WantedBy = [ "timers.target" ];
    };
  };

  myModules.chromeExtensions.forceInstalled.google-messages-pairing-helper = lib.mkIf isBridgeHost {
    id = pairingHelperId;
    crx = ./assets/google-messages-pairing-helper.crx;
    version = pairingHelperManifest.version;
  };

  system.activationScripts.googleMessagesPairingHelperCleanup = lib.mkIf isBridgeHost {
    text = ''
      rm -f /opt/google/chrome/extensions/${pairingHelperId}.json
    '';
  };

  # Serve config is node-wide state owned by root, and re-applying it is
  # idempotent, so this also repairs the mapping if tailscaled state is reset.
  # Concurrent writers fail with an etag mismatch, hence the shared flock.
  systemd.services.google-messages-bridge-serve = lib.mkIf isBridgeHost {
    description = "Tailscale Serve mapping for the Google Messages bridge";
    after = [ "tailscaled.service" ];
    wants = [ "tailscaled.service" ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = "60s";
      ExecStartPre = "${config.services.tailscale.package}/bin/tailscale wait --timeout=45s";
      ExecStart = "${pkgs.util-linux}/bin/flock /run/tailscale-serve.lock ${config.services.tailscale.package}/bin/tailscale serve --bg --https=${toString servePort} --set-path=/ http://127.0.0.1:${toString bridgePort}";
      Restart = "on-failure";
      RestartSec = "5s";
    };
  };

  systemd.services.whatsapp-bridge-serve = lib.mkIf isBridgeHost {
    description = "Tailscale Serve mapping for the WhatsApp bridge";
    after = [ "tailscaled.service" ];
    wants = [ "tailscaled.service" ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = "60s";
      ExecStartPre = "${config.services.tailscale.package}/bin/tailscale wait --timeout=45s";
      ExecStart = "${pkgs.util-linux}/bin/flock /run/tailscale-serve.lock ${config.services.tailscale.package}/bin/tailscale serve --bg --https=${toString whatsappServePort} --set-path=/ http://127.0.0.1:${toString whatsappPort}";
      Restart = "on-failure";
      RestartSec = "5s";
    };
  };
}
