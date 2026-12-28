{
  config,
  lib,
  pkgs,
  ...
}: let
  backendPort = 8221;
  httpsPort = 8222;
  domain = "vault.colonelpanic8.duckdns.org";
  lanAddress = "192.168.0.214";
  # Where rocket-sense-jimi.nix's SNI map sends this name.
  tlsPort = 45447;
  # Upload a daily snapshot (consistent SQLite backup plus attachments, sends,
  # config, and RSA keys) to both Syncthing and Google Drive, compressed and
  # encrypted exclusively to post-quantum hybrid ML-KEM-768 + X25519 age key(s).
  # Unchanged snapshots are skipped per destination. To restore:
  #   age -d -i ~/.config/age/vaultwarden-backup.txt FILE | zstd -d | tar -xf -
  backupKeep = 3;
  syncthingBackupDir = "/var/lib/syncthing/sync/Backups/Vaultwarden";
  backupRecipients = pkgs.writeText "vaultwarden-backup-recipients" (
    lib.concatLines (import ../nix-shared/keys.nix).vaultwardenBackupRecipients
  );
  vaultwardenBackupUpload = pkgs.writeShellApplication {
    name = "vaultwarden-backup-upload";
    runtimeInputs = with pkgs; [
      age
      coreutils
      findutils
      gawk
      gnugrep
      gnutar
      rclone
      sqlite
      zstd
    ];
    text = ''
      runtime_dir="''${RUNTIME_DIRECTORY:?}"
      state_dir="''${STATE_DIRECTORY:?}"
      stage="$(mktemp -d "$runtime_dir/stage.XXXXXX")"
      conf="$runtime_dir/rclone.conf"
      archive=""
      trap 'rm -rf "$stage" "$conf" "$archive"' EXIT

      data_dir="/var/lib/bitwarden_rs"
      if [ ! -f "$data_dir/db.sqlite3" ]; then
        echo "Vaultwarden database not found at $data_dir/db.sqlite3" >&2
        exit 1
      fi

      sqlite3 -cmd '.timeout 30000' "$data_dir/db.sqlite3" ".backup '$stage/db.sqlite3'"
      check="$(sqlite3 "$stage/db.sqlite3" 'PRAGMA integrity_check;')"
      if [ "$check" != "ok" ]; then
        echo "SQLite integrity check failed: $check" >&2
        exit 1
      fi

      for entry in "$data_dir"/*; do
        [ -e "$entry" ] || continue
        base="$(basename "$entry")"
        case "$base" in
          db.sqlite3|db.sqlite3-wal|db.sqlite3-shm|icon_cache|tmp) continue ;;
        esac
        cp -a "$entry" "$stage/"
      done

      content_hash="$(
        (cd "$stage" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 sha256sum) |
          sha256sum | awk '{print $1}'
      )"

      syncthing_dir="${syncthingBackupDir}"
      syncthing_hash_file="$state_dir/last-syncthing-hash"
      drive_hash_file="$state_dir/last-drive-hash"
      last_syncthing_hash="$(cat "$syncthing_hash_file" 2>/dev/null || true)"
      last_drive_hash="$(cat "$drive_hash_file" 2>/dev/null || true)"

      need_syncthing=1
      if [ "$last_syncthing_hash" = "$content_hash" ] &&
        [ -d "$syncthing_dir" ] &&
        find "$syncthing_dir" -maxdepth 1 -type f -name 'vaultwarden-*.tar.zst.age' | grep -q .; then
        need_syncthing=0
      fi

      need_drive=1
      if [ "$last_drive_hash" = "$content_hash" ]; then
        need_drive=0
      fi

      if [ "$need_syncthing" -eq 0 ] && [ "$need_drive" -eq 0 ]; then
        echo "Vaultwarden data unchanged ($content_hash); skipping backup"
        exit 0
      fi

      stamp="$(date -u +%Y%m%dT%H%M%SZ)"
      remote="vaultwarden-$stamp.tar.zst.age"
      archive="$runtime_dir/$remote"

      tar -C "$stage" -cf - . | zstd -q -T0 -c | age -R ${backupRecipients} -o "$archive"

      if [ "$need_syncthing" -eq 1 ]; then
        if [ ! -d "$syncthing_dir" ]; then
          install -d -m 2770 "$syncthing_dir"
        fi
        install -m 660 "$archive" "$syncthing_dir/.$remote.partial"
        mv "$syncthing_dir/.$remote.partial" "$syncthing_dir/$remote"
        echo "stored syncthing:$syncthing_dir/$remote"

        find "$syncthing_dir" -maxdepth 1 -type f -printf '%f\n' |
          { grep -E '^vaultwarden-[0-9]{8}T[0-9]{6}Z\.tar\.zst\.age$' || true; } |
          sort | head -n -${toString backupKeep} |
          while read -r old; do
            rm -f -- "$syncthing_dir/$old"
          done

        printf '%s\n' "$content_hash" > "$syncthing_hash_file"
      fi

      if [ "$need_drive" -eq 1 ]; then
        # rclone writes refreshed access tokens back, so it needs a writable copy.
        install -m 600 "${config.age.secrets.vaultwarden-google-drive-rclone.path}" "$conf"
        rc() { rclone --config "$conf" -q "$@"; }

        dest="gdrive:Backups/Vaultwarden"
        rc mkdir "$dest"

        # Upload under a temporary name so a failed stream never looks finished.
        if rc copyto "$archive" "$dest/$remote.partial" &&
          rc moveto "$dest/$remote.partial" "$dest/$remote"; then
          echo "uploaded $dest/$remote"
        else
          echo "upload of $dest/$remote failed" >&2
          rc deletefile "$dest/$remote.partial" 2>/dev/null || true
          exit 1
        fi

        { rc lsf --files-only "$dest" || true; } |
          { grep -E '^vaultwarden-[0-9]{8}T[0-9]{6}Z\.tar\.zst\.age$' || true; } |
          sort | head -n -${toString backupKeep} |
          while read -r old; do
            rc deletefile "$dest/$old" || echo "could not delete $old" >&2
          done

        printf '%s\n' "$content_hash" > "$drive_hash_file"
      fi
    '';
  };
  # Passkey login and PRF vault unlock (dani-garcia/vaultwarden#7784, based on 1.37.5).
  vaultwardenPasskeys = pkgs.vaultwarden.overrideAttrs (finalAttrs: prevAttrs: {
    version = "1.37.5-pr7784";
    src = pkgs.fetchFromGitHub {
      owner = "akh1lb";
      repo = "vaultwarden";
      rev = "6e7d1984b1e6f1aafcf9e30df48f65680ace1ee0";
      hash = "sha256-Zg6XvnAt3HaB27aNIhk7coRtL1kNe9LoEYszMIHU338=";
    };
    # nixpkgs' newer vaultwarden dropped openssl for aws-lc, while 1.37.5 still links openssl-sys.
    buildInputs = (prevAttrs.buildInputs or []) ++ [pkgs.openssl];
    cargoDeps = pkgs.rustPlatform.fetchCargoVendor {
      inherit (finalAttrs) pname version src;
      hash = "sha256-3dvbcQuBtu5DRstCE7Sux9KJYbQgwG32yu7PbyKfqo4=";
    };
    preCheck = ''
      export SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
    '';
  });
in {
  assertions = [
    {
      assertion = config.networking.hostName == "jimi-hendnix";
      message = "vaultwarden-jimi.nix must only be imported on jimi-hendnix";
    }
  ];
  age.secrets.vaultwarden-environment-file = {
    file = ./secrets/vaultwarden-environment-file.age;
    owner = "vaultwarden";
  };

  age.secrets.vaultwarden-google-drive-rclone = {
    file = ./secrets/google-drive-rclone.conf.age;
    owner = "vaultwarden";
    group = "vaultwarden";
    mode = "0400";
  };

  services.vaultwarden = {
    enable = true;
    package = vaultwardenPasskeys;
    backupDir = "/var/backup/vaultwarden";
    environmentFile = config.age.secrets.vaultwarden-environment-file.path;
    config = {
      DOMAIN = "https://${domain}";
      ROCKET_ADDRESS = "127.0.0.1";
      ROCKET_PORT = backendPort;
      SIGNUPS_ALLOWED = false;
    };
  };

  systemd.services.vaultwarden-backup-upload = {
    description = "Back up encrypted Vaultwarden snapshot to Syncthing and Google Drive";
    after = ["network-online.target" "vaultwarden.service" "syncthing.service"];
    wants = ["network-online.target"];
    serviceConfig = {
      Type = "oneshot";
      User = "vaultwarden";
      Group = "vaultwarden";
      SupplementaryGroups = ["syncthing"];
      ExecStart = lib.getExe vaultwardenBackupUpload;
      RuntimeDirectory = "vaultwarden-backup-upload";
      RuntimeDirectoryMode = "0700";
      StateDirectory = "vaultwarden-backup-upload";
      StateDirectoryMode = "0700";
      PrivateTmp = true;
      UMask = "0077";
      Nice = 10;
      TimeoutStartSec = "1h";
      # Drive rate limits are transient; retry after a cooldown.
      Restart = "on-failure";
      RestartSec = "30min";
    };
  };

  systemd.timers.vaultwarden-backup-upload = {
    description = "Daily encrypted Vaultwarden backup to Syncthing and Google Drive";
    wantedBy = ["timers.target"];
    timerConfig = {
      OnCalendar = "*-*-* 04:30";
      Persistent = true;
      RandomizedDelaySec = "30m";
    };
  };

  systemd.services.vaultwarden-serve = {
    description = "Tailscale HTTPS for Vaultwarden";
    after = ["tailscaled.service" "vaultwarden.service"];
    wants = ["tailscaled.service" "vaultwarden.service"];
    wantedBy = ["multi-user.target"];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = "60s";
      ExecStartPre = "${config.services.tailscale.package}/bin/tailscale wait --timeout=45s";
      ExecStart = "${pkgs.util-linux}/bin/flock /run/tailscale-serve.lock ${config.services.tailscale.package}/bin/tailscale serve --bg --https=${toString httpsPort} --set-path=/ http://127.0.0.1:${toString backendPort}";
      Restart = "on-failure";
      RestartSec = "5s";
    };
  };

  services.nginx.virtualHosts.${domain} = {
    enableACME = true;
    forceSSL = true;
    listen = [
      {
        addr = lanAddress;
        port = 80;
      }
      {
        addr = "127.0.0.1";
        port = tlsPort;
        ssl = true;
        extraParameters = ["proxy_protocol"];
      }
    ];
    extraConfig = ''
      set_real_ip_from 127.0.0.1;
      real_ip_header proxy_protocol;
    '';
    locations."/" = {
      proxyPass = "http://127.0.0.1:${toString backendPort}";
      proxyWebsockets = true;
      extraConfig = "client_max_body_size 525m;";
    };
    # The admin panel is served only over tailscale serve.
    locations."/admin".return = "404";
  };
}
