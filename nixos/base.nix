{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.myModules.base;
  isFull = cfg.profile == "full";
in {
  options.myModules.base = {
    enable = lib.mkOption {
      default = true;
      type = lib.types.bool;
      description = "Enable shared NixOS system baseline configuration.";
    };
    profile = lib.mkOption {
      type = lib.types.enum ["minimal" "full"];
      default = "full";
      description = ''
        `minimal` provides universal host defaults (locale, keymap,
        NetworkManager, CA bundle, boot wait & dbus-broker fixes) without
        disabling the firewall or pulling in workstation audio, Bluetooth,
        container, or GPG hardware services. `full` enables the complete
        workstation baseline.
      '';
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      # Disabling these waits disables the stuck on boot up issue
      systemd.services.systemd-udev-settle.enable = false;
      systemd.services.NetworkManager-wait-online.enable = false;

      # nixpkgs' certifi bundles unfiltered cacert, so point requests at the system store.
      environment.variables.REQUESTS_CA_BUNDLE = config.security.pki.caBundle;

      networking.networkmanager.enable = true;

      # Keyboard/Keymap
      console.keyMap = "us";

      i18n = {
        defaultLocale = "en_US.UTF-8";
      };

      # User dbus-broker reloads can time out while the broker stays healthy and
      # notices service-file changes itself, which makes `nixos-rebuild switch`
      # report a failed user activation.
      systemd.user.services.dbus-broker = {
        reloadIfChanged = pkgs.lib.mkForce false;
        restartIfChanged = pkgs.lib.mkForce false;
        stopIfChanged = pkgs.lib.mkForce false;
      };

      nix.settings.trusted-users = lib.mkIf isFull (
        lib.unique (["imalison" "gitea-runner"] ++ lib.optional (config.myModules ? primaryUser) config.myModules.primaryUser)
      );
    }

    (lib.mkIf isFull {
      nixpkgs.config.permittedInsecurePackages = [
        "electron-12.2.3"
        "electron-19.1.9"
        "electron-32.3.3"
        "electron-39.8.10"
        "electron-41.10.6"
        "etcher"
        "nix-2.16.2"
        "openssl-1.0.2u"
        "openssl-1.1.1w"
        "pnpm-10.29.2"
      ];

      # Security
      programs.gnupg = {
        agent = {
          enable = true;
          enableSSHSupport = true;
        };
      };
      services.pcscd.enable = true;
      services.udev.packages = [pkgs.yubikey-personalization];

      # Networking
      environment.etc."ipsec.secrets".text = ''
        include ipsec.d/ipsec.nm-l2tp.secrets
      '';

      networking.firewall.enable = false;
      networking.nameservers = ["8.8.8.8" "8.8.4.4"];
      networking.networkmanager = {
        dns = "systemd-resolved";
        plugins = [pkgs.networkmanager-l2tp pkgs.networkmanager-openvpn];
        settings.main.rc-manager = "symlink";
      };
      networking.resolvconf.enable = false;
      services.resolved.enable = true;
      # LLMNR races MagicDNS for bare hostnames, and when it wins it returns
      # scope-less fe80:: addresses that can't be connected to. Avahi covers .local.
      services.resolved.settings.Resolve.LLMNR = false;
      services.mullvad-vpn.enable = false;

      # Mullvad's kill-switch outlives the daemon. With lockdown mode on, the daemon
      # applies a "Blocked. Blocking LAN" nftables policy at startup, and if it then
      # cannot resolve its own API it never leaves that state -- the block prevents
      # the DNS the daemon needs to lift the block. Past its start limit systemd
      # stops restarting it and the `mullvad` table is stranded, dropping all
      # traffic including LAN. It presents as broken DNS. Re-assert lockdown off
      # every time the daemon starts.
      systemd.services.mullvad-disable-lockdown = lib.mkIf config.services.mullvad-vpn.enable {
        description = "Force Mullvad lockdown mode off";
        after = ["mullvad-daemon.service"];
        requires = ["mullvad-daemon.service"];
        partOf = ["mullvad-daemon.service"];
        wantedBy = ["mullvad-daemon.service"];
        path = [pkgs.coreutils config.services.mullvad-vpn.package];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
        };
        # The daemon's management socket is not up the instant the unit starts.
        script = ''
          for _ in $(seq 1 60); do
            if mullvad lockdown-mode set off >/dev/null 2>&1; then
              exit 0
            fi
            sleep 2
          done
          echo "timed out waiting for the mullvad management interface" >&2
          exit 1
        '';
      };

      # Audio
      hardware.alsa.enablePersistence = true;
      security.rtkit.enable = true;
      services.pulseaudio.enable = false;
      services.pipewire = {
        enable = true;
        alsa.enable = true;
        alsa.support32Bit = true;
        jack.enable = true;
        pulse.enable = true;
        wireplumber.enable = true;
      };

      # Bluetooth
      hardware.bluetooth.enable = true;
      services.blueman.enable = true;

      # Printing
      # services.printing.enable = true;

      # Update timezone automatically
      # The tzupdate.timer handles triggering with OnStartupSec=30s delay.
      # We disable the service's direct WantedBy since network-online.target
      # is reached before network is actually online (because we disable
      # NetworkManager-wait-online.service to avoid boot hangs). Also disable
      # timer persistence so a missed hourly tick does not trigger an immediate
      # catch-up run at boot before networking has settled.
      services.tzupdate.enable = true;
      systemd.services.tzupdate.wantedBy = pkgs.lib.mkForce [];
      systemd.timers.tzupdate.timerConfig.Persistent = pkgs.lib.mkForce false;
      # tzupdate takes the first geolocation API to answer, so one bad provider
      # can flip the zone. Require agreement across providers instead.
      systemd.services.tzupdate.path = [pkgs.curl pkgs.jq];
      systemd.services.tzupdate.script = pkgs.lib.mkForce ''
        zoneinfo=${pkgs.tzdata}/share/zoneinfo
        current="$(timedatectl show -p Timezone --value)"
        query() { curl -fsS --max-time 10 "$1" 2>/dev/null | jq -r "$2 // empty" 2>/dev/null || true; }
        mapfile -t answers < <(
          {
            query https://ipinfo.io/json .timezone &
            query http://ip-api.com/json/ .timezone &
            query https://ipwho.is/ .timezone.id &
            query https://api.ipbase.com/v1/json/ .time_zone &
            query https://ipapi.co/json/ .timezone &
            wait
          } | while read -r tz; do
            if [[ $tz =~ ^[A-Za-z0-9_+-]+(/[A-Za-z0-9_+-]+)*$ && -f $zoneinfo/$tz ]]; then
              echo "$tz"
            fi
          done
        )
        echo "Provider answers: ''${answers[*]:-none}"
        if (( ''${#answers[@]} == 0 )); then
          echo "No usable answers; keeping '$current'"
          exit 0
        fi
        read -r count best < <(printf '%s\n' "''${answers[@]}" | sort | uniq -c | sort -rn | head -n1)
        if (( count < 2 || count * 2 <= ''${#answers[@]} )); then
          echo "No consensus; keeping '$current'"
        elif [[ $best != "$current" ]]; then
          echo "Setting timezone to '$best' ($count/''${#answers[@]} agree)"
          timedatectl set-timezone "$best"
        else
          echo "Timezone '$current' confirmed ($count/''${#answers[@]} agree)"
        fi
      '';

      # TODO: Add a comment explaining what this does.
      services.locate.enable = true;

      virtualisation.docker.enable = true;
      services.orca.enable = false;

      virtualisation.podman = {
        enable = true;
        autoPrune = {
          enable = true;
          dates = "daily";
          flags = ["--all"];
        };
      };

      hardware.keyboard.zsa.enable = true;

      # For supporting gnome stuff
      services.dbus.packages = [pkgs.gcr_3];

      programs.dconf.enable = true;
    })
  ]);
}
