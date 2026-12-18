{
  config,
  inputs,
  lib,
  modulesPath,
  pkgs,
  ...
}: let
  wifiWatchdog = pkgs.writeShellApplication {
    name = "marquee-wifi-watchdog";
    runtimeInputs = with pkgs; [coreutils gawk gnugrep iproute2 iputils kmod networkmanager systemd];
    text = ''
      iface=wlan0
      conn="estudio studios"
      dir=/run/wifi-watchdog
      mkdir -p "$dir"

      healthy() {
        echo 0 > "$dir/fails"
        exit 0
      }

      if [ ! -f /run/NetworkManager/system-connections/estudio-studios.nmconnection ]; then
        systemctl start NetworkManager-ensure-profiles.service || true
      fi

      if [ "$(nmcli -t -f WIFI general 2>/dev/null || true)" = "disabled" ]; then
        echo "Wi-Fi radio disabled; re-enabling"
        nmcli radio wifi on || true
      fi

      state=$(nmcli -t -f DEVICE,STATE device 2>/dev/null | awk -F: -v dev="$iface" '$1 == dev {print $2; exit}')

      if [ "$state" = "connected" ]; then
        gw=$(ip -4 route show default dev "$iface" | awk '{print $3; exit}')
        if [ -n "$gw" ] && ping -q -c 3 -W 2 -I "$iface" "$gw" >/dev/null 2>&1; then
          healthy
        fi
        fails=$(( $(cat "$dir/fails" 2>/dev/null || echo 0) + 1 ))
        echo "$fails" > "$dir/fails"
        echo "$iface connected but gateway ''${gw:-<none>} unreachable ($fails consecutive)"
        [ "$fails" -ge 3 ] || exit 0
      elif [[ "$state" == connecting* ]]; then
        fails=$(( $(cat "$dir/fails" 2>/dev/null || echo 0) + 1 ))
        echo "$fails" > "$dir/fails"
        echo "$iface stuck in state '$state' ($fails consecutive)"
        [ "$fails" -ge 3 ] || exit 0
      else
        fails=$(( $(cat "$dir/fails" 2>/dev/null || echo 0) + 1 ))
        echo "$fails" > "$dir/fails"
        echo "$iface state is ''${state:-missing} ($fails consecutive)"
      fi

      if ! ip link show dev "$iface" >/dev/null 2>&1; then
        last=$(cat "$dir/last-reload" 2>/dev/null || echo 0)
        now=$(date +%s)
        if [ $((now - last)) -ge 600 ]; then
          echo "$now" > "$dir/last-reload"
          echo "$iface missing; reloading brcmfmac"
          modprobe -r brcmfmac brcmutil || true
          sleep 2
          modprobe brcmfmac || true
          sleep 3
        fi
      fi

      # Explicit `nmcli connection up` clears any NM autoconnect-blocked state (e.g. no-secrets).
      nmcli device wifi rescan ifname "$iface" >/dev/null 2>&1 || true
      if nmcli --wait 25 connection up "$conn"; then
        echo "Reconnected '$conn' on $iface"
        healthy
      fi

      if [ "$fails" -ge 5 ]; then
        last=$(cat "$dir/last-restart" 2>/dev/null || echo 0)
        now=$(date +%s)
        if [ $((now - last)) -ge 600 ]; then
          echo "$now" > "$dir/last-restart"
          if nmcli -t -f DEVICE,STATE device 2>/dev/null | grep -qx "end0:connected"; then
            echo "Ethernet is active; restarting only wpa_supplicant after $fails Wi-Fi failures"
            systemctl restart wpa_supplicant.service || true
          else
            echo "Restarting wpa_supplicant and NetworkManager after $fails Wi-Fi failures"
            systemctl restart wpa_supplicant.service NetworkManager.service || true
            systemctl start NetworkManager-ensure-profiles.service || true
          fi
        fi
      fi
    '';
  };
in {
  imports = [
    "${modulesPath}/installer/sd-card/sd-image-aarch64.nix"
    inputs.nixos-hardware.nixosModules.raspberry-pi-4
    ../../profiles/minimal.nix
    ../../users/imalison
    ../../users/connor
    ../../fonts.nix
    ../../dux/shell.nix
    ../../marquee.nix
    ../../remote-hyprland.nix
    ../../tailscale.nix
  ];

  networking.hostName = "marquee";
  nixpkgs.hostPlatform = "aarch64-linux";
  system.stateVersion = "26.11";

  # The pinned board module defaults to linux_rpi4, removed from nixpkgs.
  boot.kernelPackages = pkgs.linuxPackages;
  boot.loader.generic-extlinux-compatible.useGenerationDeviceTree = false;
  hardware.deviceTree.enable = false;
  # Keep the firmware's DT fixups, including /system/linux,revision.
  # The firmware config is copied from a read-only Nix store path.
  sdImage.populateFirmwareCommands = lib.mkAfter ''
    chmod u+w firmware/config.txt
    printf '\n[all]\ndtparam=audio=off\n' >> firmware/config.txt
  '';
  boot.blacklistedKernelModules = ["snd_bcm2835"];
  # Virtual KMS DRM device so headless Hyprland has an allocator without HDMI.
  boot.kernelModules = ["vkms"];
  # Keep STRICT_DEVMEM protection for RAM, but allow the controller's
  # /dev/mem mappings of GPIO, timer, PWM and clock I/O registers.
  # Set the US Wi-Fi regulatory domain so 5 GHz channels (e.g. ch 149) work on Pi 4.
  boot.kernelParams = ["iomem=relaxed" "isolcpus=3" "cfg80211.ieee80211_regdom=US"];

  image.baseName = "marquee-nixos-aarch64";
  hardware.enableAllHardware = lib.mkForce false;
  hardware.graphics.enable = true;
  boot.initrd.availableKernelModules = ["mmc_block" "sdhci_iproc"];
  boot.supportedFilesystems = lib.mkForce ["ext4" "vfat"];
  fileSystems."/".options = ["noatime"];
  boot.tmp.useTmpfs = true;
  services.journald.settings.Journal = {
    Storage = "persistent";
    SystemMaxUse = "100M";
  };

  services.openssh.settings.PermitRootLogin = "no";

  # Provision a root-only (0400) Tailscale auth key at this runtime path on the
  # SD card image so first boot enrolls without storing secrets in git or /nix/store.
  myModules.tailscale = {
    enrollment = "marquee";
    enrollmentProfiles.marquee = {
      authKeyFile = "/var/lib/tailscale-enrollment/authkey";
      operator = "imalison";
    };
  };

  # Headless Hyprland + wayvnc + Dux Shell accessible over Tailscale on TCP 5900.
  # Uses stock nixpkgs Hyprland on aarch64 rather than the workstation GCC-16 build.
  # With nested = false, Hyprland updates the user session environment so
  # dms.service starts automatically without a duplicate remote-hyprland-shell unit.
  myModules.fonts = {
    enable = true;
    profile = "minimal";
  };
  myModules.dux-shell.enable = true;
  myModules.remote-hyprland = {
    enable = true;
    nested = false;
    autoStart = true;
    bindAddress = "0.0.0.0";
    configFile = "/home/imalison/.config/hypr/hyprland.lua";
  };

  environment.systemPackages = with pkgs; [
    gcc
    ghostty
    gnumake
    iw
    parted
    pciutils
    rofi
    usbutils
    wl-clipboard
  ];

  # Declarative Wi-Fi profile for Estudio Studios with the PSK encrypted solely
  # to marquee's host key, plus Pi 4 brcmfmac stability fixes and a reconnect watchdog.
  age.secrets.estudio-studios-wifi.file = ../../secrets/estudio-studios-wifi.marquee.age;
  networking.networkmanager = {
    wifi = {
      # BCM43455 (brcmfmac) on Pi 4 is prone to stalls and auth glitches with
      # power saving or randomized scan MAC addresses enabled.
      powersave = false;
      scanRandMacAddress = false;
    };
    ensureProfiles = {
      environmentFiles = [config.age.secrets.estudio-studios-wifi.path];
      profiles.estudio-studios = {
        connection = {
          id = "estudio studios";
          uuid = "96ec04c5-cc04-4a74-9903-be23e232a5e3";
          type = "wifi";
          autoconnect = true;
          autoconnect-priority = 10;
          # Retry indefinitely instead of blocking autoconnect after 4 failures.
          autoconnect-retries = 0;
        };
        wifi = {
          mode = "infrastructure";
          ssid = "estudio studios";
          powersave = 2;
        };
        wifi-security = {
          key-mgmt = "wpa-psk";
          # Disable PMF (1): brcmfmac times out against WPA2/WPA3 transition APs otherwise.
          pmf = 1;
          psk = "$ESTUDIO_STUDIOS_PSK";
        };
        ipv4 = {
          method = "auto";
          # Don't settle for an IPv6 link-local-only "connected" state if DHCP isn't ready yet.
          may-fail = false;
        };
        ipv6 = {
          addr-gen-mode = "default";
          method = "auto";
        };
      };
    };
  };

  systemd.services.wifi-watchdog = {
    description = "Verify Wi-Fi connectivity and recover wlan0 on marquee";
    after = ["NetworkManager.service" "NetworkManager-ensure-profiles.service"];
    wants = ["NetworkManager.service"];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = lib.getExe wifiWatchdog;
    };
  };

  systemd.timers.wifi-watchdog = {
    description = "Periodically verify and recover Wi-Fi connectivity on marquee";
    wantedBy = ["timers.target"];
    timerConfig = {
      OnBootSec = "60s";
      OnUnitActiveSec = "60s";
      AccuracySec = "10s";
    };
  };

  users.mutableUsers = false;
  # Hashed login password; the Dux lock screen authenticates against it.
  age.secrets.imalison-password.file = ../../secrets/imalison-password.marquee.age;
  users.users.imalison.hashedPasswordFile = config.age.secrets.imalison-password.path;
  security.sudo.wheelNeedsPassword = false;

  myUsers.imalison = {
    enable = true;
    level = "dotfiles";
    profile = "minimal";
  };
  myUsers.connor = {
    enable = true;
    level = "access";
  };

  home-manager.users.imalison.home.stateVersion = "26.11";
}
