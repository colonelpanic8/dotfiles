{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  builtinKeyboard = pkgs.writeShellApplication {
    name = "builtin-keyboard";
    text = ''
      case "''${1:-auto}" in
        on) inhibit=0 ;;
        off) inhibit=1 ;;
        auto)
          inhibit=0
          for dev in /sys/class/input/input*; do
            if [ "$(cat "$dev/id/vendor" 2>/dev/null)" = 16c0 ] &&
              [ "$(cat "$dev/id/product" 2>/dev/null)" = 27db ]; then
              inhibit=1
              break
            fi
          done
          ;;
        *)
          echo "usage: builtin-keyboard [on|off|auto]" >&2
          exit 2
          ;;
      esac

      for dev in /sys/class/input/input*; do
        case "$(cat "$dev/name" 2>/dev/null)" in
          "AT Translated Set 2 keyboard" | "ITE Tech. Inc. ITE Device(8258) Keyboard")
            echo "$inhibit" > "$dev/inhibited"
            ;;
        esac
      done
    '';
  };

  wifiWatchdog = pkgs.writeShellApplication {
    name = "wifi-watchdog";
    runtimeInputs = with pkgs; [coreutils gawk iproute2 iputils kmod networkmanager];
    text = ''
      iface=wlp4s0
      dir=/run/wifi-watchdog
      mkdir -p "$dir"

      healthy() {
        echo 0 > "$dir/fails"
        exit 0
      }

      nmcli -t -f DEVICE,STATE device | grep -qx "$iface:connected" || healthy
      gw=$(ip -4 route show default dev "$iface" | awk '{print $3; exit}')
      [ -n "$gw" ] || healthy
      ping -q -c 3 -W 2 -I "$iface" "$gw" > /dev/null && healthy

      fails=$(( $(cat "$dir/fails" 2>/dev/null || echo 0) + 1 ))
      echo "$fails" > "$dir/fails"
      echo "gateway $gw unreachable on $iface ($fails consecutive)"
      [ "$fails" -ge 3 ] || exit 0

      last=$(cat "$dir/last-reload" 2>/dev/null || echo 0)
      now=$(date +%s)
      if [ $((now - last)) -lt 600 ]; then
        echo "reloaded mt7921e $((now - last))s ago; waiting"
        exit 0
      fi

      echo "reloading mt7921e"
      echo "$now" > "$dir/last-reload"
      echo 0 > "$dir/fails"
      modprobe -r mt7921e
      modprobe mt7921e
    '';
  };
in {
  imports = [
    ../configuration.nix
    ../spannercg.nix
  ];

  myModules.tailscale.enrollment = "ivan";

  myModules.wyoming.enable = false;
  features.full.enable = true;

  nixpkgs.overlays = [
    (_final: prev: let
      stablePkgs = inputs.nixpkgs-stable.legacyPackages.${prev.stdenv.hostPlatform.system};
    in {
      shellcheck = stablePkgs.shellcheck;
      shellcheck-minimal = stablePkgs.shellcheck-minimal or stablePkgs.shellcheck;
    })
  ];

  environment.systemPackages = with pkgs; [
    android-studio
    builtinKeyboard
    perf
    zenmonitor
  ];

  # Inhibit the built-in keyboard while a MoErgo keyboard is connected.
  # keyd grabs every keyboard, so this has to happen below it, in the kernel.
  services.udev.extraRules = ''
    ACTION=="add|remove", SUBSYSTEM=="input", KERNEL=="input*", ENV{PRODUCT}=="*/16c0/27db/*|11/1/1/*|3/48d/c977/*", RUN+="${lib.getExe builtinKeyboard} auto"
  '';

  hardware.enableRedistributableFirmware = true;
  boot.kernelPackages = pkgs.linuxPackages_latest;

  boot.initrd.kernelModules = ["amdgpu"];
  boot.initrd.availableKernelModules = [
    "nvme"
    "xhci_pci"
    "usbhid"
    "usb_storage"
    "sd_mod"
    "rtsx_pci_sdmmc"
    "amdgpu"
  ];
  boot.kernelModules = ["kvm-amd"];
  boot.binfmt.emulatedSystems = ["aarch64-linux"];
  boot.extraModulePackages = [];
  # The MT7922 data path silently stalls (still associated, no traffic) until
  # reboot; ASPM L1 power saving is the usual culprit.
  boot.extraModprobeConfig = ''
    options mt7921e disable_aspm=1
  '';

  # NetworkManager does not recover from these stalls on its own.
  systemd.services.wifi-watchdog = {
    description = "Reload mt7921e when Wi-Fi is associated but the gateway is unreachable";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = lib.getExe wifiWatchdog;
    };
  };
  systemd.timers.wifi-watchdog = {
    wantedBy = ["timers.target"];
    timerConfig = {
      OnBootSec = "5min";
      OnUnitActiveSec = "1min";
    };
  };

  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.configurationLimit = 1;
  boot.loader.efi.canTouchEfiVariables = true;

  myModules.postgres.enable = true;
  myUsers.kat.apps.enable = true;
  myModules.hyprland.gaps.enable = false;
  networking.networkmanager.enable = true;
  services.libinput.enable = true;

  services.xserver = {
    enable = true;
    videoDrivers = ["amdgpu"];
  };

  fileSystems."/" = {
    device = "/dev/disk/by-uuid/cb96b029-df61-45d3-905b-a9435bf446df";
    fsType = "ext4";
  };

  fileSystems."/boot" = {
    device = "/dev/disk/by-uuid/1C5A-4FBB";
    fsType = "vfat";
  };

  swapDevices = [
    {
      device = "/swapfile";
      size = 16384;
    }
  ];

  networking.hostName = "jay-lenovo";
  myUsers.imalison.level = "full";
  myModules.hostIdentity = {
    emoticon = "💼";
    tmux.background = "#16a34a";
  };

  services.power-profiles-daemon.enable = false;
  services.tlp.enable = true;

  system.autoUpgrade = {
    enable = true;
    dates = "daily";
  };

  system.stateVersion = "23.05";

  home-manager.sharedModules = [
    {
      # Hyprland's automatic 1.6 makes this 340 mm panel ~10% larger than
      # strixi-minaj's 1.25; 1920x1200 logical is the closest integer match.
      services.kanshi.settings = lib.mkAfter [
        {
          profile.name = "internal-panel-only";
          profile.outputs = [
            {
              criteria = "eDP-2";
              status = "enable";
              mode = "2560x1600@165Hz";
              position = "0,0";
              scale = 1.333333;
            }
          ];
        }
      ];

      home.stateVersion = "23.05";
    }
  ];
}
