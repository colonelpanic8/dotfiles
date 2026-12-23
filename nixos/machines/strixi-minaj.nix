{
  config,
  lib,
  pkgs,
  inputs,
  ...
}: let
  builtInAudioCard = "alsa_card.pci-0000_00_1f.3";
  builtInAudioDuplexProfile = "output:analog-stereo+input:analog-stereo";
  setBuiltInAudioDuplexProfile = pkgs.writeShellScript "set-built-in-audio-duplex-profile" ''
    attempts=0
    while [ "$attempts" -lt 120 ]; do
      if ${pkgs.pulseaudio}/bin/pactl set-card-profile ${builtInAudioCard} ${builtInAudioDuplexProfile}; then
        exit 0
      fi
      attempts=$((attempts + 1))
      sleep 0.25
    done

    ${pkgs.pulseaudio}/bin/pactl set-card-profile ${builtInAudioCard} ${builtInAudioDuplexProfile}
  '';
  makeRaplPackageEnergyReadable = pkgs.writeShellScript "make-rapl-package-energy-readable" ''
    for domain in /sys/devices/virtual/powercap/intel-rapl/intel-rapl:*; do
      if [ -f "$domain/name" ] && [ -f "$domain/energy_uj" ]; then
        case "$(< "$domain/name")" in
          package-*)
            ${pkgs.coreutils}/bin/chgrp users "$domain/energy_uj"
            ${pkgs.coreutils}/bin/chmod 0440 "$domain/energy_uj"
            ;;
        esac
      fi
    done
  '';
  gpuMode = pkgs.writeShellApplication {
    name = "gpu-mode";
    runtimeInputs = [pkgs.coreutils pkgs.supergfxctl pkgs.systemd];
    text = ''
      usage() {
        cat <<'EOF'
      Usage:
        gpu-mode status
        gpu-mode hybrid [--reboot]
        gpu-mode nvidia [--reboot]

      Hybrid renders displays on Intel while keeping NVIDIA available for
      compute and explicit render offload. NVIDIA selects the hardware MUX.
      EOF
      }

      show_status() {
        mux_state="unknown"
        if [[ -r /sys/devices/platform/asus-nb-wmi/gpu_mux_mode ]]; then
          case "$(< /sys/devices/platform/asus-nb-wmi/gpu_mux_mode)" in
            0) mux_state="nvidia" ;;
            1) mux_state="hybrid" ;;
          esac
        fi

        printf 'Configured mode: '
        supergfxctl --get
        printf 'Hardware MUX: %s\n' "$mux_state"
      }

      requested="''${1:-status}"
      reboot_after=0
      if [[ "''${2:-}" == "--reboot" ]]; then
        reboot_after=1
      elif [[ -n "''${2:-}" ]]; then
        usage >&2
        exit 2
      fi

      case "$requested" in
        status)
          [[ $# -eq 0 || $# -eq 1 ]] || {
            usage >&2
            exit 2
          }
          show_status
          exit 0
          ;;
        hybrid)
          mode=Hybrid
          ;;
        nvidia|dgpu|dedicated)
          mode=AsusMuxDgpu
          ;;
        -h|--help|help)
          usage
          exit 0
          ;;
        *)
          usage >&2
          exit 2
          ;;
      esac

      supergfxctl --mode "$mode"

      if [[ "$reboot_after" -eq 1 ]]; then
        systemctl reboot
      else
        echo "GPU mode set to $mode; reboot to apply the hardware MUX change."
      fi
    '';
  };
in {
  imports = [
    ../configuration.nix
    inputs.grub2-themes.nixosModules.default
    inputs.nixos-hardware.nixosModules.asus-rog-strix-g834jzr
  ];

  myModules.tailscale.enrollment = "ivan";

  myModules.base.enable = true;
  myModules.cache-server = {
    enable = true;
    port = 3090;
  };
  myModules.desktop.enable = true;
  myModules.xmonad.enable = true;
  myModules.riverXmonad.enable = true;
  myModules.extra.enable = false;
  myModules.code.enable = true;
  myModules.games.enable = false;
  myModules.syncthing.enable = true;
  myModules.fonts.enable = true;
  myModules.gitea-runner.enable = true;
  myModules.cache.monitorPeers = true;
  age.secrets.gitea-runner-token.file = lib.mkForce ../secrets/gitea-runner-token.strixi-minaj.age;
  age.secrets.gitea-runner-railbird-token = {
    file = ../secrets/gitea-runner-token.strixi-minaj-railbird.age;
    group = "docker";
  };
  services.gitea-actions-runner.instances.nix = {
    labels = lib.mkForce ["nixos-x86_64-linux:host"];
    settings.runner.capacity = lib.mkForce 1;
  };
  services.gitea-actions-runner.instances.railbird = let
    dir = "/var/lib/gitea-runner/railbird";
  in {
    enable = true;
    name = "${config.networking.hostName}-railbird";
    url = "https://dev.railbird.ai";
    tokenFile = config.age.secrets.gitea-runner-railbird-token.path;
    labels = ["nixos-x86_64-linux:host"];
    hostPackages = config.services.gitea-actions-runner.instances.nix.hostPackages;
    settings = {
      runner.capacity = 1;
      cache.enabled = true;
      container = {
        workdir_parent = "${dir}/workspace";
        options = "--shm-size=2g";
      };
      host.workdir_parent = "${dir}/action-cache-dir";
    };
  };
  # Both runners share one cgroup slice so their combined RAM/CPU footprint
  # stays bounded on this 30 GiB / 24-thread desktop even when both are busy.
  systemd.slices.gitea-runner = {
    description = "Gitea Actions Runners";
    sliceConfig = {
      MemoryHigh = "18G";
      MemoryMax = "22G";
      MemorySwapMax = "8G";
      CPUQuota = "1600%";
      CPUWeight = 25;
      IOWeight = 25;
      ManagedOOMMemoryPressure = "kill";
    };
  };
  systemd.services.gitea-runner-nix = {
    restartIfChanged = false;
    serviceConfig = {
      Slice = "gitea-runner.slice";
      ExecPaths = ["/var/lib/gitea-runner"];
      Nice = 10;
      IOSchedulingClass = "best-effort";
      IOSchedulingPriority = 6;
      CPUQuota = "1200%";
      MemoryHigh = "13G";
      MemoryMax = "16G";
      MemorySwapMax = "6G";
    };
  };
  systemd.services.gitea-runner-railbird = {
    restartIfChanged = false;
    serviceConfig = {
      Slice = "gitea-runner.slice";
      ExecPaths = ["/var/lib/gitea-runner"];
      Nice = 10;
      IOSchedulingClass = "best-effort";
      IOSchedulingPriority = 6;
      CPUQuota = "1200%";
      MemoryHigh = "10G";
      MemoryMax = "14G";
      MemorySwapMax = "4G";
    };
  };
  myModules.nvidia.enable = true;
  myModules.electron.enable = true;
  myModules.wyoming.enable = false;
  myModules.voxtype = {
    enable = true;
    onDemandLoading = true;
    gpuIsolation = true;
    gpuDevice = 1;
  };
  myModules."keepbook-sync".enable = true;

  hardware.enableRedistributableFirmware = true;

  services.pipewire.wireplumber.extraConfig."51-strixi-built-in-audio-duplex" = {
    "monitor.alsa.rules" = [
      {
        matches = [
          {
            "device.name" = builtInAudioCard;
          }
        ];
        actions.update-props = {
          "device.profile" = builtInAudioDuplexProfile;
        };
      }
      # Avoid pops from repeatedly power-cycling the codec and smart amps.
      {
        matches = [
          {
            "node.name" = "alsa_output.pci-0000_00_1f.3.analog-stereo";
          }
        ];
        actions.update-props = {
          "session.suspend-timeout-seconds" = 0;
        };
      }
    ];
  };

  systemd.user.services.set-built-in-audio-duplex-profile = {
    description = "Enable the built-in audio input profile";
    wantedBy = ["default.target"];
    wants = ["pipewire-pulse.service" "wireplumber.service"];
    after = ["pipewire-pulse.service" "wireplumber.service"];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = setBuiltInAudioDuplexProfile;
    };
  };

  systemd.services.rapl-package-energy-readable = {
    description = "Allow local users to read the CPU package RAPL energy counter";
    wantedBy = ["multi-user.target"];
    after = ["systemd-modules-load.service"];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = makeRaplPackageEnergyReadable;
      RemainAfterExit = true;
    };
  };

  # nixpkgs.config.cudaSupport = true;

  myModules.bootloaders.systemdBoot.enable = false;
  myModules.bootloaders.grub = {
    enable = true;
    configurationLimit = 5;
    gfxmode = "2560x1600,auto";
  };
  boot.loader.grub2-theme = {
    enable = true;
    theme = "whitesur";
    icon = "whitesur";
    screen = "2k";
    customResolution = "2560x1600";
  };

  environment.systemPackages = with pkgs; [
    android-studio
    gpuMode
    gimp
    inkscape
  ];

  services.synergy.server = {
    enable = true;
    autoStart = true;
    configFile = ../../dotfiles/synergy.conf;
  };

  services.matter-server = {
    enable = false;
    logLevel = "debug";
    extraArgs = ["--bluetooth-adapter=0" "--enable-test-net-dcl"];
  };

  programs.virt-manager.enable = true;
  virtualisation.libvirtd.enable = true;
  virtualisation.spiceUSBRedirection.enable = true;
  systemd.services.virt-secret-init-encryption.serviceConfig.ExecStart = lib.mkForce [
    ""
    "${pkgs.runtimeShell} -c 'umask 0077 && (dd if=/dev/random status=none bs=32 count=1 | systemd-creds encrypt --name=secrets-encryption-key - /var/lib/libvirt/secrets/secrets-encryption-key)'"
  ];

  services.xserver.dpi = 96;
  # linuxPackages_latest (6.19) currently fails to build nvidia-open.
  # Keep this host on the default kernel packages until the driver catches up.
  boot.kernelPackages = pkgs.linuxPackages;
  # Prefer the current production driver over the older beta pin. The 595.45
  # beta has a runtime-resume GSP failure on this hybrid Ada laptop; 595.84 also
  # includes subsequent dynamic-power fixes.
  hardware.nvidia.package = config.boot.kernelPackages.nvidiaPackages.production;
  boot.initrd.availableKernelModules = ["vmd" "xhci_pci" "thunderbolt" "nvme" "usbhid" "usb_storage" "sd_mod"];
  boot.initrd.kernelModules = ["nvidia" "nvidia_drm" "nvidia_uvm" "nvidia_modeset"];
  boot.kernelModules = ["kvm-intel"];
  boot.extraModulePackages = [];
  # Work around NVIDIA open-kernel-modules #1064: runtime D3/GC6 resume can
  # leave GSP heartbeat state at zero and flood the kernel log. This keeps the
  # dGPU in D0, trading idle/battery power for reliable GPU availability.
  boot.extraModprobeConfig = lib.mkAfter ''
    options nvidia NVreg_DynamicPowerManagement=0x00
  '';
  hardware.nvidia.powerManagement.enable = true;
  # Dynamic Boost requires nvidia-powerd and conflicts with the forced D0
  # configuration above, which is needed to avoid this laptop's GSP resume
  # failures. Keep the daemon disabled so `just switch` does not fail when it
  # cannot allocate a GPU device handle.
  hardware.nvidia.dynamicBoost.enable = false;
  # In Hybrid mode Hyprland renders on Intel while NVIDIA stays available for
  # compute and explicit render offload. The hardware MUX can still select a
  # fully NVIDIA-driven display path after a reboot.
  hardware.nvidia.prime.offload.enable = lib.mkForce true;
  hardware.nvidia.prime.offload.enableOffloadCmd = true;
  hardware.nvidia.prime.sync.enable = lib.mkForce false;
  services.asusd.enable = true;
  # Leave settings unmanaged so supergfxd can persist gpu-mode selections in
  # its mutable /etc/supergfxd.conf instead of fighting a Nix store symlink.
  services.supergfxd.enable = true;
  services.power-profiles-daemon.enable = false;
  services.tlp.enable = false;

  fileSystems."/" = {
    device = "/dev/disk/by-uuid/fc06a54c-cc45-423a-914b-8dfcb5939106";
    fsType = "ext4";
  };

  fileSystems."/boot" = {
    device = "/dev/disk/by-uuid/B28A-829A";
    fsType = "vfat";
  };

  swapDevices = [
    {device = "/dev/disk/by-uuid/27f277a0-b552-43a0-904d-625e48922bb9";}
    {
      device = "/swapfile";
      size = 16384;
    } # size is in MiB (adds 16 GiB)
  ];

  networking.hostName = "strixi-minaj";
  myUsers.imalison.level = "full";
  myModules.hostIdentity = {
    emoticon = "👩🏿";
    tmux.background = "#ea580c";
  };

  powerManagement.cpuFreqGovernor = lib.mkDefault "performance";
  hardware.cpu.intel.updateMicrocode = lib.mkDefault true;

  home-manager.sharedModules = [
    {
      services.kanshi.settings = lib.mkAfter [
        {
          profile.name = "internal-only";
          profile.outputs = [
            {
              criteria = "eDP-1";
              status = "enable";
              mode = "2560x1600@240Hz";
              position = "0,0";
              scale = 1.25;
            }
            {
              criteria = "Microstep MPG341CX OLED Unknown";
              status = "disable";
            }
          ];
        }
        {
          profile.name = "internal-panel-only";
          profile.outputs = [
            {
              criteria = "eDP-1";
              status = "enable";
              mode = "2560x1600@240Hz";
              position = "0,0";
              scale = 1.25;
            }
          ];
        }
      ];

      home.stateVersion = "23.05";
    }
  ];

  system.autoUpgrade = {
    enable = true;
    # Upgrade once overnight instead of interrupting work throughout the day.
    dates = "*-*-* 03:00:00";
  };

  nix.gc = {
    automatic = true;
    dates = "daily";
    options = "--delete-older-than 7d";
  };
  nix.settings = {
    auto-optimise-store = true;
    min-free = 40 * 1024 * 1024 * 1024;
    max-free = 100 * 1024 * 1024 * 1024;
  };

  system.stateVersion = "23.05";
}
