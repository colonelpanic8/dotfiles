{
  config,
  lib,
  pkgs,
  inputs,
  ...
}: let
  wayvncShare = pkgs.writeShellScript "wayvnc-share" ''
    set -euo pipefail

    # Log in with the account password. Tailscale already encrypts the link,
    # so relax_encryption only adds Apple DH for macOS Screen Sharing.
    config_file="$XDG_RUNTIME_DIR/wayvnc-share.conf"
    cat > "$config_file" <<EOF
    enable_auth=true
    enable_pam=true
    relax_encryption=true
    EOF

    tailscale_ip="$(${config.services.tailscale.package}/bin/tailscale ip -4)"
    exec ${pkgs.wayvnc}/bin/wayvnc --config="$config_file" --log-level=info "$tailscale_ip" 5900
  '';
  tankFs = device: {
    inherit device;
    fsType = "zfs";
    options = ["nofail"];
  };
  diskAlertsTopic = "jimi-disk-alerts-f010db69";
  smartdNtfy = pkgs.writeShellScript "smartd-ntfy" ''
    exec ${pkgs.curl}/bin/curl -fsS -H "Title: $SMARTD_SUBJECT" -H "Priority: high" -H "Tags: warning" \
      -d "$SMARTD_FULLMESSAGE" http://localhost:2586/${diskAlertsTopic}
  '';
  # Alerts once per escalation (low, then critical) and again after recovery.
  rootSpaceAlert = pkgs.writeShellScript "root-space-alert" ''
    set -euo pipefail
    avail_gib=$(( $(${pkgs.coreutils}/bin/df --output=avail -B1 / | ${pkgs.coreutils}/bin/tail -1) / 1073741824 ))
    level=0
    if [ "$avail_gib" -lt 25 ]; then level=2; elif [ "$avail_gib" -lt 75 ]; then level=1; fi
    state="$RUNTIME_DIRECTORY/level"
    previous=$(cat "$state" 2>/dev/null || echo 0)
    echo "$level" > "$state"
    [ "$level" -gt "$previous" ] || exit 0
    priority=high
    [ "$level" -eq 2 ] && priority=urgent
    ${pkgs.curl}/bin/curl -fsS -H "Title: jimi-hendnix / is low on space" -H "Priority: $priority" -H "Tags: warning" \
      -d "$avail_gib GiB free on /. Writes start failing (truncated logs, transcripts, SQLite errors) when it fills." \
      http://localhost:2586/${diskAlertsTopic}
  '';
  # OpenZFS master, pinned: releases lag new kernels by weeks. Bump rev, hash
  # and kernelMaxSupportedMajorMinor (Linux-Maximum in the source's META) together.
  zfsDev = {
    kernelModuleAttribute = "zfs_unstable";
    kernelMinSupportedMajorMinor = "4.18";
    kernelMaxSupportedMajorMinor = "7.3";
    version = "2.4.99-unstable-2026-11-03";
    rev = "2d1eb9281af853d208e104915c1ed9f2f1a23e79";
    hash = "sha256-YL3qZ7nVF7wnMd67FDpqyFqmeltaqdmaVRYnOOAnVOM=";
    tests = {};
  };
  zfsGeneric = import "${pkgs.path}/pkgs/os-specific/linux/zfs/generic.nix";
  # nixpkgs' postPatch targets 2.4.x: master folded libshare into libzfs and
  # mounts snapshots in-kernel, leaving no mount-helper path to patch.
  zfsDevBuild = callPackage: args:
    (callPackage zfsGeneric args zfsDev).overrideAttrs (old: {
      postPatch =
        builtins.replaceStrings
        [
          "substituteInPlace ./module/os/linux/zfs/zfs_ctldir.c"
          "./lib/libshare/os/linux/nfs.c"
          "./lib/libshare/smb.h"
        ]
        [
          "true"
          "./lib/libzfs/os/linux/libzfs_share_nfs.c"
          "./lib/libzfs/libzfs_share.h"
        ]
        old.postPatch;
    });

  # Newest kernel the pinned ZFS supports, so a new kernel release waits for a
  # ZFS bump instead of breaking the build.
  zfsKernelPackages = let
    versionOf = name: lib.concatStringsSep "." (lib.drop 1 (lib.splitString "_" name));
    supported =
      lib.filter (
        name:
          builtins.match "linux_[0-9]+_[0-9]+" name
          != null
          && lib.versionAtLeast zfsDev.kernelMaxSupportedMajorMinor (versionOf name)
      )
      (builtins.attrNames pkgs.linuxKernel.packages);
  in
    pkgs.linuxKernel.packages.${lib.last (lib.sort (a: b: lib.versionOlder (versionOf a) (versionOf b)) supported)};
in {
  imports = [
    ../configuration.nix
    ../nixified.ai.nix
    ../vaultwarden-jimi.nix
    ../t3code-malisonlaptop-jimi.nix
    ../simlock-jimi.nix
    ../rocket-sense-jimi.nix
    ../dominion-arena-jimi.nix
    ../brass-token-era-jimi.nix
  ];

  myModules.tailscale.enrollment = "ivan";

  services.macos-ventura = {
    enable = false;
    openFirewall = true;
    vncListenAddr = "0.0.0.0";
  };

  features.full.enable = true;
  nix.gc = {
    automatic = true;
    dates = "daily";
    options = "--delete-older-than 7d";
  };
  nix.settings = {
    auto-optimise-store = true;
    # GC mid-build instead of filling / (it hit 100% on 2026-11-11 and 2026-11-24).
    min-free = 50 * 1024 * 1024 * 1024;
    max-free = 150 * 1024 * 1024 * 1024;
  };
  myModules.taffybar.aiUsageMode = "both";
  myModules.cache-server = {
    enable = true;
    port = 3090;
  };
  myModules.gitea-runner.enable = false;
  myModules.vscode.enable = true;
  myModules.games.enable = lib.mkForce true;
  myUsers.kat.apps.enable = true;
  myModules.ntfy.enable = true;
  myModules.nvidia.enable = true;
  myModules.nixified-ai = {
    enable = true;
    modelsDir = "/srv/comfyui-models";
  };
  myModules.hyprland.ultrawideRefreshRate = 99.98;
  environment.systemPackages = [pkgs.telegram-desktop pkgs.vassal pkgs.wayvnc];
  security.pam.services.wayvnc = {};

  # Share the active Hyprland desktop only on this host's Tailscale address.
  systemd.user.services.wayvnc-share = {
    description = "Share the active Hyprland session over Tailscale VNC";
    wantedBy = ["graphical-session.target"];
    partOf = ["graphical-session.target"];
    after = ["graphical-session.target"];
    serviceConfig = {
      ExecStart = "${wayvncShare}";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };

  myModules.railbird-k3s = {
    enable = false;
    serverAddr = "https://dev.railbird.ai:6443";
  };
  services.k3s.enable = lib.mkForce false;

  networking.hostName = "jimi-hendnix";
  myUsers.imalison.level = "full";

  # Let Wine threads launched by imalison's user manager or login sessions raise priority.
  systemd.packages = [
    (pkgs.writeTextDir "lib/systemd/system/user@1000.service.d/50-nice.conf" ''
      [Service]
      LimitNICE=-10
    '')
  ];
  security.pam.loginLimits = [
    {
      domain = "imalison";
      type = "-";
      item = "nice";
      value = "-10";
    }
  ];

  home-manager.users.imalison.myModules.googleWorkspaceMcp.hostServer = true;
  networking.networkmanager.wifi.powersave = false;
  myModules.hostIdentity = {
    emoticon = "🐩";
    tmux.background = "#db2777";
  };

  hardware.enableRedistributableFirmware = true;
  boot.kernelPackages = zfsKernelPackages.extend (self: super: {
    zfs_unstable = zfsDevBuild self.callPackage {
      configFile = "kernel";
      inherit (self) kernel;
    };
    # v4l2loopback 0.15.4 installs depmod indexes that collide with the kernel's.
    v4l2loopback = super.v4l2loopback.overrideAttrs (old: {
      postInstall =
        (old.postInstall or "")
        + ''
          rm -f $out/lib/modules/*/modules.*
        '';
    });
  });
  boot.initrd.availableKernelModules = ["xhci_pci" "ahci" "nvme" "usbhid" "usb_storage" "sd_mod"];
  boot.initrd.kernelModules = [];
  # ntsync: Wine 11 handles NT sync objects in the kernel instead of wineserver.
  boot.kernelModules = ["kvm-intel" "ntsync"];
  boot.extraModulePackages = [];
  boot.loader.systemd-boot.enable = true;

  hardware.nvidia.modesetting.enable = true;
  hardware.nvidia.moduleParams.nvidia = {
    NVreg_EnableResizableBar = 1;
    # Desktop RTX 3090: stay in D0 instead of risking GSP runtime-D3 transitions.
    NVreg_DynamicPowerManagement = 0;
  };
  # 620.85.02 hit an Xid 13 -> Xid 62 (PMU halt) -> Xid 120 (GSP misaligned load)
  # wedge on its first boot here. Match ryzen-shine's new_feature branch (615.x),
  # which has been Xid/GSP-crash-free on Linux 7.3.
  hardware.nvidia.package = config.boot.kernelPackages.nvidiaPackages.new_feature;

  # This also enables v4l2loopback
  programs.droidcam.enable = true;

  fileSystems."/" = {
    device = "/dev/disk/by-uuid/31030df2-0431-4309-88f0-5110205397a3";
    fsType = "ext4";
  };

  fileSystems."/boot" = {
    device = "/dev/disk/by-uuid/30D8-975B";
    fsType = "vfat";
  };

  # Data-only ZFS pool; boot never needs it. tank stripes the Intel 660p
  # (nvme1n1p2) with a mirror of the Samsung 850/840 EVO SATA SSDs.
  boot.supportedFilesystems.zfs = true;
  boot.zfs.extraPools = ["tank"];
  boot.zfs.package = zfsDevBuild pkgs.callPackage {configFile = "user";};
  networking.hostId = "02ad6f98";
  boot.kernelParams = ["zfs.zfs_arc_max=4294967296"];
  services.zfs.autoScrub.enable = true;

  # Pool faults and failing-disk warnings go to the local ntfy (myModules.ntfy).
  services.zfs.zed.settings = {
    ZED_NTFY_URL = "http://localhost:2586";
    ZED_NTFY_TOPIC = diskAlertsTopic;
    ZED_NOTIFY_VERBOSE = true;
  };
  services.smartd = {
    enable = true;
    notifications.wall.enable = false;
    defaults.monitored = "-a -n standby -s (S/../.././02|L/../../6/03) -m <nomailer> -M exec ${smartdNtfy}";
  };

  systemd.services.root-space-alert = {
    description = "Alert via ntfy when / runs low on space";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = rootSpaceAlert;
      DynamicUser = true;
      RuntimeDirectory = "root-space-alert";
      RuntimeDirectoryPreserve = true;
    };
  };
  systemd.timers.root-space-alert = {
    wantedBy = ["timers.target"];
    timerConfig = {
      OnBootSec = "2min";
      OnUnitActiveSec = "5min";
    };
  };

  fileSystems."/home/kat/Downloads" = {
    device = "tank/kat-downloads";
    fsType = "zfs";
    options = ["nofail"];
  };

  # Regenerable build caches live on tank (sync=disabled) to spare the root SSD.
  fileSystems."/home/imalison/.cargo/build" = {
    device = "tank/cache/cargo-build";
    fsType = "zfs";
    options = ["nofail"];
  };

  fileSystems."/home/imalison/.gradle" = {
    device = "tank/cache/gradle";
    fsType = "zfs";
    options = ["nofail"];
  };

  # Bulk home data moved off the root SSD. tank/cache is sync=disabled
  # (regenerable); tank/data and tank/work keep default sync.
  fileSystems."/home/imalison/.android" = tankFs "tank/cache/android";
  fileSystems."/home/imalison/.rustup" = tankFs "tank/cache/rustup";
  fileSystems."/home/imalison/.cache/railbird-vision" = tankFs "tank/cache/railbird-vision";
  fileSystems."/home/imalison/.cache/shot_eval_ivan" = tankFs "tank/cache/shot-eval-ivan";
  fileSystems."/home/imalison/.cache/victory-runtime" = tankFs "tank/cache/victory-runtime";
  fileSystems."/home/imalison/.local/share/eva" = tankFs "tank/data/eva";
  fileSystems."/home/imalison/.local/share/railbird-vision-eval" = tankFs "tank/data/railbird-vision-eval";
  fileSystems."/home/imalison/.local/share/simlock" = tankFs "tank/data/simlock";
  fileSystems."/home/imalison/.t3/worktrees/dominion-arena" = tankFs "tank/work/t3-worktrees-dominion-arena";
  fileSystems."/home/imalison/.t3/worktrees/railbird" = tankFs "tank/work/t3-worktrees-railbird";
  fileSystems."/home/imalison/.t3/worktrees/railbird-mobile" = tankFs "tank/work/t3-worktrees-railbird-mobile";
  fileSystems."/home/imalison/.t3/worktrees/t3code-assembly" = tankFs "tank/work/t3-worktrees-t3code-assembly";
  fileSystems."/home/imalison/Downloads" = tankFs "tank/data/downloads";
  fileSystems."/home/imalison/projects/bitwarden-android" = tankFs "tank/work/projects-bitwarden-android";
  fileSystems."/home/imalison/projects/dominion-arena" = tankFs "tank/work/projects-dominion-arena";
  fileSystems."/home/imalison/projects/railbird-mobile" = tankFs "tank/work/projects-railbird-mobile";
  fileSystems."/home/imalison/projects/t3code" = tankFs "tank/work/projects-t3code";
  fileSystems."/home/imalison/projects/tgg-dominion" = tankFs "tank/work/projects-tgg-dominion";
  fileSystems."/srv/comfyui-models" = tankFs "tank/data/comfyui-models";
  fileSystems."/srv/comfyui-output" = tankFs "tank/data/comfyui-output";

  # Prefer the SN770 over the QLC Intel 660p.
  swapDevices = [
    {
      device = "/dev/disk/by-uuid/598e9aa1-4940-4410-a2fa-3dfd8b7d2c0d";
      priority = 10;
    }
    {
      device = "/dev/disk/by-uuid/c0dcff59-8072-48fb-b242-a7a1797e4b48";
      priority = 1;
    }
  ];

  # Absorb swap traffic in RAM before touching either disk, without letting zram
  # consume half of physical RAM under heavy shader/compile spikes.
  zramSwap = {
    enable = true;
    algorithm = "zstd";
    memoryPercent = 25;
    priority = 100;
  };
  # A fault on compressed swap wants the one page, not eight read ahead.
  # Keep proactive kswapd headroom and cap dirty writeback backlog so cgroup
  # teardown and ZFS/ext4 flush don't stall kworkers in wb_wait_for_completion.
  boot.kernel.sysctl = {
    "vm.page-cluster" = 0;
    "vm.watermark_scale_factor" = 200;
    "vm.watermark_boost_factor" = 0;
    "vm.dirty_background_bytes" = 67108864;
    "vm.dirty_bytes" = 268435456;
  };

  # A leaking agent test once spilled past T3 Code's RAM cap into all 44G of
  # swap and froze the machine without a single OOM kill. Cap the agents'
  # swap so the kernel kills the leak, and let oomd kill the heaviest swap
  # user if anything else fills swap.
  systemd.user.slices.app-t3code-agents.sliceConfig.MemorySwapMax = "8G";
  systemd.oomd.enableRootSlice = true;
  systemd.slices."-".sliceConfig.ManagedOOMSwap = "kill";

  networking.useDHCP = lib.mkDefault true;
  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
  powerManagement.cpuFreqGovernor = lib.mkDefault "powersave";
  hardware.cpu.intel.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;

  services.xrdp.enable = true;
  services.xrdp.defaultWindowManager = "startplasma-x11";
  services.xrdp.openFirewall = true;
  systemd.services.xrdp.serviceConfig.RestrictNetworkInterfaces = "lo tailscale0";

  system.autoUpgrade = {
    enable = true;
    dates = "hourly";
  };

  home-manager.sharedModules = [
    {
      home.stateVersion = "23.11";
    }
  ];

  system.stateVersion = "23.11";
}
