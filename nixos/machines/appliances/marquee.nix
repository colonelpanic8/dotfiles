{
  config,
  inputs,
  keys,
  lib,
  modulesPath,
  pkgs,
  ...
}: {
  imports = [
    "${modulesPath}/installer/sd-card/sd-image-aarch64.nix"
    inputs.nixos-hardware.nixosModules.raspberry-pi-4
    inputs.home-manager.nixosModules.home-manager
    ../../dux/shell.nix
    ../../environment.nix
    ../../marquee.nix
    ../../remote-hyprland.nix
    ../../tailscale.nix
  ];

  # remote-hyprland and dux-shell expect these workstation module options;
  # use stock nixpkgs Hyprland on aarch64 rather than the GCC-16 patched build.
  options.myModules.hyprland.enable = lib.mkEnableOption "Hyprland";
  options.myModules.desktop.shellUi = lib.mkOption {
    type = lib.types.str;
    default = "dms";
  };

  config = {
    networking.hostName = "marquee";
    nixpkgs.hostPlatform = "aarch64-linux";
    nixpkgs.config.allowUnfree = true;
    system.stateVersion = "26.11";

    # Flake-based Nix matching the rest of the fleet.
    nix = {
      channel.enable = false;
      registry.nixpkgs.flake = inputs.nixpkgs;
      nixPath = ["nixpkgs=${inputs.nixpkgs.outPath}"];
      settings = {
        experimental-features = ["nix-command" "flakes"];
        accept-flake-config = true;
        trusted-users = ["root" "imalison"];
        substituters = [
          "https://cache.nixos.org"
          "https://nix-community.cachix.org"
          "https://colonelpanic8-dotfiles.cachix.org"
        ];
        trusted-public-keys = [
          "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
          "colonelpanic8-dotfiles.cachix.org-1:O6GF3nptpeMFapX29okzO92eSWXR36zqW6ZF2C8P0eQ="
        ];
      };
    };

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

    # Standard shell environment (zsh, oh-my-zsh, starship, fzf, dotfiles/lib)
    # without pulling the heavy host-specific Python completion bundle.
    dotfilesEnvironment.enableHostPythonCompletions = false;

    environment.systemPackages = with pkgs; [
      alejandra
      bind
      btop
      cachix
      curl
      direnv
      fastfetch
      fd
      file
      gawk
      gcc
      gh
      ghostty
      git
      gnumake
      htop
      jq
      just
      lsof
      ncdu
      neovim
      parted
      pass
      pciutils
      pstree
      rclone
      ripgrep
      rofi
      rsync
      skim
      tmux
      tree
      unzip
      usbutils
      vim
      wget
      wl-clipboard
      zellij
    ];

    # Provision an owner-only NetworkManager keyfile in
    # /etc/NetworkManager/system-connections/ or use nmtui over Ethernet.
    networking.networkmanager.enable = true;

    # Local LAN discovery via marquee.local.
    services.avahi = {
      enable = true;
      nssmdns4 = true;
      openFirewall = true;
      settings.publish = {
        "disable-publishing" = false;
        "publish-addresses" = true;
        "publish-workstation" = true;
      };
    };

    # Provision a root-only (0400) Tailscale auth key at this runtime path on the
    # SD card image so first boot enrolls without storing secrets in git or /nix/store.
    myModules.tailscale = {
      enrollment = "marquee";
      enrollmentProfiles.marquee = {
        authKeyFile = "/var/lib/tailscale-enrollment/authkey";
        operator = "imalison";
      };
    };

    services.openssh = {
      enable = true;
      settings = {
        PasswordAuthentication = false;
        KbdInteractiveAuthentication = false;
        PermitRootLogin = "no";
      };
    };

    # Headless Hyprland + wayvnc + Dux Shell accessible over Tailscale on TCP 5900.
    programs.hyprland.enable = true;
    myModules.remote-hyprland = {
      enable = true;
      nested = false;
      autoStart = true;
      user = "imalison";
      bindAddress = "0.0.0.0";
      configFile = "/home/imalison/.config/hypr/hyprland.lua";
      shellCommand = "${config.system.build.dms}/bin/dms run";
      shellEnvironment = config.home-manager.users.imalison.systemd.user.services.dms.Service.Environment;
    };
    networking.firewall.interfaces.tailscale0.allowedTCPPorts = [
      config.myModules.remote-hyprland.port
    ];

    fonts.packages = with pkgs; [
      dejavu_fonts
      font-awesome
      nerd-fonts.iosevka
      nerd-fonts.symbols-only
    ];

    users.mutableUsers = false;
    users.users.imalison = {
      isNormalUser = true;
      createHome = true;
      home = "/home/imalison";
      group = "users";
      shell = pkgs.zsh;
      extraGroups = ["wheel" "networkmanager" "video" "render"];
      openssh.authorizedKeys.keys = keys.userKeys.imalison;
    };
    users.users.connor = {
      isNormalUser = true;
      createHome = true;
      home = "/home/connor";
      group = "users";
      shell = pkgs.zsh;
      extraGroups = ["wheel" "networkmanager" "video" "render"];
      openssh.authorizedKeys.keys = keys.userKeys.connor;
    };
    security.sudo.wheelNeedsPassword = false;

    home-manager = {
      useGlobalPkgs = true;
      useUserPackages = true;
      backupFileExtension = "hm-backup";
      extraSpecialArgs.nixos = {inherit config;};
      users.imalison = {
        imports = [../../dotfiles-links.nix ../../git-config.nix];
        programs.git.settings.user = {
          name = "Ivan Malison";
          email = "IvanMalison@gmail.com";
        };
        home = {
          username = "imalison";
          homeDirectory = "/home/imalison";
          stateVersion = "26.11";
        };
        programs.home-manager.enable = true;
      };
    };
  };
}
