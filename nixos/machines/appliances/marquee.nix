{
  config,
  inputs,
  lib,
  modulesPath,
  pkgs,
  ...
}: {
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
    parted
    pciutils
    rofi
    usbutils
    wl-clipboard
  ];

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
