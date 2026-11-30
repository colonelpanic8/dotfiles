{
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
    ../../marquee.nix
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
  # Keep STRICT_DEVMEM protection for RAM, but allow the controller's
  # /dev/mem mappings of GPIO, timer, PWM and clock I/O registers.
  boot.kernelParams = ["iomem=relaxed" "isolcpus=3"];

  image.baseName = "marquee-nixos-aarch64";
  hardware.enableAllHardware = lib.mkForce false;
  boot.initrd.availableKernelModules = ["mmc_block" "sdhci_iproc"];
  boot.supportedFilesystems = lib.mkForce ["ext4" "vfat"];
  fileSystems."/".options = ["noatime"];
  boot.tmp.useTmpfs = true;
  services.journald.settings.Journal.Storage = "volatile";
  documentation.enable = false;
  environment.defaultPackages = [];

  # Provision an owner-only NetworkManager keyfile in
  # /etc/NetworkManager/system-connections/ or use nmtui over Ethernet.
  networking.networkmanager.enable = true;
  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitRootLogin = "no";
    };
  };
  users.mutableUsers = false;
  users.users.imalison = {
    isNormalUser = true;
    extraGroups = ["wheel" "networkmanager"];
    openssh.authorizedKeys.keys = keys.userKeys.imalison;
  };
  security.sudo.wheelNeedsPassword = false;
}
