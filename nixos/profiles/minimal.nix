# Lightweight NixOS host profile for appliances and minimal hosts: flake-based
# Nix, minimal Home Manager plumbing, shell environment, core CLI tools, SSH +
# Avahi, and the minimal system baseline — without workstation overlays, audio,
# Bluetooth, Docker/Podman, or multi-user workstation defaults.
{
  lib,
  pkgs,
  ...
}: {
  imports = [
    ../options.nix
    ../nix-core.nix
    ../home-manager-base.nix
    ../environment.nix
    ../base.nix
    ../ssh.nix
  ];

  myModules.base = {
    enable = lib.mkDefault true;
    profile = lib.mkDefault "minimal";
  };

  dotfilesEnvironment.enableHostPythonCompletions = lib.mkDefault false;
  programs.direnv.enable = lib.mkDefault true;

  environment.systemPackages = import ../../nix-shared/core-packages.nix {inherit pkgs;};
}
