# Full workstation Nix + Home Manager + overlays stack.
# Minimal/standalone hosts import ./nix-core.nix and ./home-manager-base.nix directly.
{lib, ...}: {
  imports = [
    ./nix-core.nix
    ./home-manager-base.nix
    ./overlays.nix
  ];

  myModules.nix.cacheProfile = lib.mkDefault "full";

  nix.settings = {
    keep-outputs = lib.mkDefault true;
    keep-derivations = lib.mkDefault true;
  };

  home-manager.sharedModules = [./home-manager.nix];
}
