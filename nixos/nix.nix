# Full workstation Nix + Home Manager + overlays stack.
# Minimal/standalone hosts import ./nix-core.nix and ./home-manager-base.nix directly.
{lib, ...}: {
  imports = [
    ./nix-core.nix
    ./home-manager-base.nix
    ./overlays.nix
  ];

  myModules.nix.cacheProfile = lib.mkDefault "full";

  # Dev shells are rooted by their .direnv and survive this. keep-outputs stays
  # off: it retained every build-time dependency of everything rooted.
  nix.gc = {
    automatic = lib.mkDefault true;
    dates = lib.mkDefault "daily";
    options = lib.mkDefault "--delete-older-than 7d";
  };
  nix.settings = {
    min-free = lib.mkDefault (25 * 1024 * 1024 * 1024);
    max-free = lib.mkDefault (75 * 1024 * 1024 * 1024);
  };

  home-manager.sharedModules = [./home-manager.nix];
}
