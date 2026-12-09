# Core flake-based Nix daemon and nixpkgs settings shared across workstations,
# standalone hosts, and lightweight appliances. Overlays and Home Manager live
# in separate modules so minimal hosts can opt in without workstation baggage.
{
  config,
  inputs,
  lib,
  ...
}: let
  caches = import ./flake/caches.nix;
  selectedCaches = caches.${config.myModules.nix.cacheProfile};
in {
  imports = [
    ./options.nix
  ];

  options.myModules.nix.cacheProfile = lib.mkOption {
    type = lib.types.enum ["minimal" "full"];
    default = "minimal";
    description = ''
      Binary cache set configured for Nix. `minimal` enables cache.nixos.org,
      nix-community, and the personal dotfiles cache; `full` adds workstation
      and AI/CUDA caches.
    '';
  };

  config = {
    nix = {
      channel.enable = lib.mkDefault false;
      registry.nixpkgs.flake = inputs.nixpkgs;
      nixPath = [
        "nixpkgs=${inputs.nixpkgs.outPath}"
      ];
      settings = {
        experimental-features = ["nix-command" "flakes"];
        # Allow per-repo flake `nixConfig` (substituters, keys, etc).
        accept-flake-config = lib.mkDefault true;
        trusted-users = ["root" config.myModules.primaryUser];
        substituters = selectedCaches.substituters;
        trusted-substituters = selectedCaches.substituters;
        trusted-public-keys = selectedCaches.trusted-public-keys;
        nix-path = config.nix.nixPath;
      };
    };

    nixpkgs.config.allowUnfree = true;
  };
}
