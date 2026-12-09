let
  caches = import ./caches.nix;
in {
  substituters = [
    "https://cache.nixos.org/"
  ];
  trusted-public-keys = [
    "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
  ];
  extra-substituters = caches.flakeExtra.substituters;
  extra-trusted-substituters = [
    "https://ai.cachix.org"
    "https://cache.nixos.org/"
    "https://nix-community.cachix.org"
    "https://cache.nixos-cuda.org"
    "https://numtide.cachix.org"
  ];
  extra-trusted-public-keys = caches.flakeExtra.trusted-public-keys;
}
