let
  minimalSubstituters = [
    "https://cache.nixos.org"
    "https://nix-community.cachix.org"
    "https://colonelpanic8-dotfiles.cachix.org"
  ];
  minimalTrustedPublicKeys = [
    "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    "colonelpanic8-dotfiles.cachix.org-1:O6GF3nptpeMFapX29okzO92eSWXR36zqW6ZF2C8P0eQ="
  ];
  extraWorkstationSubstituters = [
    "https://ai.cachix.org"
    "https://cache.nixos-cuda.org"
    "https://numtide.cachix.org"
    "https://taffybar.cachix.org"
    "https://codex-cli.cachix.org"
    "https://claude-code.cachix.org"
    "https://paseo-colonelpanic8.cachix.org"
  ];
  extraWorkstationTrustedPublicKeys = [
    "ai.cachix.org-1:N9dzRK+alWwoKXQlnn0H6aUx0lU/mspIoz8hMvGvbbc="
    "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M="
    "numtide.cachix.org-1:2ps1kLBUWjxIneOy1Ik6cQjb41X0iXVXeHigGmycPPE="
    "taffybar.cachix.org-1:beZotJ1nVEsAnJxa3lWn0zwzZM7oeXmGh4ADRpHeeIo="
    "codex-cli.cachix.org-1:1Br3H1hHoRYG22n//cGKJOk3cQXgYobUel6O8DgSing="
    "claude-code.cachix.org-1:YeXf2aNu7UTX8Vwrze0za1WEDS+4DuI2kVeWEE4fsRk="
    "paseo-colonelpanic8.cachix.org-1:fxfDiskEv5JT+xX3CbXBUAWblc+234mDeodXDi7eY1k="
  ];
in {
  minimal = {
    substituters = minimalSubstituters;
    trusted-public-keys = minimalTrustedPublicKeys;
  };
  full = {
    substituters = minimalSubstituters ++ extraWorkstationSubstituters;
    trusted-public-keys = minimalTrustedPublicKeys ++ extraWorkstationTrustedPublicKeys;
  };
  flakeExtra = {
    substituters =
      [
        "http://192.168.1.26:5050"
        "https://cache.flox.dev"
        "https://org-agenda-api.cachix.org"
      ]
      ++ (builtins.filter (s: s != "https://cache.nixos.org") (minimalSubstituters ++ extraWorkstationSubstituters));
    trusted-public-keys =
      [
        "1896Folsom.duckdns.org:U2FTjvP95qwAJo0oGpvmUChJCgi5zQoG1YisoI08Qoo="
        "flox-cache-public-1:7F4OyH7ZCnFhcze3fJdfyXYLQw/aV7GEed86nQ7IsOs="
        "org-agenda-api.cachix.org-1:liKFemKkOLV/rJt2txDNcpDjRsqLuBneBjkSw/UVXKA="
      ]
      ++ minimalTrustedPublicKeys
      ++ extraWorkstationTrustedPublicKeys;
  };
}
