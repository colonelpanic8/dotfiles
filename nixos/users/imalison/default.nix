{
  config,
  keys,
  lib,
  pkgs,
  ...
}: let
  groups = import ../groups.nix pkgs;
  cfg = config.myUsers.imalison;
  isFullProfile = cfg.profile == "full";
in {
  imports = [
    ./dotfiles.nix
    ./secrets.nix
    ./fleet.nix
    ./git-sync.nix
    ./google-drive.nix
    ./roborock.nix
    ./vaultwarden.nix
  ];

  options.myUsers.imalison = (import ../../../nix-shared/users/lib.nix lib).mkUser "imalison" [
    ({lib, ...}: {
      options.profile = lib.mkOption {
        type = lib.types.enum ["minimal" "full"];
        default = "full";
        description = ''
          `minimal` keeps only core system groups, dotfiles links, and git
          identity, skipping workstation groups, Emacs daemon, and hyprpaper.
        '';
      };
    })
  ];

  config = lib.mkIf cfg.enable {
    users.users.imalison =
      groups.userDefaults
      // {
        extraGroups =
          if isFullProfile
          then groups.extraGroups ++ ["wheel" "dialout"]
          else groups.minimalExtraGroups;
        name = "imalison";
        openssh.authorizedKeys.keys = keys.userKeys.imalison;
      };

    security.sudo.extraRules = [
      {
        users = ["imalison"];
        commands = [
          {
            command = "ALL";
            options = ["NOPASSWD" "SETENV"];
          }
        ];
      }
    ];
  };
}
