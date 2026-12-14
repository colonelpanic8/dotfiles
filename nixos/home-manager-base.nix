# Minimal Home Manager NixOS plumbing shared by workstations, standalone hosts,
# rescue media, and appliances. Desktop-oriented Home Manager defaults (GTK,
# MIME apps, Qt, xsession, GPG agent) stay in ./home-manager.nix.
{
  config,
  inputs,
  lib,
  pkgs,
  specialArgs ? {},
  ...
}: {
  imports = [
    inputs.home-manager.nixosModules.home-manager
    ./options.nix
  ];

  config = {
    home-manager = {
      useGlobalPkgs = lib.mkDefault true;
      useUserPackages = lib.mkDefault true;
      backupFileExtension = lib.mkDefault "hm-backup";
      backupCommand = lib.mkDefault (pkgs.writeShellScript "home-manager-backup-command" ''
        set -eu

        target_path="$1"
        backup_ext="''${HOME_MANAGER_BACKUP_EXT:-hm-backup}"
        backup_path="''${target_path}.''${backup_ext}"

        if [[ ! -e "$backup_path" ]]; then
          mv -- "$target_path" "$backup_path"
          exit 0
        fi

        timestamp="$(date +%Y%m%d-%H%M%S)"
        candidate="''${backup_path}.''${timestamp}"
        counter=0

        while [[ -e "$candidate" ]]; do
          counter=$((counter + 1))
          candidate="''${backup_path}.''${timestamp}-''${counter}"
        done

        mv -- "$target_path" "$candidate"
      '');
      extraSpecialArgs = {
        inherit (config.myModules) primaryUser;
        nixos = {
          inherit specialArgs config;
        };
      };
      sharedModules = [
        ./git-config.nix
        {
          programs.home-manager.enable = lib.mkDefault true;
          home.emptyActivationPath = lib.mkDefault false;
        }
      ];
    };
  };
}
