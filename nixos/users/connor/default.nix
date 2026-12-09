{
  config,
  keys,
  lib,
  pkgs,
  ...
}: let
  groups = import ../groups.nix pkgs;
  cfg = config.myUsers.connor;
in {
  options.myUsers.connor = (import ../../../nix-shared/users/lib.nix lib).mkUser "connor" [];

  config = lib.mkIf cfg.enable {
    users.users.connor =
      groups.userDefaults
      // {
        extraGroups = ["wheel" "networkmanager" "video" "render"];
        name = "connor";
        openssh.authorizedKeys.keys = keys.userKeys.connor;
      };
  };
}
