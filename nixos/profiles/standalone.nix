{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  user = config.myModules.primaryUser;
  worktree = config.dotfiles-worktree;
in {
  imports = [
    ../options.nix
    ../nix-core.nix
    ../home-manager-base.nix
    ../environment.nix
    ../primary-user-home.nix
  ];

  # The workstation entrypoint imports personal accounts, services, and secrets.
  # Standalone systems reuse the shell module with a deliberately separate profile.
  dotfilesEnvironment.enableHostPythonCompletions = false;
  dotfiles-worktree = "/srv/dotfiles";

  environment.systemPackages =
    (import ../../nix-shared/core-packages.nix {inherit pkgs;})
    ++ [pkgs.python3];
  environment.variables = {
    DOTFILES_SYSTEM_FLAKE = "${worktree}#${config.networking.hostName}";
    EDITOR = lib.mkForce "nvim";
  };
  programs.direnv.enable = true;
  users.users.${user}.shell = pkgs.zsh;
  users.mutableUsers = true;
  security.sudo.extraRules = [
    {
      users = [user];
      commands = [
        {
          command = "ALL";
          options = ["NOPASSWD" "SETENV"];
        }
      ];
    }
  ];

  home-manager = {
    backupFileExtension = "before-dotfiles";
    users.${user} = {config, ...}: let
      link = config.lib.file.mkOutOfStoreSymlink;
    in {
      home.username = user;
      home.homeDirectory = "/home/${user}";
      home.stateVersion = "26.05";
      home.file = {
        ".tmux.conf".source = link "${worktree}/dotfiles/tmux.conf";
        ".inputrc".source = link "${worktree}/dotfiles/inputrc";
        ".gitignore".source = link "${worktree}/dotfiles/gitignore";
        ".dircolors".source = link "${worktree}/dotfiles/dircolors";
      };
      xdg.configFile."zellij/config.kdl".source = link "${worktree}/dotfiles/config/zellij/config.kdl";
      programs.git.settings.pull.rebase = false;
    };
  };

  assertions = [
    {
      assertion = lib.all (u: !u.isNormalUser || u.name == user) (builtins.attrValues config.users.users);
      message = "The standalone profile must contain only its primary human account.";
    }
    {
      assertion = lib.all (
        name:
          (builtins.elem name ["tailscale-authkey" "github-cli-token"] || lib.hasPrefix "t3code-client-session." name)
          && !(builtins.elem (config.myModules.tailscale.enrollment or null) [null "ivan"])
          && (name != "tailscale-authkey" || config.age.secrets.${name}.file == config.myModules.tailscale.enrollmentProfiles.${config.myModules.tailscale.enrollment}.authKeySecret)
          && lib.hasSuffix ".${config.networking.hostName}.age" (toString config.age.secrets.${name}.file)
      ) (builtins.attrNames (config.age.secrets or {}));
      message = "The standalone profile permits only its own host-scoped Tailscale, GitHub, and T3 Code credentials, never workstation secrets.";
    }
  ];
}
