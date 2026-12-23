{
  config,
  lib,
  pkgs,
  ...
}: let
  primaryUser = config.system.primaryUser;
in {
  networking.hostName = "mac-demarco-mini";
  myUsers.imalison.level = "full";
  imports = [
    ../auto-upgrade.nix
    ../persistent-desktop.nix
    (import ../gitea-actions-runner.nix)
    (import ../gitea-runner-external-storage.nix)
    ../tailscale.nix
  ];

  myModules.tailscale.enrollment = "ivan";
  # Preserve this Mac's bootstrap-only authentication policy.
  myModules.tailscale.enrollmentProfiles.ivan.reauthenticateExpired = false;
  age = {
    identityPaths = [
      "${config.users.users.${primaryUser}.home}/.ssh/id_ed25519"
      "/etc/ssh/ssh_host_ed25519_key"
    ];
    secrets.gitea-runner-token.file = ../../nixos/secrets/gitea-runner-token.mac-demarco-mini.age;
    # Headless Mini: log in at boot so Screen Sharing has a desktop to show.
    # loginwindow reads this as a regular file, and requires FileVault off.
    secrets.kcpassword = {
      file = ../../nixos/secrets/kcpassword.mac-demarco-mini.age;
      path = "/etc/kcpassword";
      symlink = false;
      mode = "0600";
    };
  };
  system.defaults.loginwindow.autoLoginUser = primaryUser;
  # Keep Apple Intelligence and Xcode Predictive Code Completion disabled so
  # macOS does not re-download ~20 GiB of local UAF foundation models.
  system.defaults.CustomUserPreferences = {
    "com.apple.CloudSubscriptionFeatures.optIn" = {
      device = 0;
      auto_opt_in = 0;
    };
    "com.apple.Siri" = {
      GMSignedUp = false;
    };
    "com.apple.dt.Xcode" = {
      DVTTextEnablePredictiveCompletion = false;
      DVTTextShowPredictiveCodeCompletion = false;
      IDEModelAccessHasUserConsentForOnDeviceInteractions = false;
      IDEProhibitOnDeviceModelInteraction = true;
    };
  };
  services.gitea-actions-runner = {
    user = "gitea-runner";
    instances.nix = {
      enable = true;
      name = config.networking.hostName;
      url = "https://dev.railbird.ai";
      tokenFile = config.age.secrets.gitea-runner-token.path;
      labels = [
        "nix-darwin-${pkgs.stdenv.hostPlatform.system}:host"
        "macos-aarch64-darwin"
        "nix:host"
      ];
      settings = {
        cache = {
          enabled = true;
        };
        host = {
          workdir_parent = "/var/lib/gitea-runner/action-cache-dir";
        };
        # Poll slowly so faster-polling Mac runners usually claim macOS jobs first.
        runner = {
          fetch_interval = "30s";
          fetch_interval_max = "30s";
        };
      };
      hostPackages = with pkgs; [
        bash
        coreutils
        curl
        direnv
        gawk
        just
        git-lfs
        isort
        git
        gnused
        ncdu
        nixVersions.stable
        nodejs
        openssh
        wget
      ];
    };
  };

  launchd.daemons.gitea-runner-nix.serviceConfig.EnvironmentVariables = {
    XDG_CONFIG_HOME = "/var/lib/gitea-runner";
    XDG_CACHE_HOME = "/var/lib/gitea-runner/.cache";
    XDG_RUNTIME_DIR = "/var/lib/gitea-runner/tmp";
  };
  users.users.gitea-runner = {
    name = "gitea-runner";
    isHidden = false;
    home = "/Users/gitea-runner";
    createHome = false;
  };
}
