{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.myModules.diskJanitor;
  janitor = import ../nix-shared/disk-janitor {
    inherit lib pkgs;
    inherit (cfg) settings;
  };
  service = description: args: {
    inherit description;
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${lib.getExe janitor.package}${args}";
      CPUSchedulingPolicy = "idle";
      IOSchedulingClass = "idle";
    };
  };
in {
  options.myModules.diskJanitor = {
    enable = lib.mkEnableOption "automatic cleanup of worktrees, build output and Nix garbage" // {default = true;};
    settings = lib.mkOption {
      type = (pkgs.formats.toml {}).type;
      default = {};
      description = "Overrides for the defaults in nix-shared/disk-janitor/default.nix.";
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [janitor.package];

    systemd.user.services = {
      disk-janitor = service "Remove idle worktrees and build output" "";
      disk-janitor-pressure = service "Free space when the disk is filling up" " --pressure-only";
    };
    systemd.user.timers = {
      disk-janitor = {
        wantedBy = ["timers.target"];
        timerConfig = {
          OnCalendar = "00/6:00";
          Persistent = true;
          RandomizedDelaySec = "30m";
        };
      };
      disk-janitor-pressure = {
        wantedBy = ["timers.target"];
        timerConfig = {
          OnBootSec = "10m";
          OnUnitActiveSec = "15m";
        };
      };
    };

    # Build cache and untagged layers only. Tagged images and stopped containers
    # may exist nowhere else.
    systemd.services.docker-build-prune = lib.mkIf (config.virtualisation.docker.enable && !janitor.dryRun) {
      description = "Prune the Docker build cache";
      after = ["docker.service"];
      requisite = ["docker.service"];
      startAt = "daily";
      path = [config.virtualisation.docker.package];
      serviceConfig.Type = "oneshot";
      script = ''
        docker builder prune --all --force --filter until=72h
        docker image prune --force
      '';
    };
  };
}
