{
  config,
  lib,
  pkgs,
  ...
}: let
  user = config.system.primaryUser;
  home = config.users.users.${user}.home;
  janitor = import ../nix-shared/disk-janitor {inherit lib pkgs;};
  # A daemon rather than a user agent: launchd refuses agents on a Mac with no
  # desktop session, which fails the whole activation.
  daemon = args: interval: {
    serviceConfig = {
      ProgramArguments = [(lib.getExe janitor.package)] ++ args;
      UserName = user;
      GroupName = "staff";
      EnvironmentVariables = {
        HOME = home;
        USER = user;
        LOGNAME = user;
      };
      StartInterval = interval;
      ProcessType = "Background";
      LowPriorityIO = true;
      StandardOutPath = "${home}/Library/Logs/disk-janitor.log";
      StandardErrorPath = "${home}/Library/Logs/disk-janitor.log";
    };
  };
in {
  environment.systemPackages = [janitor.package];
  launchd.daemons = {
    disk-janitor = daemon [] (6 * 60 * 60);
    disk-janitor-pressure = daemon ["--pressure-only"] (15 * 60);
  };
}
