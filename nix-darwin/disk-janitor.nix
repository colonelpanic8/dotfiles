{
  lib,
  pkgs,
  ...
}: let
  janitor = import ../nix-shared/disk-janitor {inherit lib pkgs;};
  agent = args: schedule: {
    serviceConfig =
      {
        ProgramArguments = [(lib.getExe janitor.package)] ++ args;
        ProcessType = "Background";
        LowPriorityIO = true;
        StandardOutPath = "/tmp/disk-janitor.log";
        StandardErrorPath = "/tmp/disk-janitor.log";
      }
      // schedule;
  };
in {
  environment.systemPackages = [janitor.package];
  launchd.user.agents = {
    disk-janitor = agent [] {StartInterval = 6 * 60 * 60;};
    disk-janitor-pressure = agent ["--pressure-only"] {StartInterval = 15 * 60;};
  };
}
