{
  config,
  lib,
  pkgs,
  ...
}: let
  spannercg = pkgs.callPackage ./packages/spannercg {};
  busybox = "${pkgs.pkgsStatic.busybox}/bin/busybox";
  docker = lib.getExe config.virtualisation.docker.package;
  image = "us-docker.pkg.dev/spanner-omni/images/spanner-omni:2026.r4-lts.3@sha256:952455576a4c52aeafbb3136d43de8778dc35e3e38fa86b58297d3f4a8e2468a";
in {
  environment.systemPackages = [spannercg];
  virtualisation.docker.enable = true;

  # Refresh the repos each user has added with spannercg-repo.
  systemd.user.services.spannercg-refresh = {
    description = "Sync SpannerCG graphs with their default branches";
    unitConfig.ConditionDirectoryNotEmpty = "%S/spannercg/repos";
    path = [spannercg pkgs.git pkgs.jq pkgs.openssh pkgs.util-linux];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${lib.getExe pkgs.bash} ${config.dotfiles-worktree}/dotfiles/lib/bin/spannercg-repo refresh";
      Nice = 10;
      IOSchedulingClass = "idle";
    };
  };
  systemd.user.timers.spannercg-refresh = {
    description = "Sync SpannerCG graphs every 15 minutes";
    wantedBy = ["timers.target"];
    timerConfig = {
      OnStartupSec = "5min";
      OnUnitInactiveSec = "15min";
      RandomizedDelaySec = "2min";
    };
  };

  # Manage the Docker container directly so hosts whose oci-containers backend
  # is podman (e.g. kokoro/cua on ryzen-shine) are not disrupted.
  systemd.services.docker-spannercg-omni = {
    description = "Local Spanner Omni container for SpannerCG";
    after = ["docker.service" "docker.socket" "network-online.target"];
    requires = ["docker.service"];
    wants = ["network-online.target"];
    wantedBy = ["multi-user.target"];
    path = [config.virtualisation.docker.package];

    preStart = ''
      if ! ${docker} network inspect spannercg-omni >/dev/null 2>&1; then
        ${docker} network create spannercg-omni
      fi
      ${docker} rm -f spannercg-omni >/dev/null 2>&1 || true
    '';

    # Omni's gRPC listener is on the container's loopback interface.
    script = ''
      exec ${docker} run \
        --name=spannercg-omni \
        --log-driver=journald \
        --entrypoint=/usr/local/bin/busybox \
        -p 127.0.0.1:15000:15030 \
        -v spannercg-omni-data:/spanner \
        -v ${busybox}:/usr/local/bin/busybox:ro \
        --rm \
        --pull=missing \
        --network=spannercg-omni \
        --cpus=2 \
        --memory=8g \
        --ulimit=core=0 \
        --stop-timeout=30 \
        ${image} \
        sh -c '
          /usr/local/bin/busybox nc -lk -p 15030 -e /usr/local/bin/busybox nc 127.0.0.1 15000 &
          exec /google/spanner/bin/spanner start-single-server --stop-delay 8s
        '
    '';

    preStop = ''
      ${docker} stop spannercg-omni >/dev/null 2>&1 || true
    '';

    postStop = ''
      ${docker} rm -f spannercg-omni >/dev/null 2>&1 || true
    '';

    serviceConfig = {
      Restart = "on-failure";
      TimeoutStartSec = 0;
      TimeoutStopSec = 120;
    };
  };
}
