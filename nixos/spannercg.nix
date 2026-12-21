{
  config,
  lib,
  pkgs,
  ...
}: let
  spannercg = pkgs.callPackage ./packages/spannercg {};
  busybox = "${pkgs.pkgsStatic.busybox}/bin/busybox";
  docker = lib.getExe config.virtualisation.docker.package;
in {
  environment.systemPackages = [spannercg];

  virtualisation.oci-containers = {
    backend = "docker";
    containers.spannercg-omni = {
      image = "us-docker.pkg.dev/spanner-omni/images/spanner-omni:2026.r4-lts.3@sha256:952455576a4c52aeafbb3136d43de8778dc35e3e38fa86b58297d3f4a8e2468a";
      ports = ["127.0.0.1:15000:15030"];
      volumes = [
        "spannercg-omni-data:/spanner"
        "${busybox}:/usr/local/bin/busybox:ro"
      ];
      # Omni's gRPC listener is on the container's loopback interface.
      entrypoint = "/usr/local/bin/busybox";
      cmd = [
        "sh"
        "-c"
        ''
          /usr/local/bin/busybox nc -lk -p 15030 -e /usr/local/bin/busybox nc 127.0.0.1 15000 &
          exec /google/spanner/bin/spanner start-single-server --stop-delay 8s
        ''
      ];
      extraOptions = ["--network=spannercg-omni" "--cpus=2" "--memory=8g" "--ulimit=core=0" "--stop-timeout=30"];
    };
  };

  systemd.services.docker-spannercg-omni.preStart = lib.mkBefore ''
    if ! ${docker} network inspect spannercg-omni >/dev/null 2>&1; then
      ${docker} network create spannercg-omni
    fi
  '';
}
