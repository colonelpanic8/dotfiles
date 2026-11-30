{
  lib,
  pkgs,
  ...
}: let
  matrix = pkgs.callPackage ./packages/rpi-rgb-led-matrix.nix {};
  configFile = "/var/lib/marquee/config.json";
  # Raise this only after measuring input current on the assembled sign.
  brightnessLimit = 40;
  defaultConfig = (pkgs.formats.json {}).generate "marquee-default.json" {
    text = "Welcome!";
    color = [255 200 0];
    font = "texgyre-27.bdf";
    speed = 4;
    brightness = brightnessLimit;
  };
  runMarquee = pkgs.writeShellApplication {
    name = "run-marquee";
    runtimeInputs = [pkgs.jq pkgs.gawk];
    text = ''
      if ! config=$(jq -esc '
        def integer: type == "number" and floor == .;
        if length == 1 and (.[0] |
          type == "object" and
          (.text | type == "string" and length > 0 and index("\u0000") == null) and
          (.color | type == "array" and length == 3 and all(.[]; integer and . >= 0 and . <= 255)) and
          (.font | type == "string" and test("\\A[A-Za-z0-9_-]+\\.bdf\\z")) and
          (.speed | type == "number" and . >= 0.1 and . <= 60) and
          (.brightness | integer and . >= 1 and . <= ${toString brightnessLimit})
        ) then .[0] else
          error("Expected text, color [R,G,B], bundled BDF font, speed (0.1–60), and brightness (1–${toString brightnessLimit})")
        end
      ' ${configFile}); then
        exit 78
      fi

      mapfile -t settings < <(jq -r '.font, (.color | map(floor) | join(",")), .speed, (.brightness | floor)' <<< "$config")
      font="${matrix}/share/rpi-rgb-led-matrix/fonts/''${settings[0]}"
      if [[ ! -f "$font" ]]; then
        echo "Unknown bundled font: ''${settings[0]}" >&2
        exit 78
      fi
      height=$(awk '/^FONTBOUNDINGBOX / { print $3; exit }' "$font")
      jq -j '.text' <<< "$config" > "$RUNTIME_DIRECTORY/message"

      exec ${lib.getExe matrix} \
        --led-rows=32 --led-cols=64 --led-chain=5 --led-parallel=2 \
        --led-gpio-mapping=regular --led-slowdown-gpio=4 --led-panel-type=FM6127 \
        --led-brightness="''${settings[3]}" --led-drop-priv-user=nobody --led-drop-priv-group=nogroup \
        -f "$font" -y "$(( (64 - height) / 2 ))" -C "''${settings[1]}" -s "''${settings[2]}" \
        -i "$RUNTIME_DIRECTORY/message"
    '';
  };
in {
  environment.systemPackages = [matrix];
  system.build.marqueeMatrix = matrix;

  systemd.tmpfiles.rules = [
    "d /var/lib/marquee 0755 root root -"
    "C ${configFile} 0644 root root - ${defaultConfig}"
  ];

  systemd.services.marquee = {
    description = "Scroll text on the LED marquee";
    wantedBy = ["multi-user.target"];
    after = ["systemd-tmpfiles-setup.service"];
    serviceConfig = {
      ExecStart = lib.getExe runMarquee;
      RuntimeDirectory = "marquee";
      Restart = "on-failure";
      RestartSec = "5s";
      RestartPreventExitStatus = 78;
      TimeoutStopSec = "5s";

      DevicePolicy = "closed";
      DeviceAllow = "/dev/mem rw";
      CapabilityBoundingSet = ["CAP_SYS_RAWIO" "CAP_SYS_NICE" "CAP_SETUID" "CAP_SETGID"];
      NoNewPrivileges = true;
      ProtectSystem = "strict";
      ProtectHome = true;
      PrivateTmp = true;
    };
  };

  systemd.paths.marquee-config = {
    description = "Watch the LED marquee configuration";
    wantedBy = ["multi-user.target"];
    after = ["systemd-tmpfiles-setup.service"];
    pathConfig.PathChanged = configFile;
  };

  systemd.services.marquee-config = {
    description = "Restart the LED marquee after a configuration change";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${pkgs.systemd}/bin/systemctl --no-block restart marquee.service";
    };
  };
}
