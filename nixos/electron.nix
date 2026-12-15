{
  pkgs,
  config,
  makeEnable,
  ...
}: let
  repairXwaylandSocket = pkgs.writeShellApplication {
    name = "repair-xwayland-socket-for-discord";
    text = ''
      if [ -z "''${DISPLAY:-}" ]; then
        exit 0
      fi

      display_part="''${DISPLAY#*:}"
      display_number="''${display_part%%.*}"
      case "$display_number" in
        ""|*[!0-9]*) exit 0 ;;
      esac

      socket="/tmp/.X11-unix/X$display_number"
      fallback_socket="''${socket}_"

      if [ -S "$socket" ]; then
        exit 0
      fi

      if [ -L "$socket" ] && [ ! -e "$socket" ]; then
        rm -f "$socket" 2>/dev/null || true
      fi

      if [ ! -e "$socket" ] && [ -S "$fallback_socket" ]; then
        ln -s "X''${display_number}_" "$socket" 2>/dev/null || true
      fi
    '';
  };
  discordWithArgs = pkgs.discord.override {
    commandLineArgs = "--enable-features=WaylandWindowDecorations,WebRTCPipeWireCapturer --enable-wayland-ime=true";
  };
  # Discord >= 1.0.171 only loads bundled modules when build_info.json sets
  # disableUpdater and localModulesRoot. Drop once nixpkgs includes
  # NixOS/nixpkgs#596428 without losing commandLineArgs (NixOS/nixpkgs#598925).
  discordPackage =
    if discordWithArgs ? unwrappedDiscord
    then
      discordWithArgs.override {
        unwrappedDiscord = discordWithArgs.unwrappedDiscord.overrideAttrs (old: {
          nativeBuildInputs = old.nativeBuildInputs ++ [pkgs.jq];
          postInstall =
            (old.postInstall or "")
            + ''
              for app in $out/opt/*/; do
                jq --arg root "''${app}modules" '. + { disableUpdater: true, localModulesRoot: $root }' \
                  "$app/resources/build_info.json" > build_info.json
                install -m444 build_info.json "$app/resources/build_info.json"
              done
            '';
        });
      }
    else discordWithArgs;
  discordWithXwaylandSocketRepair = pkgs.symlinkJoin {
    name = "discord-with-xwayland-socket-repair";
    paths = [discordPackage];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      rm -f "$out/bin/discord"
      makeWrapper ${discordPackage}/bin/discord "$out/bin/discord" \
        --run ${repairXwaylandSocket}/bin/repair-xwayland-socket-for-discord
    '';
  };
in
  makeEnable config "myModules.electron" false {
    environment.systemPackages = with pkgs; [
      element-desktop
      # bitwarden
      discordWithXwaylandSocketRepair
      vesktop
      # etcher
      # keybase-gui
      zoom-us
    ];
    home-manager.sharedModules = [
      (
        if pkgs.stdenv.hostPlatform.system == "x86_64-linux"
        then {
          # systemd.user.services.bitwarden = {
          #   Unit = {
          #     Description = "Bitwarden";
          #     After = [ "graphical-session-pre.target" "tray.target" ];
          #     PartOf = [ "graphical-session.target" ];
          #   };

          #   Install = { WantedBy = [ "graphical-session.target" ]; };

          #   Service = {
          #     ExecStart = "${pkgs.bitwarden}/bin/bitwarden";
          #     Restart = "always";
          #     RestartSec = 3;
          #   };
          # };
        }
        else {}
      )
    ];
  }
