{
  pkgs,
  config,
  makeEnable,
  ...
}: let
  repairXwaylandSocket = pkgs.writers.writePython3Bin "repair-xwayland-socket-for-discord" {} ''
    import os
    import socket
    import stat


    def can_connect(path: str) -> bool:
        sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        sock.settimeout(1.0)
        try:
            sock.connect(path)
            return True
        except OSError:
            return False
        finally:
            sock.close()


    def main() -> None:
        display = os.environ.get("DISPLAY", "")
        if ":" not in display:
            return

        host, rest = display.split(":", 1)
        if host not in ("", "unix", "local"):
            return

        display_number = rest.split(".", 1)[0]
        if not display_number or not display_number.isdigit():
            return

        socket_path = f"/tmp/.X11-unix/X{display_number}"
        fallback_name = f"X{display_number}_"
        fallback_path = f"/tmp/.X11-unix/{fallback_name}"

        if can_connect(socket_path):
            return

        if not can_connect(fallback_path):
            if os.path.islink(socket_path) and not os.path.exists(socket_path):
                try:
                    os.unlink(socket_path)
                except OSError:
                    pass
            return

        try:
            st = os.lstat(socket_path)
        except FileNotFoundError:
            st = None
        except OSError:
            return

        if st is not None and not (
            stat.S_ISLNK(st.st_mode) or stat.S_ISSOCK(st.st_mode)
        ):
            return

        tmp_link = f"/tmp/.X11-unix/.X{display_number}.repair.{os.getpid()}"
        try:
            os.symlink(fallback_name, tmp_link)
            os.replace(tmp_link, socket_path)
        except OSError:
            try:
                os.unlink(tmp_link)
            except OSError:
                pass


    if __name__ == "__main__":
        main()
  '';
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
