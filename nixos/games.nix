{
  config,
  inputs,
  lib,
  pkgs,
  makeEnable,
  ...
}: let
  heroicSource = inputs.heroic-games-launcher;
  heroicVersion = (builtins.fromJSON (builtins.readFile "${heroicSource}/package.json")).version;
  heroicAccountSwitchingVersion = "${heroicVersion}-epic-account-switching-${heroicSource.shortRev or "dirty"}";
  heroicUnwrappedWithEpicAccountSwitching = pkgs.heroic-unwrapped.overrideAttrs (oldAttrs: {
    name = "${oldAttrs.pname or "heroic-unwrapped"}-${heroicAccountSwitchingVersion}";
    version = heroicAccountSwitchingVersion;
    src = heroicSource;
    patches = [./patches/heroic-fix-non-steam-shortcuts.patch] ++ builtins.filter (patch: baseNameOf patch != "fix-non-steam-shortcuts.patch") oldAttrs.patches;
    nativeCheckInputs = (oldAttrs.nativeCheckInputs or []) ++ [pkgs.which];
    # The fork retains the release's dependency lockfile.
    inherit (pkgs.heroic-unwrapped) pnpmDeps;
  });
  heroicWithEpicAccountSwitching = pkgs.heroic.override {
    heroic-unwrapped = heroicUnwrappedWithEpicAccountSwitching;
  };
  repairXwaylandSocket = pkgs.writers.writePython3Bin "repair-xwayland-socket" {} ''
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
  steamWithXwaylandSocketRepair = pkgs.symlinkJoin {
    name = "steam-with-xwayland-socket-repair";
    paths = [pkgs.steam];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      rm -f "$out/bin/steam"
      makeWrapper ${pkgs.steam}/bin/steam "$out/bin/steam" \
        --run ${lib.escapeShellArg "${repairXwaylandSocket}/bin/repair-xwayland-socket"}
    '';
  };
in
  makeEnable config "myModules.games" false {
    environment.systemPackages = with pkgs; [
      repairXwaylandSocket
      steamWithXwaylandSocketRepair
      heroicWithEpicAccountSwitching
      legendary-gl
      protontricks
      steam-run
      winetricks
    ];
    hardware.xone.enable = true;
  }
