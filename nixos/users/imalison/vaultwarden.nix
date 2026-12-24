{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  desktop = config.myModules.desktop.enable or false;
  serverUrl = "https://vault.colonelpanic8.duckdns.org";
  bitwardenPasskey = pkgs.callPackage ../../packages/bitwarden-desktop-passkey {};
  bitwardenCli = pkgs.callPackage ../../packages/bitwarden-cli-vaultwarden {};
  # Unattended bw CLI for agents: logs in with the master password kept in pass.
  vaultwardenBw = pkgs.writeShellApplication {
    name = "vaultwarden-bw";
    runtimeInputs = [pkgs.pass pkgs.coreutils];
    text = ''
      bw=${lib.getExe bitwardenCli}
      dir=$(mktemp -d "''${XDG_RUNTIME_DIR:-/tmp}/vaultwarden-bw.XXXXXX")
      export BITWARDENCLI_APPDATA_DIR=$dir
      trap '"$bw" logout >/dev/null 2>&1 || true; rm -rf "$dir"' EXIT
      # A stable device id keeps each login from registering a new device.
      id=$(cat /etc/machine-id)
      printf '{"global_applicationId_appId":"%s-%s-%s-%s-%s"}' \
        "''${id:0:8}" "''${id:8:4}" "''${id:12:4}" "''${id:16:4}" "''${id:20:12}" >"$dir/data.json"
      "$bw" config server ${serverUrl} >/dev/null
      entry=$(pass show jimi-hendnix.taileb3aad.ts.net/vaultwarden)
      VAULTWARDEN_MASTER_PASSWORD=''${entry%%$'\n'*}
      export VAULTWARDEN_MASTER_PASSWORD
      BW_SESSION=$("$bw" login ivanmalison@gmail.com --passwordenv VAULTWARDEN_MASTER_PASSWORD --raw --nointeraction)
      unset VAULTWARDEN_MASTER_PASSWORD entry
      export BW_SESSION
      "$bw" sync >/dev/null
      "$bw" "$@"
    '';
  };
  # The desktop app has no config file; its server lives in Electron's data.json.
  bitwardenLauncher = pkgs.writeShellApplication {
    name = "bitwarden";
    runtimeInputs = [pkgs.coreutils pkgs.jq];
    text = ''
      dir="''${XDG_CONFIG_HOME:-$HOME/.config}/Bitwarden"
      data="$dir/data.json"
      want='{"region":"Self-hosted","urls":{"base":"${serverUrl}"}}'
      umask 077
      mkdir -p "$dir"
      if [ ! -s "$data" ]; then
        printf '{"global_environment_environment":%s}\n' "$want" >"$data"
      elif ! jq -e --argjson w "$want" '.global_environment_environment == $w' "$data" >/dev/null; then
        tmp="$(mktemp "$data.XXXXXX")"
        jq --argjson w "$want" '.global_environment_environment = $w' "$data" >"$tmp"
        mv "$tmp" "$data"
      fi
      exec ${lib.getExe bitwardenPasskey} "$@"
    '';
  };
  bitwardenDesktop = pkgs.symlinkJoin {
    name = "bitwarden-desktop-vaultwarden";
    paths = [bitwardenPasskey];
    postBuild = ''
      rm "$out/bin/bitwarden"
      ln -s ${lib.getExe bitwardenLauncher} "$out/bin/bitwarden"
    '';
  };
  rbw = inputs.rbw-passkey.packages.${pkgs.stdenv.hostPlatform.system}.default;
  picker = (pkgs.rofi-rbw.override {inherit rbw;}).overrideAttrs (old: {
    patches = (old.patches or []) ++ [../../patches/rofi-rbw-menu-and-typing.patch];
  });
  selector = pkgs.writeShellApplication {
    name = "rofi";
    runtimeInputs = [pkgs.bash pkgs.rofi pkgs.systemd];
    text = ''
      exec ${../../../dotfiles/lib/bin/desktop_dmenu} "$@"
    '';
  };
  menu = pkgs.writeShellApplication {
    name = "vaultwarden-menu";
    runtimeInputs = [selector rbw pkgs.libnotify pkgs.wl-clipboard pkgs.wtype pkgs.xclip pkgs.xdotool];
    text = ''
      exec ${lib.getExe picker} "$@"
    '';
  };
  desktopEntry = pkgs.makeDesktopItem {
    name = "vaultwarden-menu";
    desktopName = "Vaultwarden Passwords";
    comment = "Search and copy passwords from Vaultwarden";
    exec = lib.getExe menu;
    icon = "bitwarden";
    terminal = false;
    categories = ["Utility"];
  };
in {
  config = lib.mkIf config.myUsers.imalison.has.full {
    system.build.vaultwarden-menu = lib.mkIf desktop menu;

    home-manager.users.imalison = {
      config,
      lib,
      ...
    }: {
      programs.rbw = {
        enable = true;
        package = rbw;
        settings = {
          email = "ivanmalison@gmail.com";
          base_url = serverUrl;
          login_method = "passkey";
          # Idle seconds; each use restarts the countdown.
          lock_timeout = 12 * 60 * 60;
          pinentry =
            if desktop
            then pkgs.pinentry-qt
            else pkgs.pinentry-curses;
        };
      };

      home.file."${config.xdg.configHome}/rbw/config.json".force = true;
      home.packages = [vaultwardenBw] ++ lib.optionals desktop [menu bitwardenDesktop];

      xdg.configFile."rofi-rbw.rc" = lib.mkIf desktop {
        force = true;
        text = ''
          selector=rofi
          action=type
          target=menu
          action-menu=true
          clear-after=30
          prompt=Vaultwarden
          selector-args=-disable-history
          use-notify-send=true
          typing-start-delay=0.5
          keybindings=Alt+a:type:username:tab:password,Alt+p:type:password,Alt+u:type:username,Alt+2:copy:password,Alt+0:copy:username,Alt+t:copy:totp,Alt+1::menu,Alt+s:sync
          menu-keybindings=Alt+t:type,Alt+c:copy
        '';
      };

      systemd.user.services.rbw-passkey-agent = lib.mkIf desktop {
        Unit = {
          Description = "Bitwarden agent with YubiKey passkey support";
          PartOf = ["graphical-session.target"];
          # The agent reads its config only at startup.
          X-Restart-Triggers = ["${config.home.file."${config.xdg.configHome}/rbw/config.json".source}"];
        };
        Service = {
          ExecStart = "${rbw}/bin/rbw-agent --no-daemonize";
          Restart = "on-failure";
          RestartSec = 2;
          UMask = "0077";
        };
        Install.WantedBy = ["graphical-session.target"];
      };
      xdg.configFile."systemd/user/rbw-passkey-agent.service" = lib.mkIf desktop {force = true;};

      xdg.dataFile."applications/vaultwarden-menu.desktop" = lib.mkIf desktop {
        source = "${desktopEntry}/share/applications/vaultwarden-menu.desktop";
        force = true;
      };

      home.activation.removeImperativeRbw = lib.hm.dag.entryAfter ["installPackages" "linkGeneration"] ''
        if profile_json="$(${pkgs.nix}/bin/nix profile list --json 2>/dev/null)"; then
          for package in rbw launcher; do
            if printf '%s' "$profile_json" | ${pkgs.jq}/bin/jq -e --arg name "$package" \
              '.elements[$name].originalUrl == "github:colonelpanic8/rbw/passkey-login"' >/dev/null; then
              run ${pkgs.nix}/bin/nix profile remove "$package"
            fi
          done
        fi
      '';
    };
  };
}
