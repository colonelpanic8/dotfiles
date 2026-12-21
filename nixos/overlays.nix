# Workstation nixpkgs overlays (Emacs, T3 Code client, agent CLIs, and local
# packages). Kept separate from ./nix-core.nix so lightweight/aarch64 hosts do
# not pull in workstation-only overlays.
{
  config,
  inputs,
  lib,
  ...
}: {
  options = {
    imalison.nixOverlay.enable = lib.mkOption {
      default = false;
      type = lib.types.bool;
    };
  };

  config = {
    nixpkgs.overlays =
      [
        # (import ./nvidia-container-toolkit-overlay.nix)
        (import ./emacs-overlay.nix)
        (import ../nix-shared/overlays)
        inputs.t3code.overlays.client
        inputs.google-messages-bridge.overlays.default
        # Agents run gh before any graphical login, while the login keyring is
        # locked. Each keyring lookup then fails an unlock prompt, and
        # gnome-keyring leaks an fd per failure until greetd logins hang on it.
        # Prefer the user's agenix token (users/imalison/secrets.nix) when present.
        (final: prev: {
          gh = final.symlinkJoin {
            inherit (prev.gh) pname version meta;
            paths = [prev.gh];
            nativeBuildInputs = [final.makeShellWrapper];
            postBuild = ''
              # Some callers (Paseo) drop XDG_RUNTIME_DIR. `gh auth token --user`
              # reads that account from the keyring even with GH_TOKEN set, so
              # answer `auth token` for github.com from the file directly.
              wrapProgramShell "$out/bin/gh" --run '
                token_file="''${XDG_RUNTIME_DIR:-/run/user/$(${final.coreutils}/bin/id -u)}/agenix/github-cli-token"
                if [ -z "''${GH_TOKEN:-}" ] && [ -z "''${GITHUB_TOKEN:-}" ] && [ -r "$token_file" ]; then
                  GH_TOKEN="$(< "$token_file")"
                  export GH_TOKEN
                  if [ "''${1:-}" = auth ] && [ "''${2:-}" = token ]; then
                    host=github.com
                    prev=
                    for arg in "$@"; do
                      case "$prev" in -h|--hostname) host=$arg ;; esac
                      case "$arg" in --hostname=*) host=''${arg#--hostname=} ;; esac
                      prev=$arg
                    done
                    if [ "$host" = github.com ]; then
                      printf "%s\n" "$GH_TOKEN"
                      exit 0
                    fi
                  fi
                fi
                unset token_file'
            '';
          };
        })
        (final: prev: let
          unwrapped = prev.t3code.unwrapped;
          # Electron names its libsecret safe-storage key after productName, so the
          # Alpha -> Beta rebrand orphaned the key for the saved connection catalog.
          adoptLegacySafeStorageKey = final.writeShellScript "t3code-adopt-legacy-safe-storage-key" ''
            secret_tool=${final.libsecret}/bin/secret-tool
            schema=chrome_libsecret_os_crypt_password_v2
            lookup() {
              ${final.coreutils}/bin/timeout 5 "$secret_tool" lookup xdg:schema "$schema" application "$1" 2>/dev/null
            }
            if ! lookup "T3 Code (Beta)" >/dev/null && legacy=$(lookup "T3 Code (Alpha)") && [ -n "$legacy" ]; then
              printf %s "$legacy" | ${final.coreutils}/bin/timeout 5 "$secret_tool" store \
                --label "Chromium Safe Storage" xdg:schema "$schema" application "T3 Code (Beta)" || true
            fi
          '';
        in {
          t3code = final.symlinkJoin {
            pname = "t3code-client";
            inherit (unwrapped) version meta;
            paths = [unwrapped];
            nativeBuildInputs = [final.makeBinaryWrapper final.makeShellWrapper];
            postBuild = ''
              for program in "$out/bin"/*; do
                wrapProgramBinary "$program" \
                  --prefix PATH : "${final.lib.makeBinPath [final.codex final.gh final.git]}"
              done
              mv "$out/bin/t3code-desktop" \
                "$out/bin/.t3code-desktop-client-unwrapped"
              makeShellWrapper "$out/bin/.t3code-desktop-client-unwrapped" \
                "$out/bin/t3code-desktop" \
                --run ${adoptLegacySafeStorageKey} \
                --add-flags "--password-store=gnome-libsecret" \
                --add-flags "--backend-mode=client-only"
            '';
            passthru = {inherit unwrapped;};
          };
        })
        # Use fast-moving agent tools from dedicated flakes.
        (final: prev: {
          codex = inputs.codex-cli-nix.packages.${prev.stdenv.hostPlatform.system}.default;
          claude-code = inputs.claude-code-nix.packages.${prev.stdenv.hostPlatform.system}.default;
          git-sync-rs = inputs.git-sync-rs.packages.${prev.stdenv.hostPlatform.system}.default;
          agent-workspace-linux = final.callPackage ./packages/agent-workspace-linux {};
          crosspaste = final.callPackage ./packages/crosspaste {};
          elegant-grub2-theme = final.callPackage ./packages/elegant-grub2-theme {};
          kef = final.callPackage ./packages/kef {};
          kokoro-speak-popup = final.callPackage ./packages/kokoro-speak-popup {};
          pykefcontrol = final.python3Packages.callPackage ./packages/pykefcontrol {};
          roborock-control = final.callPackage ./packages/roborock-control {};
          agent-device = final.callPackage ./packages/agent-device {};
          simlock = final.callPackage ./packages/simlock {};
          menu-roborock = final.callPackage ./packages/menu-roborock {};
        })
        (import ../nix-shared/antigravity/overlay.nix)
      ]
      ++ (
        if config.imalison.nixOverlay.enable
        then [inputs.nix.overlays.default]
        else []
      );
  };
}
