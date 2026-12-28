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
          mkClient = {
            preWrap ? "",
          }:
            final.symlinkJoin {
              pname = "t3code-client";
              inherit (unwrapped) version meta;
              paths = [unwrapped];
              nativeBuildInputs = [final.makeBinaryWrapper final.makeShellWrapper];
              postBuild =
                preWrap
                + ''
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
        in {
          t3code = mkClient {};

          # T3 Code pins its own nixpkgs. When its glibc is older than the one the
          # system's Mesa needs, Mesa fails to load and hybrid laptops fall back to
          # NVIDIA, whose VRAM buffers abort an Intel-rendered Hyprland. Run the
          # desktop on the system's Electron. Separate from t3code so the server
          # does not depend on it.
          t3code-desktop = let
            pinnedElectron = inputs.t3code.inputs.nixpkgs.legacyPackages.${prev.stdenv.hostPlatform.system}.electron_44;
            # Same name as the pinned package: the path is patched in place.
            systemElectron = final.runCommand pinnedElectron.name {} ''
              mkdir -p "$out/bin"
              ln -s ${final.lib.getExe final.electron_44} "$out/bin/electron"
            '';
            launcher = final.replaceDirectDependencies {
              drv = final.runCommand "t3code-desktop-launcher" {} ''
                install -Dm755 ${unwrapped}/bin/t3code-desktop "$out/bin/t3code-desktop"
              '';
              replacements = [
                {
                  oldDependency = pinnedElectron;
                  newDependency = systemElectron;
                }
              ];
            };
          in
            mkClient {
              preWrap = ''
                grep -qF ${systemElectron}/bin/electron ${launcher}/bin/t3code-desktop || {
                  echo "t3code-desktop no longer launches the pinned electron_44" >&2
                  exit 1
                }
                ln -sf ${launcher}/bin/t3code-desktop "$out/bin/t3code-desktop"
              '';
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
          # nixpkgs-unstable's ytmdesktop 2.0.12 fails in electron-forge packaging
          # (no out/ directory produced after extracting electron.zip).
          ytmdesktop = inputs.nixpkgs-stable.legacyPackages.${prev.stdenv.hostPlatform.system}.ytmdesktop;
          # Linux 7.4 removed snd_card_free_on_error; xone's headset driver
          # allocates its card via snd_devm_card_new.
          linuxPackages_latest = prev.linuxPackages_latest.extend (_: kprev: {
            xone = kprev.xone.overrideAttrs (old: {
              postPatch =
                (old.postPatch or "")
                + final.lib.optionalString (final.lib.versionAtLeast kprev.kernel.version "7.4") ''
                  substituteInPlace driver/headset.c \
                    --replace-fail \
                      'err = snd_card_free_on_error(&client->dev, gip_headset_init_pcm(headset));' \
                      'err = gip_headset_init_pcm(headset);'
                '';
            });
          });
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
