{
  bitwarden-desktop,
  electron_43,
  fetchFromGitHub,
  fetchNpmDeps,
  lib,
  makeWrapper,
  pinentry-qt,
  python3,
  rustPlatform,
  symlinkJoin,
  writeShellApplication,
  yubikey-personalization,
  clientsSrc ?
    fetchFromGitHub {
      owner = "colonelpanic8";
      repo = "clients";
      rev = "87cd82471ed5330a62abd98dfa2ede00f4196b5a";
      hash = "sha256-8m/riOSuw10U+LLACjdwFja3Ckl8lhqIx8NU1sE76nA=";
    },
}: let
  version = "2026.10.0";
  python = python3.withPackages (p: [p.fido2 p.cryptography]);
  helper = writeShellApplication {
    name = "bitwarden-passkey-helper";
    text = ''
      exec ${python}/bin/python3 -I ${./passkey-helper.py} --pinentry ${lib.getExe' pinentry-qt "pinentry"} "$@"
    '';
  };
  biometricHelper = writeShellApplication {
    name = "bitwarden-yubikey-biometric-helper";
    text = ''
      exec ${python}/bin/python3 -I ${./yubikey-biometric-helper.py} --ykchalresp ${lib.getExe' yubikey-personalization "ykchalresp"} "$@"
    '';
  };
  # The pinned passkey fork still declares Electron 43 in package.json.
  desktop = bitwarden-desktop.override (args:
    lib.optionalAttrs (args ? electron_45) {
      electron_45 = electron_43;
    });
  app = desktop.overrideAttrs (final: old: {
    version = "${version}-passkey";
    src = clientsSrc;
    npmDeps = fetchNpmDeps {
      inherit (final) src;
      name = "bitwarden-desktop-${version}-npm-deps";
      fetcherVersion = 2;
      hash = "sha256-Ygom2n78W7voqar+i+l7dOjDIfrWMvR++oC8SiGOAS8=";
    };
    cargoDeps = rustPlatform.fetchCargoVendor {
      inherit (final) pname version src cargoRoot patches;
      hash = "sha256-IYDZOIt0hT+8+CTfnq09PSpETmAUsiqlj7mMamcr5DY=";
    };
    # nixpkgs skips these zbus tests under their newer module path.
    checkFlags = (old.checkFlags or []) ++ ["--skip=password::password::tests::test"];
    meta =
      old.meta
      // {
        changelog = "https://github.com/colonelpanic8/clients/commits/desktop-passkey-login";
      };
  });
in
  # Wrapped outside the app's own build so helper changes don't rebuild Electron.
  symlinkJoin {
    name = "bitwarden-desktop-${app.version}";
    inherit (app) version meta;
    paths = [app];
    nativeBuildInputs = [makeWrapper];
    postBuild = ''
      wrapProgram "$out/bin/bitwarden" \
        --set BITWARDEN_PASSKEY_HELPER ${lib.getExe helper} \
        --set BITWARDEN_BIOMETRIC_HELPER ${lib.getExe biometricHelper}
    '';
    passthru = {inherit app helper biometricHelper;};
  }
