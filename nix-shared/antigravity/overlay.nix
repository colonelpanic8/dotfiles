_: prev: let
  releases = builtins.fromJSON (builtins.readFile ./sources.json);
  system = prev.stdenv.hostPlatform.system;
  forSystem = _: release: builtins.hasAttr system release.sources;
  pin = name: release: let
    src = prev.fetchurl release.sources.${system};
    version = release.version;
  in
    if name == "antigravity-ide"
    then
      prev.${name}.override {
        buildVscode = args:
          prev.buildVscode (args
            // {
              inherit src version;
              inherit (release) vscodeVersion;
            });
      }
    else
      prev.${name}.overrideAttrs (old:
        {inherit src version;}
        // prev.lib.optionalAttrs (release ? buildId) {
          passthru = old.passthru // {inherit (release) buildId;};
        }
        // prev.lib.optionalAttrs (name == "antigravity-hub") {
          postInstall =
            (old.postInstall or "")
            + ''
              hubDir="$out/share/antigravity"
              if [ ! -e "$hubDir/antigravity" ] && [ -x "$hubDir/antigravity-app" ]; then
                ln -s antigravity-app "$hubDir/antigravity"
              fi
            '';
        });
in
  builtins.mapAttrs pin (prev.lib.filterAttrs forSystem releases)
