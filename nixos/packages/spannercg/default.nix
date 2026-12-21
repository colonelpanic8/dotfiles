{
  buildNpmPackage,
  lib,
  makeWrapper,
  nodejs_24,
}:
buildNpmPackage {
  pname = "spannercg";
  version = "0.1.19";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [./package.json ./package-lock.json];
  };

  nodejs = nodejs_24;
  npmDepsHash = "sha256-Tr9tPhrLt5Lz8AoSwFf5ucmG2XbwV3jR7crh30g4xow=";
  npmFlags = ["--ignore-scripts"];
  dontNpmBuild = true;
  nativeBuildInputs = [makeWrapper];

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/lib/spannercg" "$out/bin"
    cp -r node_modules "$out/lib/spannercg/"
    makeWrapper "${lib.getExe nodejs_24}" "$out/bin/spannercg" \
      --add-flags "$out/lib/spannercg/node_modules/@google-cloud/spannercg/dist/bin/codegraph.js"
    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    test "$("$out/bin/spannercg" --version)" = "$version"
    runHook postInstallCheck
  '';

  meta = {
    description = "Spanner code graph indexer and MCP server";
    homepage = "https://github.com/cloudspannerecosystem/spannercg";
    license = lib.licenses.mit;
    mainProgram = "spannercg";
  };
}
