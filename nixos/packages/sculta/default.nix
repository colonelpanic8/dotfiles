{
  lib,
  rustPlatform,
  fetchFromGitHub,
}:
rustPlatform.buildRustPackage {
  pname = "sculta";
  version = "0.4.6-unstable-2026-12-09";

  src = fetchFromGitHub {
    owner = "wrong-nebula";
    repo = "sculta";
    rev = "00e82449f6bc806a746f0d839e329c84250fed1c";
    hash = "sha256-6HqDK/P/jxDCOum/TkwQ8QhTtDcFAObfVSR7arzuzkY=";
  };

  cargoHash = "sha256-igUGUuTde9lFLZKsaK0gn76h42FuegEM1kRfr6RZAgE=";

  cargoBuildFlags = ["-p" "sculta-cli" "-p" "sculta-mcp"];
  cargoTestFlags = ["-p" "sculta-cli" "-p" "sculta-mcp"];

  meta = {
    description = "Headless pure-Rust 3D modeling engine and MCP server for AI agents";
    homepage = "https://github.com/wrong-nebula/sculta";
    license = lib.licenses.gpl3Plus;
    mainProgram = "sculta";
  };
}
