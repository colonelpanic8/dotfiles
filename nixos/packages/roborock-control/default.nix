{
  lib,
  python3,
  writeShellApplication,
}: let
  python = python3.withPackages (ps: let
    # nixpkgs bumped pycryptodome to 4.x while python-roborock pins ~=3.18.
    python-roborock = ps.python-roborock.overridePythonAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or []) ++ [ps.pythonRelaxDepsHook];
      pythonRelaxDeps = (old.pythonRelaxDeps or []) ++ ["pycryptodome"];
    });
  in
    [python-roborock]
    ++ python-roborock.optional-dependencies.cli);
in
  writeShellApplication {
    name = "roborock-control";

    runtimeInputs = [python];

    text = ''
      export ROBOROCK_CONTROL_RUNNER=direct
      exec python ${../../../dotfiles/lib/bin/roborock-control} "$@"
    '';

    meta = {
      description = "Command-line controller for Roborock vacuums";
      license = lib.licenses.mit;
      maintainers = with lib.maintainers; [imalison];
      mainProgram = "roborock-control";
    };
  }
