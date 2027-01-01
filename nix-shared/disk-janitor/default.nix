# The disk-janitor command and its generated config, shared by NixOS and nix-darwin.
{
  lib,
  pkgs,
  settings ? {},
}: let
  defaults = {
    dry_run = false;
    worktrees = {
      # Only these users' worktrees are ever removed.
      users = ["imalison"];
      repos = ["~/*" "~/projects/*" "~/projects/*/*" "/srv/dotfiles"];
      roots = ["~/.t3/worktrees/*/*" "~/.paseo/worktrees/*/*" "~/.codex/worktrees/*/*"];
      exclude = [];
      idle_days = 2;
      # Clean worktrees whose commits are only local; the commits are kept.
      unpushed_idle_days = 30;
      strip_idle_days = 3;
      t3_database = "~/.t3/userdata/statev2.sqlite";
      # Git-ignored names a removable worktree may contain. Patterns with a
      # slash match the path from the worktree root. Any other ignored file
      # keeps the worktree unless the main checkout has an identical copy.
      rebuildable = [
        ".agent-routing"
        ".astro"
        ".cxx"
        ".direnv"
        ".expo"
        ".gradle"
        ".mypy_cache"
        ".playwright-cli"
        ".pytest_cache"
        ".qmlls.ini"
        ".ruff_cache"
        ".terraform"
        ".venv"
        ".vite-hooks/_"
        "*.egg-info"
        "*.pyc"
        "*.tsbuildinfo"
        "*/.generated"
        "Cargo.lock"
        "__pycache__"
        "build"
        "dist"
        "git-revision.ts"
        "install-state.gz"
        "node_modules"
        "result"
        "result-*"
        "target"
      ];
      # These rebuildable dirs still keep the worktree when they contain a
      # nested repository or a file matching `precious`.
      inspect = ["build" "dist" "target"];
      precious = [
        "*-release.apk"
        "*.aab"
        "*.ckpt"
        "*.csv"
        "*.db"
        "*.ipynb"
        "*.jks"
        "*.keystore"
        "*.parquet"
        "*.pt"
        "*.pth"
        "*.safetensors"
        "*.sqlite"
        "*.sqlite3"
      ];
    };
    cargo.idle_hours = 48;
    scratch.idle_days = 3;
    pressure = {
      start_percent = 15;
      target_percent = 25;
      cargo_idle_hours = 2;
      nix_gc_every_hours = 6;
    };
    alert = {
      url = "http://jimi-hendnix:2586/fleet-disk-alerts-7c1e94ab";
      every_hours = 24;
      measure = ["~/*" "~/.cache" "~/.cargo" "~/.t3" "~/.local/share/*" "/tmp" "/nix/store" "/var/lib"];
    };
  };
  configFile = (pkgs.formats.toml {}).generate "disk-janitor.toml" (lib.recursiveUpdate defaults settings);
  checked =
    pkgs.runCommand "disk-janitor-checked" {
      nativeBuildInputs = [pkgs.gitMinimal (pkgs.python3.withPackages (p: [p.pytest]))];
    } ''
      cp ${./disk_janitor.py} disk_janitor.py
      cp ${./test_disk_janitor.py} test_disk_janitor.py
      PYTHONDONTWRITEBYTECODE=1 python3 -m pytest -q -p no:cacheprovider .
      install -Dm644 disk_janitor.py $out/disk_janitor.py
    '';
in {
  inherit configFile;
  dryRun = (defaults // settings).dry_run;
  package = pkgs.writeShellApplication {
    name = "disk-janitor";
    runtimeInputs = [pkgs.coreutils pkgs.gitMinimal pkgs.nix] ++ lib.optional pkgs.stdenv.hostPlatform.isDarwin pkgs.lsof;
    text = ''
      exec ${pkgs.python3.interpreter} ${checked}/disk_janitor.py --config ${configFile} "$@"
    '';
  };
}
