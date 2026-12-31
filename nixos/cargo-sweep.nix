{
  config,
  pkgs,
  ...
}: let
  dotfilesRoot = config.dotfiles-worktree;
  cargoSweepRustTargets = pkgs.writeShellApplication {
    name = "cargo-sweep-rust-targets";
    runtimeInputs = [pkgs.cargo-clean-all];
    # disk-janitor handles ~/.cargo/build and worktrees.
    text = ''
      for root in "$HOME/projects" "$HOME/org" "${dotfilesRoot}"; do
        if [[ -d "$root" ]]; then
          cargo-clean-all --yes --keep-days 2 "$root"
        fi
      done
    '';
  };
in {
  # Defined at the system level (not home-manager) so every user gets the
  # sweep, matching the system-wide CARGO_BUILD_BUILD_DIR default.
  systemd.user.services.cargo-sweep-rust-targets = {
    description = "Sweep Rust target directories";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${cargoSweepRustTargets}/bin/cargo-sweep-rust-targets";
    };
  };

  systemd.user.timers.cargo-sweep-rust-targets = {
    description = "Sweep Rust target directories every 6 hours";
    wantedBy = ["timers.target"];
    timerConfig = {
      OnCalendar = "00/6:00";
      Persistent = true;
      RandomizedDelaySec = "30m";
    };
  };
}
