# A Railbird service whose module and settings live in the private railbird repo.
{
  inputs,
  lib,
  ...
}: let
  module = "${inputs.railbird}/scripts/support_desk/nixos.nix";
  # CI replaces the private inputs with stubs, which have no module to import.
  available = builtins.pathExists module;
in {
  imports = lib.optional available module;

  config = lib.optionalAttrs available {
    services.railbird-support = {
      enable = true;
      secrets = "${inputs.railbird-secrets}/secrets";
    };

    # Root cannot fetch this private input, so keep the nightly GC from deleting
    # it before the unattended upgrade. Without its context it stays out of the
    # system closure, which may be pushed to a public cache.
    systemd.tmpfiles.rules = [
      "L+ /nix/var/nix/gcroots/railbird-source - - - - ${builtins.unsafeDiscardStringContext "${inputs.railbird}"}"
    ];
  };
}
