{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.myModules.agent3d;

  # Blender reads read-only system extensions and extra startup scripts from
  # these paths; the startup script enables the add-on, whose Auto Start
  # option then opens the bridge socket (localhost:9876) in every GUI session.
  blenderMcpResources = pkgs.runCommand "blender-mcp-resources" {} ''
    mkdir -p $out/extensions/system $out/scripts/startup
    cp -r ${pkgs.blender-mcp.addon} $out/extensions/system/mcp
    cp ${./packages/blender-mcp/enable_addon.py} $out/scripts/startup/enable_blender_mcp.py
  '';

  blenderWithMcp = pkgs.symlinkJoin {
    name = "blender-with-mcp-${pkgs.blender.version}";
    paths = [pkgs.blender];
    nativeBuildInputs = [pkgs.makeWrapper];
    # The add-on refuses to open its socket without online access.
    postBuild = ''
      wrapProgram $out/bin/blender \
        --set BLENDER_SYSTEM_EXTENSIONS ${blenderMcpResources}/extensions \
        --set BLENDER_SYSTEM_SCRIPTS ${blenderMcpResources}/scripts \
        --add-flags --online-mode
    '';
    inherit (pkgs.blender) meta;
  };
in {
  options.myModules.agent3d.enable = lib.mkOption {
    type = lib.types.bool;
    default = config.myModules.desktop.enable or false;
    description = ''
      Install Blender with Blender Lab's MCP add-on enabled, plus the
      blender-mcp and Sculta MCP servers for the agents.
    '';
  };

  config = lib.mkMerge [
    {
      nixpkgs.overlays = [
        (final: _: {
          sculta = final.callPackage ./packages/sculta {};
          blender-mcp = final.callPackage ./packages/blender-mcp {};
        })
      ];
    }
    (lib.mkIf cfg.enable {
      environment.systemPackages = [
        blenderWithMcp
        pkgs.blender-mcp
        pkgs.sculta
      ];
    })
  ];
}
