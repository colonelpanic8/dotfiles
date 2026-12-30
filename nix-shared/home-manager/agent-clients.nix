{
  config,
  lib,
  options,
  pkgs,
  ...
}: let
  workspace = {inherit (config.myModules.googleWorkspaceMcp) command;};
  geminiServers = {
    google-workspace = workspace;
    claude-in-chrome = {
      command = lib.getExe' pkgs.claude-code "claude";
      args = ["--claude-in-chrome-mcp"];
    };
  };
  antigravityProfile = let
    dataDir = config.services.t3code.dataDirectory;
    instance = builtins.hashString "sha256" "antigravity";
  in "${dataDir}/userdata/providers/antigravity/${instance}";
in {
  imports = [./google-workspace-mcp.nix];

  myModules.codexGeneratedSkills.googleWorkspaceMcpCommand = workspace.command;
  home.file.".gemini/GEMINI.md".source =
    config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.agents/AGENTS.md";

  # Covers Antigravity's Chrome DevTools fallback without enabling debugging.
  xdg.configFile."cd4a/config.json".text = builtins.toJSON {backgroundNewPages = true;};

  home.activation.registerAgentMcpServers = lib.hm.dag.entryAfter ["writeBoundary" "registerManagedMcpServers"] ''
    register_agent_mcp() {
      local path="$1" servers="$2" temp
      mkdir -p "$(dirname "$path")"
      temp="$(mktemp "$path.XXXXXX")"
      if [ -s "$path" ]; then
        if ! ${lib.getExe pkgs.jq} -e --argjson servers "$servers" \
          '.mcpServers = ((.mcpServers // {}) + $servers)' "$path" > "$temp"; then
          rm -f "$temp"
          echo "Could not register MCP servers in $path" >&2
          return 0
        fi
      else
        ${lib.getExe pkgs.jq} -n --argjson servers "$servers" '{mcpServers: $servers}' > "$temp"
      fi
      if ${lib.getExe' pkgs.diffutils "cmp"} -s "$temp" "$path"; then
        rm -f "$temp"
      else
        mv -f "$temp" "$path"
      fi
    }

    ${lib.optionalString (options.services ? t3code && config.services.t3code.enable) ''
      # T3 links Gemini's config on launch unless a real file is in the way.
      # Retire only identical copies left over from older activations.
      profile_mcp=${lib.escapeShellArg "${antigravityProfile}/config/mcp_config.json"}
      if [ -f "$profile_mcp" ] && [ ! -L "$profile_mcp" ] \
        && ${lib.getExe' pkgs.diffutils "cmp"} -s "$profile_mcp" "$HOME/.gemini/config/mcp_config.json"; then
        run rm -f "$profile_mcp"
      fi
    ''}

    register_agent_mcp "$HOME/.claude.json" ${lib.escapeShellArg (builtins.toJSON {google-workspace = workspace // {type = "stdio";};})}
    for path in "$HOME/.gemini/settings.json" "$HOME/.gemini/config/mcp_config.json"; do
      register_agent_mcp "$path" ${lib.escapeShellArg (builtins.toJSON geminiServers)}
    done
  '';
}
