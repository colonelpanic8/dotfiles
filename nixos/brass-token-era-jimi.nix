{
  config,
  pkgs,
  ...
}: let
  brassFlake = builtins.getFlake "git+file:///home/imalison/projects/brass-token-era";
  backendPort = 47318;
  httpsPort = 8446;
  tailnetHost = "jimi-hendnix.taileb3aad.ts.net";
  antigravityAuthDir = "/home/imalison/.local/state/dominion/antigravity-auth";
in {
  imports = [brassFlake.nixosModules.default];

  assertions = [
    {
      assertion = config.networking.hostName == "jimi-hendnix";
      message = "brass-token-era-jimi.nix must only be imported on jimi-hendnix";
    }
  ];

  services.brass-token-era = {
    enable = true;
    settings = {
      listen = "127.0.0.1:${toString backendPort}";
      mcp_hosts = [tailnetHost "100.114.206.79"];
      registration = "open";
    };
    agents = {
      enable = true;
      user = "imalison";
      claude = pkgs.claude-code;
      codex = pkgs.codex;
      antigravity = pkgs.antigravity-cli;
      profiles = [
        {
          name = "Opus High";
          program = "claude";
          model = "claude-opus-5-5";
          effort = "high";
          description = "Claude Opus via playbook + MCP";
        }
        {
          name = "Sonnet High";
          program = "claude";
          model = "claude-sonnet-5-5";
          effort = "high";
          description = "Claude Sonnet via playbook + MCP";
        }
        {
          name = "Astra High";
          program = "codex";
          model = "gpt-6.3-astra";
          effort = "high";
          description = "Codex GPT-6.3-Astra via playbook + MCP";
        }
        {
          name = "Neon High";
          program = "antigravity";
          model = "gemini-4-neon-high";
          auth_dir = antigravityAuthDir;
          description = "Gemini 4 Neon via playbook + MCP";
        }
        {
          name = "Hydrogen High";
          program = "antigravity";
          model = "gemini-4-hydrogen-high";
          auth_dir = antigravityAuthDir;
          description = "Gemini 4 Hydrogen via playbook + MCP";
        }
      ];
    };
  };

  systemd.services.brass-token-era-serve = {
    description = "Tailscale HTTPS for Brass: Token Era";
    after = ["tailscaled.service" "brass-token-era.service"];
    wants = ["tailscaled.service" "brass-token-era.service"];
    wantedBy = ["multi-user.target"];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = "60s";
      ExecStartPre = "${config.services.tailscale.package}/bin/tailscale wait --timeout=45s";
      ExecStart = "${pkgs.util-linux}/bin/flock /run/tailscale-serve.lock ${config.services.tailscale.package}/bin/tailscale serve --bg --https=${toString httpsPort} --set-path=/ http://127.0.0.1:${toString backendPort}";
      Restart = "on-failure";
      RestartSec = "5s";
    };
  };
}
