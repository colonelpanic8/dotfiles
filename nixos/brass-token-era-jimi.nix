{
  config,
  lib,
  pkgs,
  ...
}: let
  brassCheckout = "/home/imalison/projects/brass-token-era";
  brassFlake = builtins.getFlake "git+file://${brassCheckout}?rev=15b7753c08ffacfcfead87ce97269b45facfa0e9";
  backendPort = 47318;
  httpsPort = 8446;
  tailnetHost = "jimi-hendnix.taileb3aad.ts.net";
  domain = "brass-token-era.duckdns.org";
  lanAddress = "192.168.0.214";
  # Where rocket-sense-jimi.nix's SNI map sends this name.
  tlsPort = 45446;
  antigravityAuthDir = "/home/imalison/.local/state/dominion/antigravity-auth";
in {
  imports = [brassFlake.nixosModules.default];

  # The unattended upgrade runs as root without the checkout owner's sudo context.
  systemd.services.nixos-upgrade = lib.mkIf config.system.autoUpgrade.enable {
    environment.XDG_CONFIG_HOME = pkgs.writeTextDir "git/config" ''
      [safe]
          directory = ${brassCheckout}
    '';
  };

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
      mcp_hosts = [domain tailnetHost "100.114.206.79"];
      # Admins make invite codes; hosted agents run on Ivan's subscriptions.
      registration = "invite_only";
      admins = ["colonelpanic8" "imalison" "colonelpanic"];
      # nginx and tailscale serve are the only clients.
      trust_proxy = true;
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

  services.nginx.virtualHosts.${domain} = {
    enableACME = true;
    forceSSL = true;
    listen = [
      {
        addr = lanAddress;
        port = 80;
      }
      {
        addr = "127.0.0.1";
        port = tlsPort;
        ssl = true;
        extraParameters = ["proxy_protocol"];
      }
    ];
    extraConfig = ''
      set_real_ip_from 127.0.0.1;
      real_ip_header proxy_protocol;
    '';
    locations."/" = {
      proxyPass = "http://127.0.0.1:${toString backendPort}";
      # Event streams and MCP sessions stay open and are sent as they come.
      extraConfig = ''
        proxy_buffering off;
        proxy_read_timeout 1h;
      '';
    };
  };
}
