{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  domain = "dominion-arena.duckdns.org";
  lanAddress = "192.168.0.214";
  backendPort = 47317;
  # Where rocket-sense-jimi.nix's SNI map sends this name.
  tlsPort = 45445;
  tggBot = lib.getExe inputs.tgg-dominion.packages.${pkgs.stdenv.hostPlatform.system}.default;
  # The Dominion app's own files (its network, libTGGAndroid.so, an Android /system),
  # which are never in the store: copied to this host by hand.
  tggFiles = "/home/imalison/projects/tgg-dominion";
  # Tactician (dominion-zero): promoted binary + checkpoint copied out of the live training tree.
  tacticianDir = "/home/imalison/.local/state/dominion/tactician";
  tacticianBin = "${tacticianDir}/dominion-zero";
  tacticianModel = "${tacticianDir}/model.pt";
  tacticianMeta = "${tacticianDir}/model.json";
  tacticianSocket = "/run/tactician/infer.sock";
  tacticianPython = "/home/imalison/projects/dominion-zero/.venv/bin/python";
  tacticianRuntimeLibs = lib.makeLibraryPath [
    pkgs.stdenv.cc.cc.lib
    pkgs.zlib
  ];
  # Antigravity seats sign in from their own copy of the token: `agy` run on the host
  # moves ~/.gemini's token file into the keyring, which would sign them all out.
  # Their conversations go in ~/.gemini all the same, where T3 Code counts usage.
  withSeatDirectories = p:
    if p.program == "antigravity"
    then
      p
      // {
        auth_dir = "/home/imalison/.local/state/dominion/antigravity-auth";
        conversations_dir = "/home/imalison/.gemini/antigravity-cli/conversations/dominion-arena";
      }
    else p;
in {
  imports = [inputs.dominion-arena.nixosModules.default];

  assertions = [
    {
      assertion = config.networking.hostName == "jimi-hendnix";
      message = "dominion-arena-jimi.nix must only be imported on jimi-hendnix";
    }
  ];

  age.secrets.dominion-online-astra-password.file = ./secrets/dominion-online-astra-password.age;

  services.dominion = {
    enable = true;
    syncAssets = true;
    onlinePasswordCredential = "/var/lib/private/dominion-online-password.cred";
    onlineAccounts.astra = {
      account = "AstraDominion";
      owner = "colonelpanic8";
      exclusive = true;
      passwordFile = config.age.secrets.dominion-online-astra-password.path;
      settings = {
        resume = true;
        min_opponent_level = 46;
      };
    };
    onlineAccounts.sol = {
      account = "SolDominion";
      owner = "colonelpanic8";
      exclusive = true;
      encryptedCredential = "/var/lib/private/dominion-online-sol-password.cred";
      settings.resume = true;
    };
    settings = {
      listen = "127.0.0.1";
      port = backendPort;
      public_url = "https://${domain}";
      # nginx is the only client: it names the real one in X-Forwarded-For.
      trust_proxy = true;
      agent_seats_per_day = 0;
      # These accounts' bots may play the server's agents. Each account and its bots
      # together have one such game at a time. Mastermind is Pai Sho's.
      agent_limits = [
        {
          player = "Mastermind";
          games_at_once = 1;
        }
        {
          player = "dominaite";
          games_at_once = 1;
        }
      ];
      # TGG's network knows no Arcana. Used until an admin's set_agent_cards writes
      # /var/lib/dominion/config/agent-cards.toml.
      agent_excluded_cards."TGG Search" = ["Arcana"];
      # No forfeit for a slow decision: an agent whose provider is down waits instead.
      decision_minutes = 0;
      keep_finished_days = 0;
      registration = false;
      # They make invite codes in the Account tab; a code registers someone despite registration = false.
      admins = ["colonelpanic8"];
      guests = false;
      online_enabled = true;
      online_owner = "colonelpanic8";
      online_account = "colonelpanic8";
      online_exclusive = true;
      online_resume = true;
    };
    agents = {
      enable = true;
      user = "imalison";
      # Keep the experimental strategy rules and use the detailed opening prompts.
      playbook = pkgs.applyPatches {
        name = "dominion-playbook-experiment";
        src = pkgs.fetchFromGitHub {
          owner = "colonelpanic8";
          repo = "dominion-playbook";
          rev = "390ca0bd87c7bb2312d3255fc9d234b623542890";
          hash = "sha256-81Z5DEWykTpdOFNP5FzLiCLfQ2NYTMw8lDOho2vdCa0=";
        };
        patches = [
          (pkgs.fetchurl {
            url = "https://github.com/colonelpanic8/dominion-playbook/commit/ae1a8e185dbe3f5c433afa9934d122585e02b99a.patch";
            hash = "sha256-piZUPu3mUac/w6/mdDp1Ei3r7tOVxtXjwA1qhq16AK4=";
          })
          # The coach-series skill, for coached series.
          (pkgs.fetchurl {
            url = "https://github.com/colonelpanic8/dominion-playbook/commit/582b51969afcea1423a5dfd9534d15e15f6a9d89.patch";
            hash = "sha256-zHWhZyWVX1EUa/Vieut7Df+WYpT3f+4Okxo+jBC0l1s=";
          })
        ];
      };
      # TGG Search reads the game it plays from the server's snapshot.
      readGames = true;
      settings.clock_aware = {
        analyst = "Neon High";
        target_seconds = 45;
        background = true;
      };
      claude = pkgs.claude-code;
      codex = pkgs.codex;
      antigravity = pkgs.antigravity-cli;
      # The Ultra plan's monthly API credits, in Railbird's Console organization.
      anthropic = {
        apiKeyCredential = "/var/lib/private/dominion-anthropic-api-key.cred";
        workspace = "wrkspc_015TZphZF8bVV6GtDbuHUzpK";
      };
      catalogs = map withSeatDirectories (import "${inputs.dominion-arena}/nix/catalogs.nix");
      profiles = map withSeatDirectories (
        import "${inputs.dominion-arena}/nix/agents.nix"
        ++ [
          {
            name = "Opus API High";
            program = "anthropic";
            model = "claude-opus-5-5";
            effort = "high";
          }
          {
            name = "Opus 5.6 API High";
            program = "anthropic";
            model = "claude-opus-5-6";
            effort = "high";
          }
          {
            name = "Sonnet 5.6 API High";
            program = "anthropic";
            model = "claude-sonnet-5-6";
            effort = "high";
          }
          {
            name = "Fable API High";
            program = "anthropic";
            model = "claude-fable-5-2";
            effort = "high";
          }
          {
            name = "Hydrogen High";
            program = "antigravity";
            model = "gemini-4-hydrogen-high";
          }
          {
            name = "Neon High";
            program = "antigravity";
            model = "gemini-4-neon-high";
            playbook_supplements = ["neon"];
          }
          # The Dominion app's network, run in its own ARM code under qemu.
          {
            name = "TGG Search";
            program = "external";
            command = tggBot;
            args = ["--work" tggFiles "--search-iterations" "800" "--search-threads" "8" "--state-dir" "/var/lib/dominion/games" "join"];
            about = "TGG's network with search over Arena's engine";
          }
          {
            name = "TGG Policy";
            program = "external";
            command = tggBot;
            args = ["--work" tggFiles "join"];
            about = "TGG's network alone";
          }
          # Tactician: our Set Transformer + Gumbel MCTS model (dominion-zero).
          {
            name = "Tactician Search";
            program = "external";
            command = tacticianBin;
            args = ["join" "--socket" tacticianSocket "--state-dir" "/var/lib/dominion/games" "--search-sims" "128" "--determinizations" "16"];
            metadata_file = tacticianMeta;
            about = "Set Transformer with Gumbel MCTS (128 sims, 16 worlds)";
          }
          {
            name = "Tactician Policy";
            program = "external";
            command = tacticianBin;
            args = ["join" "--socket" tacticianSocket "--state-dir" "/var/lib/dominion/games" "--search-sims" "0"];
            metadata_file = tacticianMeta;
            about = "Set Transformer policy network (no search)";
          }
        ]
      );
    };
  };

  systemd.services.dominion-tactician = {
    description = "Tactician (dominion-zero) neural inference server";
    wantedBy = ["multi-user.target"];
    before = ["dominion-agents.service"];
    environment = {
      LD_LIBRARY_PATH = "/run/opengl-driver/lib:${tacticianRuntimeLibs}";
    };
    serviceConfig = {
      ExecStart = "${tacticianPython} -m dominion_zero.infer_server --checkpoint ${tacticianModel} --socket ${tacticianSocket} --device cuda";
      User = "imalison";
      RuntimeDirectory = "tactician";
      RuntimeDirectoryMode = "0750";
      Restart = "always";
      RestartSec = 5;
    };
  };

  systemd.services.dominion-agents.wants = ["dominion-tactician.service"];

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
