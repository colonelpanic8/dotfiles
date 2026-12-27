{
  config,
  lib,
  makeEnable,
  pkgs,
  ...
}: let
  # Alerts from Cloud Monitoring start once the service account's key is here.
  gcpKey = ./secrets/alert-investigator-gcp.json.age;
  hasGcp = builtins.pathExists gcpKey;
  antigravityToken = ./secrets/t3code-antigravity-token.age;
  hasAntigravity = builtins.pathExists antigravityToken;
  python = pkgs.python3.withPackages (p: [p.google-auth p.requests]);
  investigator =
    pkgs.runCommand "alert-investigator" {
      nativeBuildInputs = [(pkgs.python3.withPackages (p: [p.google-auth p.pytest p.requests]))];
    } ''
      mkdir -p $out/lib
      cp ${./alert-investigator/alert_investigator.py} $out/lib/alert_investigator.py
      cp ${./alert-investigator/test_alert_investigator.py} test_alert_investigator.py
      PYTHONDONTWRITEBYTECODE=1 PYTHONPATH=$out/lib \
        python3 -m pytest -q -p no:cacheprovider test_alert_investigator.py
    '';
  # What the agent can run inside its sandbox.
  agentPath = lib.makeBinPath (with pkgs; [
    antigravity-cli
    bashInteractive
    claude-code
    coreutils
    curl
    diffutils
    findutils
    gawk
    gitMinimal
    gnugrep
    gnused
    google-cloud-sdk
    gzip
    jq
    python3
    ripgrep
    ruff
  ]);
  # Exclude Google Play's pre-launch robot both from the issue search and
  # when selecting fresh events from groups that also affect real users.
  sentryEvents = "level:[error,fatal] !os.build:QKR1.191246.002";
  settings = {
    cooldown_hours = 24;
    gcp_project = "railbird-infra";
    agent = {
      provider = "agy";
      model = "gemini-4-neon-high";
      timeout_minutes = 45;
      max_per_day = 12;
    };
    reviewer = {
      provider = "claude";
      model = "claude-opus-5-6";
      effort = "high";
      timeout_minutes = 15;
    };
    auto_merge = {
      enabled = true;
      repos = ["railbird"];
      allowed_prefixes = ["railbird/" "tests/"];
      denied_patterns = [
        ".gitea/"
        ".github/"
        "terraform/"
        "alembic/"
        "nix/"
        "bin/"
        "scripts/"
        "flake.nix"
        "flake.lock"
        "pyproject.toml"
        "uv.lock"
      ];
      max_files = 15;
      max_lines = 400;
      required_checks = ["No Python" "Python"];
      ci_timeout_minutes = 45;
      image_check = "Build and push container images to the artifact store";
      image_timeout_minutes = 45;
      deploy_workflow = "deploy-api.yaml";
      deploy_check = "Deploy API (canary -> prod)";
      deploy_timeout_minutes = 45;
    };
    slack = {
      channel = "C07DX9VCUKB"; # #prod-alerts
      incident_responders = ["U05N3JJ8UKU"]; # Ivan
      threads = {
        poll_seconds = 60;
        lookback_days = 7;
        max_per_day = 24;
        provider = "claude";
        model = "claude-opus-5-6";
        effort = "low";
        timeout_minutes = 3;
      };
    };
    gitea = {
      url = "https://dev.railbird.ai";
      owner = "railbird";
      bot = "alert-bot";
      bot_email = "alert-bot@noreply.dev.railbird.ai";
      repos = ["railbird" "railbird-mobile"];
    };
    repo_hints = {
      gcp = "railbird, the backend and its Terraform";
      sentry = "railbird-mobile, the React Native app; the API it calls is in railbird";
    };
    sources =
      lib.optionalAttrs hasGcp {
        gcp.subscription = "projects/railbird-infra/subscriptions/monitoring-alerts-investigator";
      }
      // {
        sentry = {
          url = "https://us.sentry.io";
          org = "railbird";
          query = "is:unresolved ${sentryEvents}";
          event_query = sentryEvents;
          min_users = 1;
          poll_minutes = 5;
          spike_events = 5;
          spike_minutes = 60;
        };
      };
  };
  configFile = (pkgs.formats.toml {}).generate "alert-investigator.toml" settings;
in
  makeEnable config "myModules.alertInvestigator" false {
    age.secrets.alert-investigator.file = ./secrets/alert-investigator.json.age;
    age.secrets.alert-investigator-gcp = lib.mkIf hasGcp {file = gcpKey;};
    age.secrets.alert-investigator-antigravity = lib.mkIf hasAntigravity {file = antigravityToken;};

    environment.etc."alert-investigator/config.toml".source = configFile;

    systemd.services.alert-investigator = {
      description = "Investigate production alerts with an agent";
      after = ["network-online.target"];
      wants = ["network-online.target"];
      wantedBy = ["multi-user.target"];
      restartTriggers = [configFile];
      path = [pkgs.bubblewrap pkgs.gitMinimal];
      environment = {
        AGENT_PATH = agentPath;
        PYTHONUNBUFFERED = "1";
      };
      serviceConfig = {
        ExecStart = "${python}/bin/python3 ${investigator}/lib/alert_investigator.py --config /etc/alert-investigator/config.toml";
        Restart = "always";
        RestartSec = 30;
        DynamicUser = true;
        StateDirectory = "alert-investigator";
        StateDirectoryMode = "0700";
        LoadCredential =
          ["secrets.json:${config.age.secrets.alert-investigator.path}"]
          ++ lib.optional hasGcp "gcp.json:${config.age.secrets.alert-investigator-gcp.path}"
          ++ lib.optional hasAntigravity "antigravity-token:${config.age.secrets.alert-investigator-antigravity.path}";
        # The agent has network access, so keep it off this machine, the LAN
        # and the tailnet. 127.0.0.53 is systemd-resolved.
        IPAddressDeny = ["localhost" "link-local" "multicast" "10.0.0.0/8" "172.16.0.0/12" "192.168.0.0/16" "100.64.0.0/10" "fc00::/7"];
        IPAddressAllow = ["127.0.0.53/32"];
        ProtectHome = true;
        ProtectSystem = "strict";
        NoNewPrivileges = true;
        CapabilityBoundingSet = "";
        MemoryMax = "6G";
        CPUWeight = 20;
        IOWeight = 20;
      };
    };
  }
