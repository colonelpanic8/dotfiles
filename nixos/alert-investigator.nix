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
  settings = {
    cooldown_hours = 24;
    gcp_project = "railbird-infra";
    agent = {
      model = "claude-opus-5-6";
      effort = "high";
      timeout_minutes = 45;
      max_per_day = 12;
    };
    slack.channel = "C07DX9VCUKB"; # #prod-alerts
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
          query = "is:unresolved level:[error,fatal]";
          min_users = 1;
          poll_minutes = 5;
        };
      };
  };
  configFile = (pkgs.formats.toml {}).generate "alert-investigator.toml" settings;
in
  makeEnable config "myModules.alertInvestigator" false {
    age.secrets.alert-investigator.file = ./secrets/alert-investigator.json.age;
    age.secrets.alert-investigator-gcp = lib.mkIf hasGcp {file = gcpKey;};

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
          ++ lib.optional hasGcp "gcp.json:${config.age.secrets.alert-investigator-gcp.path}";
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
