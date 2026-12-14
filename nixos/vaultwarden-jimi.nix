{
  config,
  pkgs,
  ...
}: let
  backendPort = 8221;
  httpsPort = 8222;
  # Passkey login and PRF vault unlock (dani-garcia/vaultwarden#7784, based on 1.37.5).
  vaultwardenPasskeys = pkgs.vaultwarden.overrideAttrs (finalAttrs: _: {
    version = "1.37.5-pr7784";
    src = pkgs.fetchFromGitHub {
      owner = "akh1lb";
      repo = "vaultwarden";
      rev = "6e7d1984b1e6f1aafcf9e30df48f65680ace1ee0";
      hash = "sha256-Zg6XvnAt3HaB27aNIhk7coRtL1kNe9LoEYszMIHU338=";
    };
    cargoDeps = pkgs.rustPlatform.fetchCargoVendor {
      inherit (finalAttrs) pname version src;
      hash = "sha256-3dvbcQuBtu5DRstCE7Sux9KJYbQgwG32yu7PbyKfqo4=";
    };
    preCheck = ''
      export SSL_CERT_FILE=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
    '';
  });
in {
  assertions = [
    {
      assertion = config.networking.hostName == "jimi-hendnix";
      message = "vaultwarden-jimi.nix must only be imported on jimi-hendnix";
    }
  ];
  age.secrets.vaultwarden-environment-file = {
    file = ./secrets/vaultwarden-environment-file.age;
    owner = "vaultwarden";
  };

  services.vaultwarden = {
    enable = true;
    package = vaultwardenPasskeys;
    backupDir = "/var/backup/vaultwarden";
    environmentFile = config.age.secrets.vaultwarden-environment-file.path;
    config = {
      DOMAIN = "https://jimi-hendnix.taileb3aad.ts.net:${toString httpsPort}";
      ROCKET_ADDRESS = "127.0.0.1";
      ROCKET_PORT = backendPort;
      SIGNUPS_ALLOWED = false;
    };
  };

  systemd.services.vaultwarden-serve = {
    description = "Tailscale HTTPS for Vaultwarden";
    after = ["tailscaled.service" "vaultwarden.service"];
    wants = ["tailscaled.service" "vaultwarden.service"];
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
