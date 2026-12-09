{lib, ...}: {
  # TODO: reenable
  # security.pam.sshAgentAuth.enable = true;
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    nssmdns6 = true;
    openFirewall = lib.mkDefault true;
    settings.publish = {
      disable-publishing = false;
      disable-user-service-publishing = false;
      publish-domain = true;
      publish-workstation = true;
      publish-addresses = true;
      publish-hinfo = true;
    };
    extraServiceFiles = {
      ssh = ''
        <?xml version="1.0" standalone='no'?><!--*-nxml-*-->
        <!DOCTYPE service-group SYSTEM "avahi-service.dtd">
        <service-group>
          <name replace-wildcards="yes">%h</name>
          <service>
            <type>_ssh._tcp</type>
            <port>22</port>
          </service>
        </service-group>
      '';
    };
  };

  services.openssh = {
    enable = true;
    hostKeys = [
      {
        path = "/etc/ssh/ssh_host_ed25519_key";
        type = "ed25519";
      }
      {
        path = "/etc/ssh/ssh_host_mldsa44_ed25519_key";
        type = "mldsa44-ed25519";
      }
    ];
    settings = {
      AllowAgentForwarding = true;
      AllowTcpForwarding = true;
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      X11Forwarding = lib.mkDefault true;
    };
  };

  system.activationScripts.removeRsaHostKey = ''
    rm -f /etc/ssh/ssh_host_rsa_key /etc/ssh/ssh_host_rsa_key.pub
  '';

  programs.ssh = {
    # OpenSSH rejects the systemd proxy snippet when the Nix store is mounted
    # with remapped ownership (as on the shared dotfiles hosts), preventing all
    # ordinary SSH commands before host matching even begins. We do not use
    # systemd-ssh-proxy; direct DNS/Tailscale hostnames cover the fleet.
    systemd-ssh-proxy.enable = false;
    forwardX11 = false;
    setXAuthLocation = true;
    knownHosts = {
      github = {
        hostNames = ["github.com" "gist.github.com"];
        publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl";
      };
      gitlab = {
        hostNames = ["gitlab.com"];
        publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAfuCHKVTjquxvt6CM6tdG4SLp1Btn/nOeHHE5UOzRdf";
      };
    };
  };
}
