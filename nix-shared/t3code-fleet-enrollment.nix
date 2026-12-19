let
  family = import ./t3code-family.nix;
  malisonlaptop = family.alex.hosts.malisonlaptop;
  alexMacbook = family.alex.hosts.alexanders-macbook-air;
in
  (import ./t3code-fleet.nix)
  ++ [
    {
      inherit (malisonlaptop) environmentId label;
      httpBaseUrl = malisonlaptop.url;
      wsBaseUrl = builtins.replaceStrings ["https://"] ["wss://"] malisonlaptop.url;
      reuseEnrollment = true;
    }
    {
      environmentId = "fleet:alexanders-macbook-air";
      label = "alexanders-macbook-air";
      httpBaseUrl = "https://${alexMacbook.sshHost}/";
      wsBaseUrl = "wss://${alexMacbook.sshHost}/";
      sshUser = alexMacbook.sshUser;
    }
  ]
