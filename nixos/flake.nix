{
  inputs = {
    nixpkgs = {
      url = "github:NixOS/nixpkgs/nixos-unstable";
    };

    nixpkgs-stable = {
      url = "github:NixOS/nixpkgs/nixos-26.05";
    };

    repowise = {
      url = "github:repowise-dev/repowise/73c82764c8554a26b39853602aab023c81b2d014";
      flake = false;
    };

    pyproject-nix = {
      url = "github:pyproject-nix/pyproject.nix/ddc400a6883b042646d0940e65971bb7f7e96107";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    uv2nix = {
      url = "github:pyproject-nix/uv2nix/ddca81d752e29c063eaa914e040c3ec56ed39558";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.pyproject-nix.follows = "pyproject-nix";
    };

    pyproject-build-systems = {
      url = "github:pyproject-nix/build-system-pkgs/953d35d03a51dbecaf3feb3fb679eb63e90ebeb4";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.pyproject-nix.follows = "pyproject-nix";
      inputs.uv2nix.follows = "uv2nix";
    };

    flake-utils = {
      url = "github:numtide/flake-utils";
      inputs.systems.follows = "systems";
    };

    systems = {url = "github:nix-systems/default";};

    dux-shell = {
      url = "github:colonelpanic8/dux-shell/assembled";
      inputs.nixpkgs.follows = "nixpkgs";
      # Month grid task markers, needed by the calendar-task-markers topic.
      inputs.dank-qml-common.url = "github:colonelpanic8/dux-qml-common/month-grid-task-markers";
      # The embedded Quickshell runtime with the tray patches (watcherAddress,
      # contextMenu, icon fixes), assembled by ~/projects/dux-qt-base-assembly.
      inputs.dux-qt-base.url = "github:colonelpanic8/dux-qt-base/assembled";
    };

    # Topic branch adding external providers and declarative external accounts.
    dux-calendar = {
      url = "github:colonelpanic8/dux-calendar/external-provider";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    dux-greeter = {
      url = "github:duxlabs-dev/dux-greeter";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    quickshell-tray = {
      url = "github:colonelpanic8/quickshell/23b10e05227327c386d5f00abb9678323885bf7f";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    dank-ai-usage = {
      url = "github:colonelpanic8/DankAIUsage/feat/bar-text-layout";
      flake = false;
    };

    git-ignore-nix = {
      url = "github:hercules-ci/gitignore.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/preview.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixos-hardware = {url = "github:colonelpanic8/nixos-hardware/my-master";};

    nixos-wsl = {
      url = "github:nix-community/NixOS-WSL";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    google-messages-bridge = {
      url = "github:colonelpanic8/google-messages-multidevice-bridge";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    computer-use-linux = {
      url = "github:agent-sh/computer-use-linux";
      flake = false;
    };

    cua-driver = {
      url = "github:trycua/cua";
      inputs = {
        nixpkgs.follows = "nixpkgs-stable";
        flake-utils.follows = "flake-utils";
      };
    };

    git-sync-rs = {
      url = "github:colonelpanic8/git-sync-rs";
      inputs = {
        flake-utils.follows = "flake-utils";
        rust-overlay.url = "github:oxalica/rust-overlay";
        rust-overlay.inputs.nixpkgs.follows = "nixpkgs";
      };
    };

    fenix = {
      url = "github:nix-community/fenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    rbw-passkey.url = "github:colonelpanic8/rbw/passkey-login";

    gocryptfs-tray = {
      url = "github:colonelpanic8/gocryptfs-tray";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        fenix.follows = "fenix";
      };
    };

    keepbook = {
      url = "github:colonelpanic8/keepbook";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        fenix.follows = "fenix";
      };
    };

    rynkbench = {
      url = "github:colonelpanic8/rynkbench";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        # bluer 0.16 does not compile with stable rustc from 2026-11 on.
        fenix.url = "github:nix-community/fenix/d17fa5c004217ac6e51da9a8c2d2b79b0ed37109";
        fenix.inputs.nixpkgs.follows = "nixpkgs";
      };
    };

    git-blame-rank = {
      url = "github:colonelpanic8/git-blame-rank";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        fenix.follows = "fenix";
      };
    };

    ghostty-visor = {
      url = "github:colonelpanic8/ghostty-visor";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        fenix.follows = "fenix";
      };
    };

    freefall = {
      url = "github:colonelpanic8/freefall";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        fenix.follows = "fenix";
      };
    };

    # Its own nixpkgs and fenix: the web client builds with the dioxus-cli and
    # wasm-bindgen its lock pins.
    dominion-arena.url = "github:colonelpanic8/dominion-arena";
    tgg-dominion = {
      url = "github:colonelpanic8/tgg-dominion";
      inputs.dominion-arena.follows = "dominion-arena";
    };

    org-agenda-api = {
      url = "github:colonelpanic8/org-agenda-api";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        git-sync-rs.follows = "git-sync-rs";
        emacs-overlay.inputs.nixpkgs.follows = "nixpkgs";
        mova.follows = "mova";
      };
    };

    mova = {
      url = "github:colonelpanic8/mova";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        org-agenda-api.follows = "org-agenda-api";
      };
    };

    lastfm-edit = {
      url = "github:colonelpanic8/lastfm-edit";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        rust-overlay.follows = "git-sync-rs/rust-overlay";
      };
    };

    gmcli = {
      url = "github:colonelpanic8/gmcli";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    voxtype = {
      url = "github:peteonrails/voxtype";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    kanshi-sni = {
      url = "github:taffybar/kanshi-sni";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
      };
    };

    chrome-favicon-dbus = {
      url = "github:taffybar/chrome-favicon-dbus";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Keep Hyprland's release and separately exposed dependencies on the exact
    # revisions from the release lock. Plugins follow this input so they build
    # against the exact same Hyprland ABI.
    hyprland = {
      url = "git+https://github.com/hyprwm/Hyprland?submodules=1&rev=11cbc6c577b84ffb1edf4df3fc5b6128c3ae6947";
      inputs = {
        aquamarine.follows = "aquamarine";
        hyprutils.follows = "hyprutils";
      };
    };

    aquamarine = {
      url = "github:hyprwm/aquamarine/9887f39574f2afeae3aeb6687db6cd0c030ccf94";
      inputs = {
        hyprutils.follows = "hyprutils";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
      };
    };
    hyprcursor.follows = "hyprland/hyprcursor";
    hyprgraphics.follows = "hyprland/hyprgraphics";
    hyprlang.follows = "hyprland/hyprlang";
    hyprutils = {
      url = "github:hyprwm/hyprutils/7e1f69209cd910615d0573a93fa970408f643539";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.systems.follows = "systems";
    };
    hyprlock = {
      url = "github:hyprwm/hyprlock/67fcb792c0ba89ded31d3b0685e4a5723cb7046f";
      inputs = {
        hyprgraphics.follows = "hyprgraphics";
        hyprlang.follows = "hyprlang";
        hyprutils.follows = "hyprutils";
        hyprwayland-scanner.follows = "hyprland/hyprwayland-scanner";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
      };
    };
    xdg-desktop-portal-hyprland = {
      url = "github:hyprwm/xdg-desktop-portal-hyprland/85450448ea40a54ec4f10bd607e68019d8f5cc41";
      inputs = {
        aquamarine.follows = "aquamarine";
        hyprgraphics.follows = "hyprgraphics";
        hyprtoolkit.follows = "hyprland/hyprtoolkit";
        hyprland-protocols.follows = "hyprland/hyprland-protocols";
        hyprlang.follows = "hyprlang";
        hyprutils.follows = "hyprutils";
        hyprwayland-scanner.follows = "hyprland/hyprwayland-scanner";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
      };
    };

    hyprNStack = {
      url = "github:colonelpanic8/hyprNStack?ref=codex/hyprnstack-combined-0.57";
      inputs = {
        hyprland.follows = "hyprland";
        nixpkgs.follows = "nixpkgs";
      };
    };

    hyprexpo = {
      # Pinned: the live-preview backend (c19cc94+) installs a shouldRenderWindow
      # hook that fires on every window/popup commit and SEGVs during normal use
      # (CPopup::visible -> shouldRenderWindow). 8bafe0d is the last commit before
      # that feature.
      url = "github:colonelpanic8/hyprexpo/8bafe0dbc7c26a3269f7e0fa01e3fa3cf54a3161";
      inputs.hyprland.follows = "hyprland";
    };

    hyprwinview = {
      url = "github:colonelpanic8/hyprwinview/810766594aa697cb4a18e984ff79dffa6aef9cb3";
      inputs.hyprland.follows = "hyprland";
    };

    hyprtasking = {
      url = "github:raybbian/hyprtasking/ad97f082d661f521f783749c50caad9e2509f9d8";
      inputs = {
        hyprland.follows = "hyprland";
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
      };
    };

    hypr-workspace-history = {
      url = "github:colonelpanic8/hypr-workspace-history/8a12c9d95528716b9040d0fc4a8a56ef43be4862";
      inputs.hyprland.follows = "hyprland";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    hypr-dynamic-cursors = {
      # Upstream pin for Hyprland v0.57.0–v0.57.2 (main tracks post-0.57.2 refactors).
      url = "github:VirtCode/hypr-dynamic-cursors/244cf683175f43c4144c8131972b810deaa7b977";
      inputs = {
        hyprland.follows = "hyprland";
        nixpkgs.follows = "nixpkgs";
      };
    };

    hyprglass = {
      url = "github:colonelpanic8/hyprglass?ref=codex/hyprland-0.55-compat";
      flake = false;
    };

    hyprsaver = {
      # Packaged locally (packages/hyprsaver); upstream's committed flake.lock
      # contains stub hashes and cannot be evaluated as a flake input.
      url = "github:maravexa/hyprsaver";
      flake = false;
    };

    hyprscratch = {
      url = "github:colonelpanic8/hyprscratch/reapply-rules-on-toggle";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    railbird = {
      url = "git+ssh://gitea@dev.railbird.ai:1123/railbird/railbird.git?shallow=1";
      flake = false;
    };

    railbird-secrets = {
      url = "git+ssh://gitea@dev.railbird.ai:1123/railbird/secrets-flake.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        agenix.follows = "agenix";
      };
    };

    xmonad = {
      url = "github:xmonad/xmonad";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        git-ignore-nix.follows = "git-ignore-nix";
      };
    };

    xmonad-river = {
      url = "github:colonelpanic8/xmonad/xmonad-river";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        unstable.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        git-ignore-nix.follows = "git-ignore-nix";
      };
    };

    xmonad-contrib = {
      url = "github:IvanMalison/xmonad-contrib/withMyChanges";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        git-ignore-nix.follows = "git-ignore-nix";
        xmonad.follows = "xmonad";
      };
    };

    imalison-taffybar = {
      url = "path:../dotfiles/config/taffybar";
      inputs = {
        flake-utils.follows = "flake-utils";
        xmonad.follows = "xmonad";
      };
    };

    notifications-tray-icon = {
      url = "github:colonelpanic8/notifications-tray-icon";
      inputs = {
        flake-utils.follows = "flake-utils";
        git-ignore-nix.follows = "git-ignore-nix";
        nixpkgs.follows = "nixpkgs";
      };
    };

    rlru = {
      url = "github:rlrml/rlru";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        fenix.follows = "fenix";
      };
    };

    vscode-server = {
      url = "github:nix-community/nixos-vscode-server";
    };

    nixified-ai = {
      url = "github:nixified-ai/flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixtheplanet.url = "github:matthewcroughan/nixtheplanet";

    # No `follows` here or on claude-code-nix: both publish prebuilt binaries to
    # their own cachix, built against their own locked nixpkgs. Overriding it
    # changes the store path and forces a local rebuild of every artifact.
    codex-cli-nix = {
      url = "github:sadjow/codex-cli-nix/main";
    };

    codex-desktop-linux = {
      # Fork carrying the external-browser-access feature (openai/codex#57641).
      url = "github:colonelpanic8/codex-desktop-linux/external-browser-access";
      # An older glibc than the system Mesa's breaks its GL and crashes Hyprland;
      # see t3code-desktop in overlays.nix.
      inputs.nixpkgs.follows = "nixpkgs";
    };

    eva = {
      url = "github:colonelpanic8/eva/4b58d8020f64cc0627834f572f2effe970fcbc39";
    };

    paseo = {
      url = "github:colonelpanic8/paseo/assembled";
    };

    hermes-agent = {
      url = "github:NousResearch/hermes-agent";
    };

    claude-code-nix = {
      url = "github:sadjow/claude-code-nix";
    };

    ccusage-fleet = {
      url = "github:Open330/ccusage-fleet/v0.3.0";
      flake = false;
    };

    # The personal assembly is generated from manifest.toml in the dedicated
    # colonelpanic8/t3code-assembly repository.
    #
    # Pin by REV, never by branch: generated assembly branches move on rebuild.
    # Each rebuild also pushes a dated tag, so older revs stay fetchable.
    t3code = {
      url = "github:colonelpanic8/t3code/3bdcaaf0b25a68ec0e80be765ae0ac31a1dc87b7";
      # No nixpkgs.follows: its pnpmDeps hash depends on the fetchPnpmDeps
      # version, so build against the nixpkgs its own flake.lock pins.
      inputs = {
        flake-utils.follows = "flake-utils";
      };
    };

    # Shared portable USB stick and family installer. rescue-usb layers Ivan's
    # account and credentials on top of it.
    nixos-portable = {
      url = "github:colonelpanic8/nixos-portable";
      inputs.flake-utils.follows = "flake-utils";
    };

    claude-desktop = {
      url = "github:aaddrick/claude-desktop-debian";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    heroic-games-launcher = {
      url = "github:colonelpanic8/HeroicGamesLauncher?ref=colonelpanic/epic-multi-account-switching";
      flake = false;
    };

    grub2-themes = {
      url = "github:vinceliuice/grub2-themes";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs @ {
    self,
    nixpkgs,
    home-manager,
    nixtheplanet,
    agenix,
    org-agenda-api,
    flake-utils,
    ...
  }: let
    # Nixpkgs PR patches - just specify PR number and hash
    nixpkgsPRPatches = [
      # Example:
      # {
      #   pr = 1234;
      #   hash = "sha256-...";
      # }
    ];

    # Custom patches that don't fit the PR template
    nixpkgsCustomPatches = [];

    # Home-manager PR patches - just specify PR number and hash
    homeManagerPRPatches = [];

    # Custom home-manager patches that don't fit the PR template
    homeManagerCustomPatches = [];

    prPatchesToPatches = repo:
      map (p: {
        url = "https://patch-diff.githubusercontent.com/raw/${repo}/pull/${toString p.pr}.patch";
        inherit (p) hash;
      });

    allNixpkgsPatches = (prPatchesToPatches "NixOS/nixpkgs" nixpkgsPRPatches) ++ nixpkgsCustomPatches;
    allHomeManagerPatches = (prPatchesToPatches "nix-community/home-manager" homeManagerPRPatches) ++ homeManagerCustomPatches;

    # Patched sources are architecture-independent, so build them for the
    # evaluating machine rather than the target: aarch64 hosts then evaluate on
    # x86_64 without an aarch64 builder. Pure evaluation falls back to the target.
    patchedSources = targetSystem: let
      pkgs = nixpkgs.legacyPackages.${builtins.currentSystem or targetSystem};
      patchSource = name: src: patches:
        if patches == []
        then src
        else
          pkgs.applyPatches {
            inherit name src;
            patches = map pkgs.fetchpatch patches;
          };
    in {
      nixpkgs = patchSource "nixpkgs-patched" nixpkgs allNixpkgsPatches;
      home-manager = patchSource "home-manager-patched" home-manager allHomeManagerPatches;
    };

    perSystem = import ./flake/per-system.nix {
      inherit self inputs nixpkgs org-agenda-api agenix;
    };

    orgAgendaApiRev = builtins.substring 0 7 (org-agenda-api.rev or "unknown");
    dotfilesRev = builtins.substring 0 7 (self.rev or self.dirtyRev or "dirty");
    orgAgendaApiImageName = "org-agenda-api:colonelpanic-${orgAgendaApiRev}-${dotfilesRev}";

    machinesFilepath = ./machines;
    machineFilenames = builtins.filter (nixpkgs.lib.hasSuffix ".nix") (builtins.attrNames (builtins.readDir machinesFilepath));
    machineNameFromFilename = filename: builtins.head (builtins.split "\\." filename);
    machineNames = map machineNameFromFilename machineFilenames;
    machineModules = machine: [
      machine
      agenix.nixosModules.default
      nixtheplanet.nixosModules.macos-ventura
    ];
    mkConfigurationParams = filename: {
      name = machineNameFromFilename filename;
      value.baseModules = machineModules (machinesFilepath + ("/" + filename));
    };
    defaultConfigurationParams =
      builtins.listToAttrs (map mkConfigurationParams machineFilenames);
    customParams = {
      air-gapped-pi = {
        system = "aarch64-linux";
      };
      railbird-sf = {
        specialArgs = {
          orgAgendaApiContainer = (perSystem "x86_64-linux").packages.colonelpanic-org-agenda-api;
          inherit orgAgendaApiImageName;
        };
      };
    };
    mkConfig = {
      system ? "x86_64-linux",
      baseModules ? [],
      modules ? [],
      specialArgs ? {},
      ...
    }: let
      patched = patchedSources system;
      # Without patches, skip import-from-derivation entirely. With them, evaluate
      # the patched flake under the input's source info, so versionSuffix and
      # nixpkgs.flake.source still match a normal flake build.
      patchedNixpkgsFlake = let
        self = nixpkgs.sourceInfo // {outPath = "${patched.nixpkgs}";} // outputs;
        outputs = (import "${patched.nixpkgs}/flake.nix").outputs {inherit self;};
      in
        self;
      nixosSystem =
        if allNixpkgsPatches == []
        then nixpkgs.lib.nixosSystem
        else patchedNixpkgsFlake.lib.nixosSystem;
      inputs' =
        if allHomeManagerPatches == []
        then inputs
        else
          inputs
          // {
            home-manager =
              home-manager
              // {
                nixosModules =
                  home-manager.nixosModules
                  // {
                    home-manager = import "${patched.home-manager}/nixos";
                  };
                outPath = "${patched.home-manager}";
              };
          };
    in
      nixosSystem {
        inherit system;
        modules = baseModules ++ modules;
        specialArgs =
          rec {
            inputs = inputs';
            inherit machineNames;
            makeEnable = (import ./make-enable.nix) nixpkgs.lib;
            keys = import ../nix-shared/keys.nix;
          }
          // specialArgs;
      };
  in
    {
      nixConfig = import ./flake/nix-config.nix;
      nixosConfigurations =
        (builtins.mapAttrs (
            machineName: params: let
              machineParams =
                if builtins.hasAttr machineName customParams
                then (builtins.getAttr machineName customParams)
                else {};
            in
              mkConfig (params // machineParams)
          )
          defaultConfigurationParams)
        // {
          marquee = mkConfig {
            system = "aarch64-linux";
            baseModules = machineModules ./machines/appliances/marquee.nix;
          };
          # Only the modules it imports itself, not the default machine set.
          rescue-usb = mkConfig {baseModules = [./machines/rescue-usb.nix];};
        };
    }
    // flake-utils.lib.eachDefaultSystem perSystem;
}
