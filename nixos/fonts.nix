{
  pkgs,
  config,
  lib,
  ...
}: let
  cfg = config.myModules.fonts;
  isFull = cfg.profile == "full";
  minimalFonts = with pkgs; [
    dejavu_fonts
    font-awesome
    nerd-fonts.iosevka
    nerd-fonts.symbols-only
  ];
  fullFonts = with pkgs; [
    cascadia-code
    emacs-all-the-icons-fonts
    joypixels
    fira-code
    fira-mono
    noto-fonts-color-emoji
    roboto
    source-code-pro
    source-sans-pro
    source-serif-pro
    twemoji-color-font
    nerd-fonts.jetbrains-mono
    nerd-fonts.fantasque-sans-mono
    nerd-fonts.victor-mono
  ];
in {
  options.myModules.fonts = {
    enable = lib.mkOption {
      default = true;
      type = lib.types.bool;
      description = "Enable managed font packages and fontconfig defaults.";
    };
    profile = lib.mkOption {
      type = lib.types.enum ["minimal" "full"];
      default = "full";
      description = ''
        Select the lightweight icon/monospace font set (used by appliances and
        rescue media) or the complete workstation font collection.
      '';
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      fonts.packages = minimalFonts;
    }
    (lib.mkIf isFull {
      # Enable the gtk icon cache
      gtk.iconCache.enable = true;

      nixpkgs.config.joypixels.acceptLicense = true;

      fonts = {
        packages = fullFonts;
        fontconfig = {
          hinting.autohint = true;
          antialias = true;
          allowBitmaps = true;
          useEmbeddedBitmaps = true;
          defaultFonts = {
            monospace = ["JetBrains Mono"];
            sansSerif = ["Roboto"];
            serif = ["Source Serif Pro"];
          };
        };
      };
    })
  ]);
}
