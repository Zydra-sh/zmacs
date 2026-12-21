# zmacs for home-manager: flake output homeManagerModules.default.
#
#   programs.zmacs.enable = true;       # the views: zydra-emacs-view and the daemon on PATH
#   programs.zmacs.look.enable = true;  # Zydra's look in your own Emacs (programs.emacs)
#
# Both are off by default. With them off the module adds nothing.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (lib) mkEnableOption mkIf mkMerge mkOption types;
  cfg = config.programs.zmacs;
  look = cfg.look;
  symbols = values: "'(${lib.concatStringsSep " " values})";
  palette = lib.concatStrings (lib.mapAttrsToList (name: hex: " (${name} . \"${hex}\")") look.ownPalette);
in
{
  options.programs.zmacs = {
    enable = mkEnableOption ''
      zmacs's views: zydra-emacs-view (Notes, Calendar, Inbox in a terminal,
      on its own Emacs daemon), zydra-emacs-daemon and zydra-jobs-export on
      PATH. Zydra's local desktop lists Notes, Calendar and Inbox in its
      launcher when zydra-emacs-view is on PATH'';

    package = mkOption {
      type = types.package;
      default = (import ./zmacs.nix { inherit pkgs; }).package;
      defaultText = lib.literalMD "zpkm-emacs built with this `pkgs`";
      description = "The zmacs package (zpkm-emacs).";
    };

    look = {
      enable = mkEnableOption ''
        Zydra's look in your own Emacs (home-manager's programs.emacs): a
        theme from your palette or Zydra's, Zydra's header row with keycaps
        in Org, agenda and Dired buffers, your agenda as a week grid and your
        Denote notes as a list with a reading pane. M-x zydra-layer-mode
        turns it off and on again'';

      parts = mkOption {
        type = types.listOf (types.enum [ "theme" "header" "agenda" "notes" ]);
        default = [ "theme" "header" "agenda" "notes" ];
        example = [ "agenda" "notes" ];
        description = ''
          Which parts to turn on: `theme` (faces from the palette), `header`
          (the header row), `agenda` (M-x zydra-layer-week, also "z" in
          org-agenda's dispatcher) and `notes` (M-x zydra-layer-notes).
        '';
      };

      palette = mkOption {
        type = types.enum [ "own" "zydra" ];
        default = "own";
        description = ''
          `own`: the colours in `ownPalette` (Doom One's where it has none).
          `zydra`: the Zydra desktop's Dark and Light presets.
        '';
      };

      ownPalette = mkOption {
        type = types.attrsOf types.str;
        default = { };
        example = {
          bg = "#282c34";
          fg = "#bbc2cf";
          accent = "#a9a1e1";
          violet = "#a9a1e1";
        };
        description = ''
          Your theme's colours as `#rrggbb`, by name: bg, fg, alt-bg,
          alt-fg, accent, base0 to base8, red, orange, green, teal, yellow,
          blue, magenta, violet, cyan, pink. Missing names take Doom One's.
        '';
      };

      variant = mkOption {
        type = types.enum [ "dark" "light" ];
        default = "dark";
        description = "Dark or Light at start; M-x zydra-layer-toggle-variant switches.";
      };

      truecolorTerminal = mkOption {
        type = types.bool;
        default = true;
        description = ''
          Start the Emacs daemon (services.emacs) with COLORTERM=truecolor,
          so `emacsclient -t` frames in Kitty, foot or WezTerm get the exact
          colours instead of the nearest of 256. Emacs takes a terminal
          frame's colour depth from the daemon's environment, not the
          client's. Turn it off for a terminal without 24-bit colour.
        '';
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable { home.packages = [ cfg.package ]; })
    (mkIf look.enable {
      assertions = [
        {
          assertion = config.programs.emacs.enable;
          message = ''
            programs.zmacs.look adds the zydra-layer package to programs.emacs.
            Turn on programs.emacs, or add epkgs.zydra-layer to your own Emacs
            (the zmacs overlay) and (zydra-layer-mode 1) to your init.
          '';
        }
      ];
      programs.emacs.extraPackages = epkgs: [ (import ./layer.nix { inherit pkgs epkgs; }).package ];
      programs.emacs.extraConfig = ''
        (require 'zydra-layer)
        (setq zydra-layer-parts ${symbols look.parts}
              zydra-layer-palette '${look.palette}
              zydra-layer-variant '${look.variant}
              zydra-layer-own-palette '(${palette}))
        (zydra-layer-mode 1)
      '';
      systemd.user.services.emacs.Service.Environment = mkIf (look.truecolorTerminal && config.services.emacs.enable) [ "COLORTERM=truecolor" ];
    })
  ];
}
