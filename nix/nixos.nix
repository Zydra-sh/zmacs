# zmacs for NixOS: flake output nixosModules.default.
#
#   programs.zmacs.enable = true;  # zydra-emacs-view, zydra-emacs-daemon, zydra-jobs-export
#
# Zydra's look for your own Emacs is per user: the home-manager module
# (programs.zmacs.look), or epkgs.zydra-layer from the overlay.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.programs.zmacs;
in
{
  options.programs.zmacs = {
    enable = lib.mkEnableOption ''
      zmacs's views for every user: zydra-emacs-view (Notes, Calendar, Inbox
      in a terminal, on its own Emacs daemon), zydra-emacs-daemon and
      zydra-jobs-export'';

    package = lib.mkOption {
      type = lib.types.package;
      default = (import ./zmacs.nix { inherit pkgs; }).package;
      defaultText = lib.literalMD "zpkm-emacs built with this `pkgs`";
      description = "The zmacs package (zpkm-emacs).";
    };
  };

  config = lib.mkIf cfg.enable { environment.systemPackages = [ cfg.package ]; };
}
