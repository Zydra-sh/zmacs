# zmacs as a nixpkgs overlay: flake output overlays.default.
#
#   pkgs.zpkm-emacs                    the views and their Emacs (nix/zmacs.nix)
#   (pkgs.emacsPackagesFor e).zydra-layer, so also pkgs.emacs.pkgs.zydra-layer
#                                      Zydra's look for your own Emacs
final: prev: {
  zpkm-emacs = (import ./zmacs.nix { pkgs = final; }).package;
  emacsPackagesFor =
    emacs:
    (prev.emacsPackagesFor emacs).overrideScope (
      efinal: _: { zydra-layer = (import ./layer.nix { pkgs = final; epkgs = efinal; }).package; }
    );
}
