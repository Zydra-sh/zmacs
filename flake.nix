{
  description = "zmacs: ZPKM's Emacs. Notes, Calendar, Inbox and Brain on Denote and Org, agent jobs for Zydra, and Zydra's look for your own Emacs";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";

  outputs =
    { nixpkgs, ... }:
    let
      eachSystem = nixpkgs.lib.genAttrs [
        "x86_64-linux"
        "aarch64-linux"
      ];
      zmacsFor = system: import ./nix/zmacs.nix { pkgs = nixpkgs.legacyPackages.${system}; };
      layerFor =
        system:
        import ./nix/layer.nix {
          pkgs = nixpkgs.legacyPackages.${system};
          inherit (zmacsFor system) epkgs;
        };
    in
    {
      # import ./nix/zmacs.nix with your own pkgs (Zydra builds its guest's
      # this way): { pkgs, emacs ? emacs-nox without native-comp } ->
      # { emacs, package, check, epkgs }.
      lib.zmacs = import ./nix/zmacs.nix;

      overlays.default = import ./nix/overlay.nix;
      nixosModules.default = ./nix/nixos.nix;
      homeManagerModules.default = ./nix/home-manager.nix;

      packages = eachSystem (system: {
        default = (zmacsFor system).package;
        zpkm-emacs = (zmacsFor system).package;
        # The Emacs the views run on: emacs-nox with Denote.
        emacs = (zmacsFor system).emacs;
        zydra-layer = (layerFor system).package;
      });

      checks = eachSystem (system: {
        # ERT for the views, jobs, notes and context, then a PTY smoke of
        # the daemon and each view.
        zpkm-emacs = (zmacsFor system).check;
        # Byte-compile with warnings as errors, then ERT for the layer.
        zydra-layer = (layerFor system).check;
      });
    };
}
