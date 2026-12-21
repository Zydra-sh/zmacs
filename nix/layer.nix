# zydra-layer: Zydra's look for your own Emacs (layer/zydra-layer*.el),
# built for one Emacs's package set.
#
#   package  the Emacs package `zydra-layer', for withPackages or
#            home-manager's programs.emacs.extraPackages
#   check    the five files byte-compiled with warnings as errors, then
#            the ERT tests (tests/zydra-layer-tests.el) against them
{
  pkgs,
  # The package set of the Emacs the layer goes into (emacs.pkgs).
  epkgs,
}:
let
  package = epkgs.trivialBuild {
    pname = "zydra-layer";
    version = "0.1.0";
    src = ../layer;
  };
  emacs = epkgs.emacsWithPackages (e: [ e.denote ]);
  check = pkgs.runCommand "zydra-layer-check" { nativeBuildInputs = [ emacs ]; } ''
    mkdir tests && cd tests
    cp ${../layer}/*.el .
    HOME=$TMPDIR emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
      -f batch-byte-compile *.el
    cp ${../tests/zydra-layer-tests.el} zydra-layer-tests.el
    HOME=$TMPDIR emacs -Q --batch -L . -l zydra-layer-tests -f ert-run-tests-batch-and-exit
    touch $out
  '';
in
{
  inherit package check;
}
