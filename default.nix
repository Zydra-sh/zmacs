# ZPKM's elisp for the guest's Emacs daemon (spec v2 section 6), byte-compiled
# with warnings as errors, and its ERT tests run against that build. For now
# that is zydra-context.el, which the prompt box asks what an Emacs view shows.
# package goes on the daemon's load path; check is a flake check.
{
  pkgs,
  emacs ? pkgs.emacs-nox,
}:
let
  package = pkgs.runCommand "zpkm-emacs" { nativeBuildInputs = [ emacs ]; } ''
    lisp=$out/share/emacs/site-lisp
    mkdir -p $lisp
    cp ${./zydra-context.el} $lisp/zydra-context.el
    cd $lisp
    emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
      -f batch-byte-compile zydra-context.el
  '';
  # The daemon test needs ptys; the build sandbox has /dev/pts.
  check = pkgs.runCommand "zpkm-emacs-check" { nativeBuildInputs = [ emacs ]; } ''
    mkdir tests && cd tests
    cp ${package}/share/emacs/site-lisp/* .
    cp ${./zydra-context-tests.el} zydra-context-tests.el
    HOME=$TMPDIR emacs -Q --batch -L . -l zydra-context-tests \
      -f ert-run-tests-batch-and-exit
    touch $out
  '';
in
{
  inherit package check;
}
