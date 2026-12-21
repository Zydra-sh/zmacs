# zmacs, ZPKM's Emacs (ZPKM spec v2 section 6, v1 section 5): the daemon's
# elisp, its start scripts and the Emacs it runs on.
#
#   emacs    emacs-nox with the pinned packages (Denote, from nixpkgs)
#   package  share/emacs/site-lisp/zydra-*.el{,c}, byte-compiled with warnings
#            as errors, bin/zydra-emacs-daemon, bin/zydra-emacs-view (a
#            view in this terminal, starting the daemon when none answers)
#            and bin/zydra-jobs-export
#   check    the ERT tests against that build, then a PTY smoke: the daemon
#            from bin/zydra-emacs-daemon, each view in emacsclient -t on a
#            pty, the screen read back with pyte
{
  pkgs,
  # Without native compilation and mailutils: 162 MiB more in Zydra's guest
  # image instead of 806 MiB (gcc and libgccjit at run time); the views
  # are byte-compiled elisp and need neither.
  emacs ? pkgs.emacs-nox.override {
    withNativeCompilation = false;
    withMailutils = false;
  },
}:
let
  emacsWithPackages = emacs.pkgs.withPackages (epkgs: [ epkgs.denote ]);
  dot = "${pkgs.graphviz-nox}/bin/dot";
  lisp = [
    ../lisp/zydra-context.el
    ../lisp/zydra-notes.el
    ../lisp/zydra-jobs.el
    ../lisp/zydra-look.el
    ../lisp/zydra-calendar.el
    ../lisp/zydra-views.el
    ../lisp/zydra-init.el
    ../lisp/zydra-daemon.el
  ];
  package = pkgs.runCommand "zpkm-emacs" { nativeBuildInputs = [ emacsWithPackages ]; } ''
    lisp=$out/share/emacs/site-lisp
    mkdir -p $lisp $out/bin
    ${pkgs.lib.concatMapStrings (file: "cp ${file} $lisp/${baseNameOf file}\n") lisp}
    substituteInPlace $lisp/zydra-views.el --replace-fail '"@dot@"' '"${dot}"'
    (cd $lisp && emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
      -f batch-byte-compile *.el)
    substitute ${../scripts/zydra-emacs-daemon.sh} $out/bin/zydra-emacs-daemon \
      --replace-fail @shell@ ${pkgs.runtimeShell} \
      --replace-fail @emacs@ ${emacsWithPackages} \
      --replace-fail @lisp@ $lisp
    chmod +x $out/bin/zydra-emacs-daemon
    substitute ${../scripts/zydra-emacs-view.sh} $out/bin/zydra-emacs-view \
      --replace-fail @shell@ ${pkgs.runtimeShell} \
      --replace-fail @emacs@ ${emacsWithPackages} \
      --replace-fail @setsid@ ${pkgs.util-linux}/bin/setsid \
      --replace-fail @sleep@ ${pkgs.coreutils}/bin/sleep \
      --replace-fail @out@ $out
    chmod +x $out/bin/zydra-emacs-view
    substitute ${../scripts/zydra-jobs-export.sh} $out/bin/zydra-jobs-export \
      --replace-fail @shell@ ${pkgs.runtimeShell} \
      --replace-fail @emacs@ ${emacsWithPackages} \
      --replace-fail @lisp@ $lisp
    chmod +x $out/bin/zydra-jobs-export
  '';
  python = pkgs.python3.withPackages (ps: [ ps.pyte ]);
  # The daemon tests and the smoke need ptys; the build sandbox has /dev/pts.
  check =
    pkgs.runCommand "zpkm-emacs-check"
      {
        nativeBuildInputs = [
          emacsWithPackages
          python
        ];
      }
      ''
        mkdir tests && cd tests
        cp ${package}/share/emacs/site-lisp/* .
        cp ${../tests/zydra-context-tests.el} zydra-context-tests.el
        cp ${../tests/zydra-notes-tests.el} zydra-notes-tests.el
        cp ${../tests/zydra-jobs-tests.el} zydra-jobs-tests.el
        cp ${../tests/zydra-views-tests.el} zydra-views-tests.el
        export ZYDRA_EMACS_DAEMON=${package}/bin/zydra-emacs-daemon
        export ZYDRA_JOBS_EXPORT=${package}/bin/zydra-jobs-export
        HOME=$TMPDIR emacs -Q --batch -L . -l zydra-context-tests -l zydra-notes-tests \
          -l zydra-jobs-tests -l zydra-views-tests -f ert-run-tests-batch-and-exit
        python3 ${../tests/zydra-smoke.py} ${package}/bin/zydra-emacs-daemon ${emacsWithPackages}/bin/emacsclient
        touch $out
      '';
in
{
  inherit package check;
  emacs = emacsWithPackages;
  # That Emacs's package set, for the layer (nix/layer.nix).
  epkgs = emacs.pkgs;
}
