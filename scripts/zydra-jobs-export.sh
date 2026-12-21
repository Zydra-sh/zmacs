#!@shell@
# zydra-jobs-export DIR FROM TO: the agent jobs (org headings tagged
# :agent:) in DIR/*.org as JSON on stdout, with their times between FROM and
# TO (unix seconds).  Exit 0 with the JSON, 2 when DIR has no org files, 1
# with one line on stderr otherwise.
#
# Zydra's elisp only: -Q skips your Emacs config and site files, no file's
# local variables are read, nothing in a file runs.  stdin is /dev/null, so
# anything that would ask a question fails instead of waiting.
exec @emacs@/bin/emacs --batch -Q -L @lisp@ -l zydra-jobs -f zydra-jobs-export-batch -- "$@" </dev/null
