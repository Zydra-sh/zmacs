#!@shell@
# Zydra's Emacs daemon (server name "zydra"), in the foreground for a service
# manager.  Views connect with: emacsclient -s zydra -t -e '(zydra-view "notes")'
#
# If your layer (~/.config/zydra/emacs/init.el or own-config) fails to load,
# the daemon exits with status 3 and starts again here without it; the error
# lands in ~/notes/inbox.org.
emacs=@emacs@/bin/emacs
lisp=@lisp@

ZYDRA_EMACS_SAFE= "$emacs" --fg-daemon=zydra -Q -L "$lisp" -l zydra-daemon -f zydra-daemon-start
status=$?
if [ "$status" -eq 3 ]; then
  ZYDRA_EMACS_SAFE=1 exec "$emacs" --fg-daemon=zydra -Q -L "$lisp" -l zydra-daemon -f zydra-daemon-start
fi
exit "$status"
