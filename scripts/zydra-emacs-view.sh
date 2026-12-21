#!@shell@
# zydra-emacs-view VIEW: the Notes, Calendar or Inbox view in this terminal,
# or `note ID`, the note with that Denote identifier (Brain opens notes so),
# on the zydra Emacs daemon, which it starts when none answers (the local
# desktop's launcher runs this; the cloud desktop starts its daemon itself).
client=@emacs@/bin/emacsclient
server=${ZYDRA_EMACS_SERVER:-zydra}
usage() {
  echo "usage: zydra-emacs-view notes|calendar|inbox|note ID" >&2
  exit 2
}
case "$1" in
  notes | calendar | inbox)
    [ $# -eq 1 ] || usage
    view=$1
    ;;
  note)
    [ $# -eq 2 ] || usage
    case "$2" in
      [0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]T[0-9][0-9][0-9][0-9][0-9][0-9]) view="note:$2" ;;
      *) usage ;;
    esac
    ;;
  *) usage ;;
esac
if ! "$client" -s "$server" -e t >/dev/null 2>&1; then
  printf 'Starting Emacs...\n'
  @setsid@ @out@/bin/zydra-emacs-daemon </dev/null >/dev/null 2>&1 &
  tries=0
  until "$client" -s "$server" -e t >/dev/null 2>&1; do
    tries=$((tries + 1))
    if [ "$tries" -gt 150 ]; then
      echo "Emacs didn't start: run zydra-emacs-daemon in a terminal to see why."
      exit 1
    fi
    @sleep@ 0.2
  done
fi
exec "$client" -s "$server" -t -e "(zydra-view \"$view\")"
