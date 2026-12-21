#!/usr/bin/env python3
"""PTY smoke for Zydra's Emacs daemon and its views.

usage: zydra-smoke.py BIN/zydra-emacs-daemon BIN/emacsclient

Starts the daemon the way the desktop does, in a new HOME with a few notes,
opens each view with `emacsclient -s zydra -t -e '(zydra-view "...")'` on a
pty, reads the screen back through pyte and checks the text, the window
title and that the header row is drawn in the colours the terminal
reported.  In Calendar it presses j and fills in a daily job, reads jobs.org
back through bin/zydra-jobs-export and moves the job with
zydra-org-reschedule.  Then it types into the older of two view frames, on
terminals that answer queries like Kitty, that answer only DA1, and that never
answer, and checks which frame got the keys (Emacs bug#81894).
"""

import datetime
import fcntl
import json
import os
import pty
import re
import struct
import subprocess
import sys
import tempfile
import termios
import threading
import time

import pyte

DAEMON, CLIENT = sys.argv[1], sys.argv[2]
EXPORT = os.path.join(os.path.dirname(DAEMON), "zydra-jobs-export")
HOME = tempfile.mkdtemp(prefix="zydra-smoke")
RUN = os.path.join(HOME, "run")
os.mkdir(RUN, 0o700)
NOTES = os.path.join(HOME, "notes")
ENV = {k: v for k, v in os.environ.items() if not k.startswith("XDG_")}
ENV.update(HOME=HOME, XDG_RUNTIME_DIR=RUN, LANG="C.UTF-8")
ENV.pop("COLORTERM", None)
# The socket by absolute path, as the cloud desktop runs it (its daemon is in
# a sandbox and puts the socket in a folder the desktop binds in, 0700).
SERVER = os.path.join(HOME, "zydra-emacs", "server")
os.makedirs(os.path.dirname(SERVER), mode=0o700)
ENV["ZYDRA_EMACS_SERVER"] = SERVER
COLUMNS, LINES = 100, 30

# What each kind of terminal answers.  Kitty answers DA1, DA2, XTVERSION and
# the colour queries (foreground, background, the 16 ANSI colours); a plain
# VT100-style terminal answers DA1 only.
PALETTE = ["1a1310", "cc0403", "19cb00", "cecb00", "0d73cc", "cb1ed1", "0dcdcd", "ecdbc4",
           "767676", "f2201f", "23fd00", "fffd00", "1a8fff", "fd28ff", "14ffff", "ffffff"]
ANSWERS = {
    "kitty": [
        (re.compile(rb"\x1b\[0?c"), b"\x1b[?62;22;52c"),
        (re.compile(rb"\x1b\[>0?c"), b"\x1b[>1;4000;39c"),
        (re.compile(rb"\x1b\[>0?q"), b"\x1bP>|kitty(0.39.1)\x1b\\"),
        (re.compile(rb"\x1b\]11;\?(?:\x1b\\|\x07)"), b"\x1b]11;rgb:1a1a/1313/1010\x1b\\"),
        (re.compile(rb"\x1b\]10;\?(?:\x1b\\|\x07)"), b"\x1b]10;rgb:ecec/dbdb/c4c4\x1b\\"),
        (re.compile(rb"\x1b\]4;(\d+);\?(?:\x1b\\|\x07)"),
         lambda m: b"\x1b]4;%s;rgb:%s\x1b\\" % (m.group(1), "/".join(
             PALETTE[int(m.group(1))][i:i + 2] for i in (0, 2, 4)).encode())),
    ],
    "da1": [(re.compile(rb"\x1b\[0?c"), b"\x1b[?62;22c")],
    "silent": [],
}


def fail(message, term=None):
    print("FAIL:", message)
    if term:
        print(term.dump())
    sys.exit(1)


class Term:
    """emacsclient -t on a pty, its screen drawn by pyte."""

    def __init__(self, *args, term="xterm-256color", answers="kitty", cmd=None, columns=COLUMNS):
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", LINES, columns, 0, 0))
        self.master = master
        self.answers = ANSWERS[answers]
        self.screen = pyte.Screen(columns, LINES)
        # pyte answers nothing itself (the answers above do), and its DA
        # handler trips over CSI > c.
        self.screen.report_device_attributes = lambda *args, **kwargs: None
        self.stream = pyte.ByteStream(self.screen)
        self.lock = threading.Lock()
        env = dict(ENV, TERM=term)
        self.proc = subprocess.Popen(
            cmd or [CLIENT, "-s", SERVER, "-t", *args], stdin=slave, stdout=slave, stderr=slave,
            env=env, start_new_session=True,
            preexec_fn=lambda: fcntl.ioctl(0, termios.TIOCSCTTY, 0))
        os.close(slave)
        TERMS.append(self)
        threading.Thread(target=self._read, daemon=True).start()

    def _read(self):
        while True:
            try:
                data = os.read(self.master, 65536)
            except OSError:
                return
            if not data:
                return
            for pattern, answer in self.answers:
                for match in pattern.finditer(data):
                    os.write(self.master, answer(match) if callable(answer) else answer)
            with self.lock:
                self.stream.feed(data)

    def text(self):
        with self.lock:
            return "\n".join(line.rstrip() for line in self.screen.display)

    def title(self):
        with self.lock:
            return self.screen.title

    def background(self, row, column):
        """The background colour of a cell: "default", a name, or 6 hex digits."""
        with self.lock:
            return self.screen.buffer[row][column].bg

    def dump(self):
        return "title: %r\n%s" % (self.title(), self.text())

    def wait_for(self, *texts, timeout=30):
        deadline = time.time() + timeout
        while time.time() < deadline:
            screen = self.text()
            if all(text in screen for text in texts):
                return
            time.sleep(0.2)
        fail("expected %r on screen" % (texts,), self)

    def send(self, data):
        os.write(self.master, data)

    def wait_closed(self, timeout=10):
        try:
            self.proc.wait(timeout)
        except subprocess.TimeoutExpired:
            fail("emacsclient still running after Ctrl+W", self)

    def kill(self):
        if self.proc.poll() is None:
            self.proc.kill()
            self.proc.wait()
        if self in TERMS:
            TERMS.remove(self)
            os.close(self.master)


TERMS = []


def ask(form):
    """Evaluate FORM in the daemon; what emacsclient printed."""
    out = subprocess.run([CLIENT, "-s", SERVER, "--eval", form], env=ENV,
                         capture_output=True, text=True, timeout=30)
    if out.returncode != 0:
        fail("emacsclient --eval %s: %s%s" % (form, out.stdout, out.stderr))
    return out.stdout.strip()


def write(name, text):
    with open(os.path.join(NOTES, name), "w") as f:
        f.write(text)


os.mkdir(NOTES)
write("20261201T090000--rome-trip__travel.org",
      "#+title:      Rome trip\n#+filetags:   :travel:\n\nTrains.  Then [[denote:20261210T090000][groceries]].\n")
write("20261210T090000--groceries.org", "#+title:      Groceries\n\nBuy bread.\n")
write("inbox.org", "#+title: Inbox\n\n* Reply to Maria\n")


LOG = open(os.path.join(HOME, "daemon.log"), "w")
SOCKET = SERVER


def start_daemon():
    daemon = subprocess.Popen([DAEMON], env=ENV, stdout=LOG, stderr=subprocess.STDOUT)
    deadline = time.time() + 60
    while not os.path.exists(SOCKET):
        if daemon.poll() is not None or time.time() > deadline:
            LOG.flush()
            fail("daemon didn't start: " + open(LOG.name).read())
        time.sleep(0.1)
    return daemon


def stop_daemon(daemon):
    for term in list(TERMS):
        term.kill()
    subprocess.run([CLIENT, "-s", SERVER, "--eval", "(kill-emacs)"], env=ENV,
                   capture_output=True, timeout=30)
    try:
        daemon.wait(10)
    except subprocess.TimeoutExpired:
        daemon.kill()
        daemon.wait()


def new_job(term):
    """Calendar's j: a daily job written to jobs.org, which the export reads
    and zydra-org-reschedule moves."""
    today = datetime.date.today()
    term.send(b"j")
    term.wait_for("Job's title:")
    term.send(b"Smoke job\r")
    term.wait_for("When (")
    term.send(today.isoformat().encode() + b" 07:30\r")
    term.wait_for("Repeat (")
    term.send(b"daily\r")
    term.wait_for("Instruction:")
    term.send(b"Summarize the inbox.\r")
    term.wait_for("Calendar", "Smoke job")
    print("== after j\n%s" % term.dump())
    path = os.path.join(NOTES, "jobs.org")
    text = open(path).read()
    match = re.fullmatch(
        r"#\+title: Jobs\n\n\* TODO Smoke job :agent:\n"
        r"SCHEDULED: <%s 07:30 \+1d>\n:PROPERTIES:\n:ID:       ([-0-9a-f]{36})\n:END:\n"
        r"Summarize the inbox\.\n" % today.strftime("%Y-%m-%d %a"), text)
    if not match:
        fail("jobs.org after j: %r" % text, term)
    job_id = match.group(1)

    midnight = datetime.datetime.combine(today, datetime.time())
    start = int(midnight.timestamp())
    out = subprocess.run([EXPORT, NOTES, str(start), str(start + 3 * 86400)], env=ENV,
                         capture_output=True, text=True, timeout=60)
    if out.returncode != 0 or out.stderr:
        fail("zydra-jobs-export: %d %s" % (out.returncode, out.stderr))
    jobs = [job for job in json.loads(out.stdout)["jobs"] if job["id"] == job_id]
    first = int(midnight.replace(hour=7, minute=30).timestamp())
    if len(jobs) != 1 or jobs[0]["next"][:1] != [first] or jobs[0]["body"] != "Summarize the inbox.":
        fail("zydra-jobs-export: %s" % out.stdout)
    print("export: %s" % json.dumps(jobs[0]))

    tomorrow = today + datetime.timedelta(days=1)
    move = json.dumps({"file": "jobs.org", "id": job_id, "timestamp": tomorrow.isoformat() + " 09:00"})
    if json.loads(json.loads(ask("(zydra-org-reschedule %s)" % json.dumps(move)))) != {"file": path}:
        fail("zydra-org-reschedule")
    if "SCHEDULED: <%s 09:00 +1d>\n" % tomorrow.strftime("%Y-%m-%d %a") not in open(path).read():
        fail("jobs.org after zydra-org-reschedule: %r" % open(path).read())


daemon = start_daemon()
print("daemon up")
try:
    # A calendar entry for today, through the single-writer function, the
    # answer decoded twice the way agentd decodes it.
    today = datetime.date.today().isoformat()
    entry = json.dumps({"file": "calendar.org", "heading": "Call the dentist",
                        "scheduled": today + " 10:00"})
    printed = ask("(zydra-org-add-entry %s)" % json.dumps(entry))
    answer = json.loads(json.loads(printed))
    if answer != {"file": os.path.join(NOTES, "calendar.org")}:
        fail("zydra-org-add-entry answered %r" % printed)
    if ask("(zydra-notes-ping)") != "t":
        fail("zydra-notes-ping")

    # At 130 columns Notes has its reading pane (the newest note, linked
    # from Rome trip); at 100 Calendar is an agenda.
    for view, texts, title, columns in [
        ("notes", ["Notes", "Ctrl+N", "Rome trip", "Groceries", "#travel", "Linked from: Rome trip"], "Notes", 130),
        ("calendar", ["Calendar", "10:00", "Call the dentist"], "Calendar", COLUMNS),
        ("inbox", ["Inbox", "Reply to Maria"], "Inbox", COLUMNS),
    ]:
        term = Term("-e", '(zydra-view "%s")' % view, columns=columns)
        term.wait_for(*texts)
        if term.title() != title:
            fail("title %r, expected %r" % (term.title(), title), term)
        print("== %s view\n%s" % (view, term.dump()))
        # The header row's segment is drawn in the colours the terminal
        # reported: the accent's tint over the bar, in truecolor.
        segment = term.background(0, 1)
        if not re.fullmatch(r"[0-9a-f]{6}", segment):
            fail("the header's segment has background %r, not the theme's" % segment, term)
        colours = ask("zydra-look-colors")
        if '"#1a1310"' not in colours or '"#0d73cc"' not in colours:
            fail("zydra-look-colors after the answers: %s" % colours, term)
        if view == "notes":
            # Enter opens the newest note, Esc comes back, Ctrl+N makes one.
            term.send(b"\r")
            # The note in the window (its header has Esc back), not the pane.
            term.wait_for("Esc", "back", "Buy bread", "Linked from: Rome trip")
            if term.title() != "Groceries":
                fail("an open note's title is %r" % term.title(), term)
            term.send(b"\x1b")
            term.wait_for("Rome trip", "travel", "Ctrl+N")
            if term.title() != "Notes":
                fail("Esc left the title at %r" % term.title(), term)
            term.send(b"\x0e")
            term.wait_for("New note's title:")
            term.send(b"Smoke test\r")
            term.wait_for("Tags, spaces between")
            term.send(b"smoke\r")
            # The front matter shows as the note's banner; the file has it.
            term.wait_for("Smoke test", "#smoke")
            if "#+title" in term.text():
                fail("the front matter shows", term)
            if term.title() != "Smoke test":
                fail("a new note's title is %r" % term.title(), term)
            made = [name for name in os.listdir(NOTES) if name.endswith("--smoke-test__smoke.org")]
            if len(made) != 1 or not open(os.path.join(NOTES, made[0])).read().startswith("#+title:      Smoke test\n"):
                fail("the new note's file: %r" % made, term)
            print("== after Enter, Esc and Ctrl+N\n%s" % term.dump())
        if view == "calendar":
            new_job(term)
            # Wide, the Calendar is the week in day columns, today's lit.
            wide = Term("-e", '(zydra-view "calendar")', columns=150)
            today_name = datetime.date.today().strftime("%a %-d")
            wide.wait_for(today_name, "10:00 Call the")
            days = wide.text().splitlines()[1]
            if days.split() != [part for day in range(7) for part in
                                (datetime.date.today() - datetime.timedelta(days=datetime.date.today().weekday() - day)).strftime("%a %-d").split()]:
                fail("the week's days: %r" % days, wide)
            print("== calendar, 150 columns\n%s" % wide.dump())
            wide.send(b"\x17")
            wide.wait_closed()
            wide.kill()
        term.send(b"\x17")  # Ctrl+W closes the window.
        term.wait_closed()
        term.kill()

    brain = os.path.join(HOME, "brain.svg")
    if json.loads(ask('(zydra-brain-export "%s")' % brain)) != brain:
        fail("zydra-brain-export didn't answer its path")
    svg = open(brain).read()
    if "<svg" not in svg or "Rome trip" not in svg or 'class="edge"' not in svg:
        fail("brain.svg lacks the notes or their link")
    print("brain.svg: %d bytes" % len(svg))
finally:
    stop_daemon(daemon)

# Keys typed into the older of two frames: which frame runs them?  Each time
# on a fresh daemon: open a view, open a second one, then type into the first,
# which hasn't had a key yet.
results = {}
for answers, term_type, marker in [("kitty", "xterm-256color", "QZXK"),
                                   ("da1", "tmux-256color", "QZXD"),
                                   ("silent", "xterm-256color", "QZXN")]:
    daemon = start_daemon()
    try:
        older = Term("-e", '(zydra-view "note:20261210T090000")', term=term_type, answers=answers)
        older.wait_for("Groceries", "Buy bread")
        newer = Term("-e", '(zydra-view "notes")', term=term_type, answers=answers)
        newer.wait_for("Notes", "Groceries")
        time.sleep(3)  # past Emacs's 2 s wait for answers to its own queries
        older.send(marker.encode())
        time.sleep(2)
        landed = ask('(with-current-buffer (get-file-buffer "%s") (and (string-search "%s" (buffer-string)) t))'
                     % (os.path.join(NOTES, "20261210T090000--groceries.org"), marker))
        results[answers] = landed == "t"
        print("%s terminal (TERM=%s): keys typed into the older frame ran %s"
              % (answers, term_type, "there" if results[answers] else "in the newer frame"))
    finally:
        stop_daemon(daemon)
if not (results["kitty"] and results["da1"]):
    fail("keys typed into an older frame ran in the newer one: %r" % results)

# bin/zydra-emacs-view (the local desktop's launcher rows) with no daemon
# running: it starts one and shows the view.
view = Term(cmd=[os.path.join(os.path.dirname(DAEMON), "zydra-emacs-view"), "inbox"])
try:
    view.wait_for("Inbox", "Reply to Maria", timeout=60)
    print("zydra-emacs-view started the daemon and showed the Inbox")
finally:
    view.kill()
    subprocess.run([CLIENT, "-s", SERVER, "--eval", "(kill-emacs)"], env=ENV, capture_output=True, timeout=30)

print("smoke passed")
