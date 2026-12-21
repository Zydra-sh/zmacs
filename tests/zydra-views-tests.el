;;; zydra-views-tests.el --- Tests for the views' look: colours, header, Notes, Calendar, Inbox, Brain  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; emacs -Q --batch -L DIR -l zydra-notes-tests -l zydra-views-tests -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'zydra-notes-tests)
(require 'zydra-views)

(defconst zydra-views-tests--light
  '(:foreground "#2b2b2b" :background "#f4f1ea"
    :palette ["#2b2b2b" "#cc0403" "#19cb00" "#cecb00" "#0d73cc" "#cb1ed1" "#0dcdcd" "#6b6b6b"
              "#767676" "#f2201f" "#23fd00" "#fffd00" "#1a8fff" "#fd28ff" "#14ffff" "#1a1a1a"])
  "Kitty's colours with the light theme the Boxy shots use.")

(defconst zydra-views-tests--now
  (encode-time (list 0 48 7 21 12 2026 nil -1 nil))
  "Monday 2026-12-21 07:48, local time.")

(defmacro zydra-views-tests--looking (colors &rest body)
  "Run BODY with the views' colours COLORS (nil: unknown) and now at
`zydra-views-tests--now', in an empty notes folder (`dir')."
  (declare (indent 1))
  `(let ((zydra-look-colors ,colors)
         (zydra-look--now zydra-views-tests--now)
         (zydra-look-file (make-temp-file "zydra-colors"))
         (zydra-look-change-hook nil))
     (unwind-protect
         (progn (zydra-look-apply)
                (zydra-notes-tests--in-folder ,@body))
       (delete-file zydra-look-file)
       (setq zydra-look-colors nil)
       (zydra-look-apply))))

(defun zydra-views-tests--shown ()
  "This buffer's text as it shows: display overlays in place of the text
they cover."
  (let ((pos (point-min)) (out ""))
    (while (< pos (point-max))
      (let ((overlay (seq-find (lambda (o) (overlay-get o 'display)) (overlays-at pos))))
        (if overlay
            (setq out (concat out (substring-no-properties (overlay-get overlay 'display)))
                  pos (overlay-end overlay))
          (let ((next (next-single-char-property-change pos 'display)))
            (setq out (concat out (buffer-substring-no-properties pos next))
                  pos next)))))
    out))

(defun zydra-views-tests--faces-at (string index)
  "The faces at INDEX of STRING, as a list."
  (let ((face (get-text-property index 'face string)))
    (if (and (listp face) (not (keywordp (car face)))) face (list face))))

;;;; Colours

(ert-deftest zydra-views-colours-come-from-the-terminals-answers ()
  "The terminal's answers to OSC 10, 11 and 4 become the views' colours:
the bar's segment is the accent's tint over the bar, as the desktop's."
  (zydra-views-tests--looking nil
    ;; With no answer, the faces are the terminal's named colours.
    (should (equal (face-attribute 'zydra-segment :background) "blue"))
    (zydra-look-take-answer "10;rgb:2b2b/2b2b/2b2b")
    (zydra-look-take-answer "11;rgb:f4/f1/ea")
    (dotimes (index 16)
      (zydra-look-take-answer (format "4;%d;%s" index
                                      (let ((hex (aref (plist-get zydra-views-tests--light :palette) index)))
                                        (format "rgb:%s/%s/%s" (substring hex 1 3) (substring hex 3 5) (substring hex 5 7))))))
    (zydra-look--settle)
    (should (equal zydra-look-colors zydra-views-tests--light))
    ;; The bar's glass over a light canvas is darker; the segment tints it with the accent.
    (let ((r (zydra-look-roles)))
      (should (equal (plist-get r :base) (zydra-look-mix "#f4f1ea" "#000000" (* (/ 32 255.0) (/ 224 255.0)))))
      (should (equal (face-attribute 'zydra-segment :background)
                     (zydra-look-mix (plist-get r :base) "#0d73cc" (/ 56 255.0))))
      (should (equal (face-attribute 'zydra-bar :background) (plist-get r :base)))
      ;; Text reads on its ground (WCAG 4.5:1).
      (should (>= (zydra-look-contrast (face-attribute 'zydra-segment :foreground)
                                       (face-attribute 'zydra-segment :background))
                  4.5))
      (should (>= (zydra-look-contrast (face-attribute 'zydra-accent :foreground) "#f4f1ea") 4.5)))
    ;; Kept for drawings made with no terminal (Brain).
    (should (equal (zydra-look-load) zydra-views-tests--light))))

(ert-deftest zydra-views-colours-answer-forms ()
  (should (equal (zydra-look-parse-color "rgb:ffff/8080/0000") "#ff8000"))
  (should (equal (zydra-look-parse-color "rgb:f/8/0") "#ff8800"))
  (should (equal (zydra-look-parse-color "#A0B0C0") "#a0b0c0"))
  (should-not (zydra-look-parse-color "rgb:zz/00/00"))
  ;; Only a foreground and a background make a theme.
  (zydra-views-tests--looking nil
    (zydra-look-take-answer "4;4;rgb:0d/73/cc")
    (zydra-look--settle)
    (should-not zydra-look-colors)))

;;;; The header row

(ert-deftest zydra-views-header-is-the-bars ()
  "A view's header row: its icon and name in a powerline segment, then
its keys as rounded keycaps, then its count on the right."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-tests--seed)
    (zydra-view "notes")
    (let ((header header-line-format))
      (should (string-match-p (concat "\\` " (zydra-look-icon 'notes) " Notes \ue0b0") header))
      (should (memq 'zydra-segment (zydra-views-tests--faces-at header 2)))
      (should (string-search "\ue0b6Enter\ue0b4 open" header))
      (should (memq 'zydra-key (zydra-views-tests--faces-at header (1+ (string-search "\ue0b6Enter" header)))))
      (should (string-suffix-p "3 notes " header)))))

;;;; Notes

(ert-deftest zydra-views-notes-columns-are-aligned-and-name-no-files ()
  "Notes lists title, tags and date in aligned columns, newest first,
and no Denote file name shows: not in the list, the open note's buffer,
its title or its text."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-tests--seed)
    (zydra-view "notes")
    (let* ((lines (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))
           (rows (cdr lines)))
      (should (string-match-p "\\`    Title +Tags +Date \\'" (car lines)))
      (should (equal (mapcar (lambda (row) (string-trim (substring row 4 30))) rows)
                     '("Gamma \"quoted\"" "Beta" "Alpha")))
      ;; Tags start in one column, the dates end in one.
      (let ((tags (string-search "#a" (nth 2 rows))))
        (should (= tags (string-search "Tags" (car lines)))))
      (should (= 1 (length (seq-uniq (mapcar (lambda (row) (string-width (string-trim-right row))) lines)))))
      (should (string-match-p "Today 14:03 \\'" (nth 0 rows)))
      (should-not (string-match-p "20261221T\\|--\\|\\.org" (buffer-string))))
    ;; Enter opens Beta: named and titled Beta, its front matter shown as a banner.
    (goto-char (point-min))
    (search-forward "Beta")
    (let ((find-file-hook (cons #'zydra-notes--note-setup find-file-hook)))
      (zydra-notes-open-at-point))
    (should (string-match-p "--beta\\.org\\'" buffer-file-name))
    (should (equal (buffer-name) "Beta"))
    (should (equal zydra-title "Beta"))
    (let ((shown (zydra-views-tests--shown)))
      (should (string-match-p "\\`\nBeta\nMon 21 Dec 2026, 14:03\nLinked from: Alpha\n\nNo links\\." shown))
      (should-not (string-search "#+" shown)))
    ;; Typing goes below the banner, never into the front matter.
    (should (looking-at "No links\\."))
    ;; The file keeps its front matter.
    (should (string-prefix-p "#+title:      Beta\n" (buffer-string)))))

(ert-deftest zydra-views-notes-reading-pane ()
  "The reading pane shows the note at point: its banner and its text,
without the front matter; an agent run's note with its status, without
its drawer and its block lines."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-tests--seed)
    (zydra-notes-create "Morning digest" '("feed" "email")
                        (concat ":PROPERTIES:\n:JOB: job-1\n:AGENT: Claude Code\n:STATUS: done\n:END:\n\n"
                                "#+begin_src markdown\nTwo mails need you.\n#+end_src\n")
                        zydra-notes-tests--time)
    (zydra-notes--preview "20261221T140302")
    (with-current-buffer zydra-notes-preview-buffer
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     "\nBeta\nMon 21 Dec 2026, 14:03\nLinked from: Alpha\n\nNo links.\n")))
    (zydra-notes--preview "20261221T140304")
    (with-current-buffer zydra-notes-preview-buffer
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     "\nMorning digest\nMon 21 Dec 2026, 14:03  ·  #email\n✓ done by Claude Code\n\nTwo mails need you.\n")))))

;;;; Calendar

(defun zydra-views-tests--calendar (width height)
  "The Calendar's week as drawn WIDTH columns wide and HEIGHT rows high."
  (cl-letf (((symbol-function 'zydra-calendar--width) (lambda () width))
            ((symbol-function 'zydra-calendar--height) (lambda () height)))
    (zydra-view "calendar")
    (buffer-string)))

(ert-deftest zydra-views-calendar-week-grid ()
  "A wide Calendar is the week in day columns, Monday first: today's
name in the bar's segment, entries as chips at their hour, a job with
its repeat and its last run, and the now line in the accent in
today's column only."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-add-entry "calendar.org" "Call the dentist" "2026-12-21 09:30")
    (zydra-notes-add-entry "calendar.org" "Design review" "2026-12-23 15:00")
    (zydra-jobs-new "Mail digest" (encode-time (list 0 0 6 21 12 2026 nil -1 nil)) t "daily" "Digest my mail.")
    (let ((job (with-temp-buffer
                 (insert-file-contents (expand-file-name "jobs.org" dir))
                 (and (re-search-forward ":ID: +\\(.*\\)" nil t) (match-string 1)))))
      (zydra-notes-create "Mail digest" '("feed")
                          (format ":PROPERTIES:\n:JOB: %s\n:STATUS: done\n:ENDED: 20261221T060300\n:END:\n" job)
                          (encode-time (list 0 3 6 21 12 2026 nil -1 nil))))
    (let* ((text (zydra-views-tests--calendar 147 34))
           (lines (split-string text "\n")))
      (should (equal (buffer-name) "*Calendar*"))
      (should (equal zydra-title "Calendar"))
      ;; The days, Monday first; today's name in the segment.
      (should (string-match-p "\\` +Mon 21 +Tue 22 +Wed 23 +Thu 24 +Fri 25 +Sat 26 +Sun 27" (car lines)))
      (let ((today (string-search "Mon 21" text)))
        (should (memq 'zydra-segment (zydra-views-tests--faces-at text today))))
      ;; Half-hour rows: 9:30 on the row after 9:00's, in Monday's column.
      (let* ((nine (seq-position lines "9:00" (lambda (line hour) (string-match-p (concat "\\` *" hour " ") line))))
             (row (nth (1+ nine) lines)))
        (should (string-match-p "\\` +│ 09:30 Call the" row)))
      ;; The job, an hour tall: its time and title, then its repeat
      ;; mark and its last run's mark.
      (should (string-match-p "│ 06:00 Mail digest +│[^\n]*\n +│ +\U000F0456✓│" text))
      ;; A daily job is on every day of the week, its run's mark only on
      ;; the day it ran.
      (goto-char (point-min))
      (should (= 7 (how-many "06:00 Mail digest")))
      (should (= 1 (how-many "✓")))
      ;; The now line: 07:48 in the gutter, a rule in Monday's column only.
      (let ((now (seq-find (lambda (line) (string-prefix-p " 07:48" line)) lines)))
        (should (string-match-p "\\` 07:48 ●─+│ +│" now))
        (let ((at (string-search "07:48" text)))
          (should (memq 'zydra-now (zydra-views-tests--faces-at text at)))
          (should (memq 'zydra-now (zydra-views-tests--faces-at text (string-search "●" text)))))))
    ;; A refresh keeps the buffer and its header.
    (zydra-calendar-refresh)
    (should (equal (buffer-name) "*Calendar*"))
    (should (string-match-p "Calendar" header-line-format))))

(ert-deftest zydra-views-calendar-agenda-when-narrow ()
  "A narrow Calendar, and the day view, is a tight agenda: the day,
the time in a gutter, the job's repeat and last run in words."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-add-entry "calendar.org" "Call the dentist" "2026-12-21 09:30")
    (zydra-jobs-new "Mail digest" (encode-time (list 0 0 6 21 12 2026 nil -1 nil)) t "daily" "Digest my mail.")
    (let ((lines (split-string (zydra-views-tests--calendar 72 30) "\n")))
      (should (string-match-p "\\` Monday 21 December" (nth 0 lines)))
      (should (string-match-p "\\` 06:00  .* Mail digest .*\U000F0456 daily" (nth 1 lines)))
      (should (string-match-p "\\` 07:48 ●─" (nth 2 lines)))
      (should (string-match-p "\\` 09:30  Call the dentist" (nth 3 lines))))
    ;; j on a day writes the job on that day; Enter opens the entry.
    (goto-char (point-min))
    (search-forward "Call the dentist")
    (zydra-calendar-open)
    (should (equal (file-name-nondirectory buffer-file-name) "calendar.org"))
    (should (looking-at "\\* Call the dentist"))
    (should zydra-views-back)))

;;;; Inbox

(ert-deftest zydra-views-inbox-cards ()
  "The Inbox is a card per entry: its heading, its date, its text with
links as their names; Enter on a link follows it, elsewhere opens the
entry in inbox.org."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-tests--seed)
    (zydra-notes-add-entry "inbox.org" "Ask Sara" "2026-12-22" "Needed for [[denote:20261221T140302][Beta]].\n")
    (zydra-notes-add-entry "inbox.org" "Heating" nil "Tuesday works.\n")
    (zydra-view "inbox")
    (should (equal (buffer-name) "*Inbox*"))
    (should (equal zydra-title "Inbox"))
    (let ((lines (seq-remove #'string-empty-p (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n"))))
      (should (= (length lines) 4))
      (should (string-match-p "\\`  ▎ Ask Sara +Tomorrow \\'" (nth 0 lines)))
      (should (equal (mapcar #'string-trim-right (cdr lines))
                     '("  ▎ Needed for Beta." "  ▎ Heating" "  ▎ Tuesday works.")))
      ;; Every line of a card is as wide as the card.
      (should (= 1 (length (seq-uniq (mapcar #'string-width lines))))))
    (should-not (string-search "#+title" (buffer-string)))
    ;; Cards are drawn on the surface; the heading is a title.
    (goto-char (point-min))
    (search-forward "Ask Sara")
    (should (memq 'zydra-title (ensure-list (get-text-property (1- (point)) 'face))))
    ;; Enter on the link opens the note, on the card the entry.
    (search-forward "Bet")
    (zydra-inbox-open)
    (should (string-match-p "--beta\\.org\\'" buffer-file-name))
    (zydra-view "inbox")
    (search-forward "Heating")
    (zydra-inbox-open)
    (should (equal (file-name-nondirectory buffer-file-name) "inbox.org"))
    (should (looking-at "\\* Heating"))))

;;;; Brain

(ert-deftest zydra-views-brain-in-the-theme ()
  "Brain draws in the desktop theme's colours, the last the terminal
reported, not in fixed ones."
  (zydra-views-tests--looking zydra-views-tests--light
    (zydra-notes-tests--seed)
    (let ((source (zydra-brain-dot-source))
          (r (zydra-look-roles)))
      (should (string-search "bgcolor=\"#f4f1ea\"" source))
      (should (string-search (format "fontcolor=\"%s\"" (plist-get r :fg)) source))
      (should (string-search (format "fillcolor=\"%s\"" (plist-get r :surface-strong)) source))
      (should-not (string-search "#1a1310" source)))))

(ert-deftest zydra-init-wheel-scrolls ()
  "With Zydra's config the wheel events of a terminal frame scroll."
  ;; A fresh Emacs: zydra-init turns on cua-mode and more for good.
  (let* ((lisp (file-name-directory (locate-library "zydra-init")))
         (out (with-output-to-string
                (call-process (expand-file-name invocation-name invocation-directory) nil standard-output nil
                              "-Q" "--batch" "-L" lisp "-l" "zydra-init"
                              "--eval" "(princ (list (key-binding [wheel-up]) (key-binding [wheel-down])))"))))
    (should (string-suffix-p "(mwheel-scroll mwheel-scroll)" out))))

(provide 'zydra-views-tests)
;;; zydra-views-tests.el ends here
