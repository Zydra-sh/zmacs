;;; zydra-calendar.el --- The Calendar view: the week as days in columns  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The Calendar shows the notes folder's org files as a week: one column
;; per day, Monday first, an hour gutter on the left, today's column lit,
;; and a now line in the theme's accent.  Each entry is a chip at its hour
;; (as tall as it lasts); agent jobs (headings tagged :agent:) are tinted
;; with the accent and end with their repeat (󰑖) and their last run's
;; status (✓, ✗), read from the run notes agentd writes into the folder.
;; Entries without a time (deadlines, dated tasks) sit in a row under the
;; days.
;;
;; A window too narrow for seven columns, and the day view (d), show a
;; tight agenda instead: each day's entries under it, the time in a
;; gutter, the job's repeat and status in words.
;;
;; The entries come from org-agenda (`org-agenda-get-day-entries'), so
;; repeaters, ranges and diary-style timestamps mean what they mean in
;; the agenda.  Keys: d day, w week, . today, b and f a week (or day)
;; back and forward, j a new job on the day at point (zydra-jobs.el),
;; Enter opens the entry at point, Tab goes to the next one.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'calendar)
(require 'org)
(require 'org-agenda)
(require 'zydra-notes)
(require 'zydra-jobs)
(require 'zydra-look)

(defconst zydra-calendar-buffer "*Calendar*"
  "The Calendar view's buffer.")

(defconst zydra-calendar-gutter 7
  "Columns of the hour gutter.")

(defconst zydra-calendar-narrowest 14
  "The narrowest day column; a narrower window shows the agenda.")

(defvar-local zydra-calendar-start nil
  "The first day shown, an absolute day number.")

(defvar-local zydra-calendar-span 'week
  "What the Calendar shows: `week' or `day'.")

(defvar-local zydra-calendar--range nil
  "The days the Calendar shows, as (FIRST . DAYS).")

;;;; Entries

(defun zydra-calendar--today ()
  "Today, as an absolute day."
  (time-to-days (zydra-look-now)))

(defun zydra-calendar--minutes (hhmm)
  "HHMM (an integer like 930) as minutes after midnight."
  (and hhmm (+ (* 60 (/ hhmm 100)) (% hhmm 100))))

(defun zydra-calendar--title (text todo)
  "An agenda TEXT without its TODO keyword and tags."
  (let ((text (string-trim (replace-regexp-in-string "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" "" text))))
    (string-trim (if (and todo (string-prefix-p (concat todo " ") text))
                     (substring text (1+ (length todo)))
                   text))))

(defun zydra-calendar--repeat (marker)
  "The repeat of the heading at MARKER, said in a word, or nil."
  (org-with-point-at marker
    (let* ((end (save-excursion (outline-next-heading) (point)))
           (repeaters (save-excursion
                        (let (found)
                          (while (re-search-forward "<[0-9-]+ [^>]*?\\([.+]?\\+[0-9]+[hdwmy]\\)[^>]*>" end t)
                            (push (match-string 1) found))
                          (nreverse found))))
           (first (car repeaters)))
      (when (and first (string-match "\\([0-9]+\\)\\([hdwmy]\\)\\'" first))
        (let ((count (string-to-number (match-string 1 first)))
              (unit (match-string 2 first)))
          (cond ((and (equal first "+1w") (>= (length repeaters) 5)) "weekdays")
                ((= count 1) (pcase unit ("h" "hourly") ("d" "daily") ("w" "weekly") ("m" "monthly") ("y" "yearly")))
                (t (format "every %d %s" count
                           (pcase unit ("h" "hours") ("d" "days") ("w" "weeks") ("m" "months") ("y" "years"))))))))))

(defun zydra-calendar-runs ()
  "Each job's last run, from the run notes agentd writes: a hash table
from the job's id to (STATUS . ENDED), ENDED a Denote identifier."
  (let ((runs (make-hash-table :test #'equal)))
    ;; Newest first, so the first note of a job is its last run.
    (dolist (file (zydra-notes-files))
      (when (member "feed" (nth 2 (zydra-notes-parse-name (file-name-nondirectory file))))
        (let* ((head (zydra-notes--head file 2048))
               (field (lambda (key)
                        (and (string-match (format "^:%s:[ \t]*\\(.*?\\)[ \t]*$" key) head)
                             (match-string 1 head))))
               (job (funcall field "JOB")))
          (when (and job (not (gethash job runs)))
            (puthash job (cons (funcall field "STATUS") (funcall field "ENDED")) runs)))))
    runs))

(defun zydra-calendar--item (entry day runs)
  "An agenda ENTRY of DAY as a plist, with its job's repeat, and its
last run (from RUNS) when that was on DAY."
  (let* ((get (lambda (property) (get-text-property 0 property entry)))
         (marker (or (funcall get 'org-hd-marker) (funcall get 'org-marker)))
         (todo (funcall get 'todo-state))
         (tags (funcall get 'tags))
         (start (zydra-calendar--minutes (funcall get 'time-of-day)))
         (duration (funcall get 'duration))
         (job (member zydra-jobs-tag tags))
         (id (and job marker (org-with-point-at marker (org-entry-get nil "ID")))))
    (list :day day :start start
          :end (and start duration (> duration 0) (+ start (round duration)))
          :title (zydra-calendar--title (or (funcall get 'txt) entry) todo)
          :type (funcall get 'type) :todo todo :marker marker :job (and job t)
          :repeat (and job marker (zydra-calendar--repeat marker))
          ;; The last run, on the day it ran.
          :run (when-let* ((run (and id (gethash id runs)))
                           (ended (cdr run)))
                 (and (string-match-p (concat "\\`" zydra-notes-id-regexp "\\'") ended)
                      (= (time-to-days (zydra-notes-id-time ended)) day)
                      run)))))

(defun zydra-calendar-items (first days)
  "The entries of DAYS days from FIRST (absolute), as plists sorted by
time, untimed first."
  (let* ((org-agenda-files (list (zydra-notes--dir)))
         (files (org-agenda-files nil 'ifmode))
         ;; A deadline on its day only.
         (org-deadline-warning-days 0)
         (org-agenda-skip-scheduled-if-done t)
         (org-agenda-skip-deadline-if-done t)
         (org-agenda-skip-timestamp-if-done t)
         (runs (zydra-calendar-runs))
         items)
    (org-agenda-prepare-buffers files)
    (dotimes (offset days)
      (let* ((day (+ first offset))
             (date (calendar-gregorian-from-absolute day)))
        (dolist (file files)
          (dolist (entry (org-agenda-get-day-entries file date :deadline :scheduled :timestamp :sexp))
            ;; On its days, not as an overdue or upcoming reminder.
            (unless (member (get-text-property 0 'type entry) '("past-scheduled" "upcoming-deadline"))
              (push (zydra-calendar--item entry day runs) items))))))
    (sort (nreverse items)
          (lambda (a b)
            (let ((x (or (plist-get a :start) -1)) (y (or (plist-get b :start) -1)))
              (if (= (plist-get a :day) (plist-get b :day)) (< x y) (< (plist-get a :day) (plist-get b :day))))))))

;;;; Drawing

(defun zydra-calendar--clock (minutes)
  "MINUTES after midnight as HH:MM."
  (format "%02d:%02d" (/ minutes 60) (% minutes 60)))

(defun zydra-calendar--status (run &optional words)
  "A job's last RUN (STATUS . ENDED) as a mark, or in WORDS."
  (when-let* ((status (car run)))
    (let ((ok (equal status "done")))
      (propertize (cond ((not words) (if ok "✓" "✗"))
                        (ok (concat "✓ ran " (zydra-look-when (zydra-notes-id-time (cdr run)))))
                        (t (concat "✗ " status " " (zydra-look-when (zydra-notes-id-time (cdr run))))))
                  'face (if ok 'zydra-ok 'zydra-bad)))))

(defun zydra-calendar--chip-face (item)
  "ITEM's chip face."
  (cond ((plist-get item :job) 'zydra-job)
        ((equal (plist-get item :type) "deadline") '(:inherit zydra-surface :inherit zydra-bad))
        (t 'zydra-surface)))

(defun zydra-calendar--chip-lines (item width rows)
  "ITEM as a chip WIDTH columns wide and ROWS rows tall, as a list of
lines: its time and title (wrapped onto the rows it has), its marks
at the end of the last."
  (let* ((marks (concat (if (plist-get item :repeat) "\U000F0456" "")
                        (or (zydra-calendar--status (plist-get item :run)) "")))
         (start (plist-get item :start))
         (face (zydra-calendar--chip-face item))
         (words (split-string (concat (if (equal (plist-get item :type) "deadline") "! " "")
                                      (if start (concat (zydra-calendar--clock start) " ") "")
                                      (plist-get item :title))
                              " " t))
         (last-room (- width 1 (if (string-empty-p marks) 0 (1+ (string-width marks)))))
         (lines nil))
    (dotimes (row rows)
      (let ((room (if (= row (1- rows)) last-room (1- width)))
            (line ""))
        (while (and words (or (string-empty-p line)
                              (<= (+ (string-width line) 1 (string-width (car words))) room)))
          (setq line (if (string-empty-p line) (pop words) (concat line " " (pop words)))))
        ;; The last row shows what's left, cut.
        (when (and words (= row (1- rows)))
          (setq line (concat line " " (string-join words " "))
                words nil))
        (push (concat (propertize (concat " " (zydra-look-fit line (max 1 room))) 'face face)
                      (if (and (= row (1- rows)) (not (string-empty-p marks)))
                          (concat (propertize " " 'face face) (propertize marks 'face (list :inherit face)))
                        ""))
              lines)))
    (nreverse lines)))

(defun zydra-calendar--chip (item width)
  "ITEM as a one-row chip WIDTH columns wide."
  (car (zydra-calendar--chip-lines item width 1)))

(defun zydra-calendar--cell (text width face)
  "TEXT padded to WIDTH, in FACE where it has none."
  (let ((text (zydra-look-fit text width)))
    (font-lock-append-text-property 0 (length text) 'face face text)
    text))

(defun zydra-calendar--place (items first days start-hour rows step)
  "Lay ITEMS out on a grid of DAYS columns from FIRST and ROWS rows of
STEP minutes from START-HOUR: a vector per day of rows, each nil or
\(ITEM ROW-OF-THE-ITEM . ROWS-OF-THE-ITEM), and the untimed items per day."
  (let ((grid (make-vector days nil))
        (untimed (make-vector days nil)))
    (dotimes (column days) (aset grid column (make-vector rows nil)))
    (dolist (item items)
      (let ((column (- (plist-get item :day) first))
            (start (plist-get item :start)))
        (when (< -1 column days)
          (if (not start)
              (aset untimed column (append (aref untimed column) (list item)))
            (let* ((cells (aref grid column))
                   (row (max 0 (min (1- rows) (/ (- start (* 60 start-hour)) step))))
                   (end (plist-get item :end))
                   (want (if end
                             (max 1 (ceiling (- end (+ (* 60 start-hour) (* row step))) (float step)))
                           (/ 60 step))))
              ;; The first free row from the item's time, then as many as
              ;; it lasts (an hour without an end) while they're free.
              (while (and (< row rows) (aref cells row)) (setq row (1+ row)))
              (when (< row rows)
                (let ((span 1))
                  (while (and (< span want) (< (+ row span) rows) (not (aref cells (+ row span))))
                    (setq span (1+ span)))
                  (dotimes (index span)
                    (aset cells (+ row index) (cons item (cons index span)))))))))))
    (cons grid untimed)))

(defun zydra-calendar--hours (items rows)
  "The first and last hour the grid shows and its rows per hour (1 or
2): 8 to 18 at least, more for ITEMS outside, half hours when ROWS has
room for them, then later and earlier hours while it has more."
  (let ((low 8) (high 18))
    (dolist (item items)
      (when-let* ((start (plist-get item :start)))
        (setq low (min low (/ start 60))
              high (max high (/ (or (plist-get item :end) start) 60)))))
    (setq high (min 23 high))
    (let ((per-hour (if (>= rows (* 2 (- high low -1))) 2 1)))
      (while (and (<= (* per-hour (- high low -1 -1)) rows) (< high 22)) (setq high (1+ high)))
      (while (and (<= (* per-hour (- high low -1 -1)) rows) (> low 6)) (setq low (1- low)))
      (list low high per-hour))))

(defun zydra-calendar--day-name (day &optional long)
  "DAY (absolute) as Mon 21, or Monday 21 December when LONG."
  (let ((system-time-locale "C")
        (time (zydra-calendar--time day)))
    (format-time-string (if long "%A %-d %B" "%a %-d") time)))

(defun zydra-calendar--time (day)
  "Midnight of DAY (absolute)."
  (let ((date (calendar-gregorian-from-absolute day)))
    (encode-time (list 0 0 0 (nth 1 date) (nth 0 date) (nth 2 date) nil -1 nil))))

(defun zydra-calendar--now ()
  "Now, in minutes after midnight."
  (let ((now (decode-time (zydra-look-now))))
    (+ (* 60 (decoded-time-hour now)) (decoded-time-minute now))))

(defun zydra-calendar--day-face (day today)
  "The face of DAY's name, TODAY being today."
  (let ((weekday (calendar-day-of-week (calendar-gregorian-from-absolute day))))
    (cond ((= day today) 'zydra-segment)
          ((< day today) '(:inherit (zydra-faint zydra-surface)))
          ((memq weekday '(0 6)) '(:inherit (zydra-muted zydra-surface)))
          (t '(:inherit (zydra-title zydra-surface))))))

(defun zydra-calendar--week (items first days width height)
  "The week grid of ITEMS: DAYS columns from FIRST in WIDTH columns and,
when the hours fit, HEIGHT rows."
  (let* ((today (zydra-calendar--today))
         (column-width (/ (- width zydra-calendar-gutter) days))
         (inner (1- column-width))
         (untimed-rows (seq-reduce (lambda (most item)
                                     (max most (seq-count (lambda (other)
                                                            (and (not (plist-get other :start))
                                                                 (= (plist-get other :day) (plist-get item :day))))
                                                          items)))
                                   items 0))
         (shape (zydra-calendar--hours items (- height 2 untimed-rows)))
         (start-hour (nth 0 shape))
         (per-hour (nth 2 shape))
         (step (/ 60 per-hour))
         (rows (* per-hour (- (nth 1 shape) start-hour -1)))
         (placed (zydra-calendar--place items first days start-hour rows step))
         (grid (car placed))
         (untimed (cdr placed))
         (now (zydra-calendar--now))
         (now-row (and (<= first today) (< today (+ first days))
                       (<= (* 60 start-hour) now) (< now (+ (* 60 start-hour) (* rows step)))
                       (/ (- now (* 60 start-hour)) step)))
         (separator (propertize "│" 'face 'zydra-rule))
         (columns (number-sequence 0 (1- days)))
         (lines nil))
    (cl-flet ((column-face (day) (if (= day today) 'zydra-today nil))
              (gutter (text &optional face) (propertize (zydra-look-fit text zydra-calendar-gutter t)
                                                        'face (or face 'zydra-faint))))
      ;; The days.
      (push (concat (make-string zydra-calendar-gutter ?\s)
                    (mapconcat (lambda (column)
                                 (let ((day (+ first column)))
                                   (propertize (concat " " (propertize (zydra-look-fit (zydra-calendar--day-name day) (1- column-width))
                                                                       'face (zydra-calendar--day-face day today)))
                                               'zydra-day day)))
                               columns ""))
            lines)
      ;; Entries without a time.
      (dotimes (row untimed-rows)
        (push (concat (gutter (if (= row 0) "all day" ""))
                      (mapconcat (lambda (column)
                                   (let* ((day (+ first column))
                                          (item (nth row (aref untimed column))))
                                     (propertize (concat separator
                                                         (if item
                                                             (propertize (zydra-calendar--chip item inner) 'zydra-entry item)
                                                           (zydra-calendar--cell "" inner (column-face day))))
                                                 'zydra-day day)))
                                 columns ""))
              lines))
      ;; The hours, and the now line after the row it falls in.
      (dotimes (row rows)
        (let ((minutes (+ (* 60 start-hour) (* row step))))
          (push (concat (gutter (if (= (% minutes 60) 0) (format "%2d:00 " (/ minutes 60)) ""))
                        (mapconcat (lambda (column)
                                     (let* ((day (+ first column))
                                            (cell (aref (aref grid column) row)))
                                       (propertize
                                        (concat separator
                                                (if (null cell)
                                                    (zydra-calendar--cell "" inner (column-face day))
                                                  (propertize (nth (cadr cell) (zydra-calendar--chip-lines (car cell) inner (cddr cell)))
                                                              'zydra-entry (car cell))))
                                        'zydra-day day)))
                                   columns ""))
                lines))
        (when (eql row now-row)
          (push (concat (gutter (concat (zydra-calendar--clock now) " ") 'zydra-now)
                        (mapconcat (lambda (column)
                                     (let ((day (+ first column)))
                                       (propertize
                                        (if (= day today)
                                            (propertize (concat "●" (make-string inner ?─)) 'face 'zydra-now)
                                          (concat separator (zydra-calendar--cell "" inner (column-face day))))
                                        'zydra-day day)))
                                   columns ""))
                lines))))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun zydra-calendar--agenda (items first days width)
  "ITEMS as a tight agenda: DAYS days from FIRST, WIDTH columns."
  (let ((today (zydra-calendar--today))
        (now (zydra-calendar--now))
        (lines nil))
    (dotimes (offset days)
      (let* ((day (+ first offset))
             (mine (seq-filter (lambda (item) (= (plist-get item :day) day)) items))
             (now-shown (/= day today)))
        (push (propertize (concat (propertize (zydra-look-fit (concat " " (zydra-calendar--day-name day t)) (- width 1))
                                              'face (if (= day today) 'zydra-segment '(:inherit (zydra-title zydra-surface))))
                                  " ")
                          'zydra-day day)
              lines)
        (dolist (item mine)
          (let ((start (plist-get item :start)))
            (when (and (not now-shown) start (> start now))
              (setq now-shown t)
              (push (zydra-calendar--now-line now width day) lines))
            (push (propertize (zydra-calendar--agenda-line item width) 'zydra-day day 'zydra-entry item) lines)))
        (unless now-shown (push (zydra-calendar--now-line now width day) lines))
        (unless mine (push (propertize (concat (make-string zydra-calendar-gutter ?\s) (propertize "Nothing" 'face 'zydra-faint))
                                       'zydra-day day)
                           lines))
        (push (propertize "" 'zydra-day day) lines)))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun zydra-calendar--now-line (now width day)
  "The agenda's now line: NOW in the gutter, a rule in the accent to WIDTH."
  (propertize (concat (propertize (zydra-look-fit (concat (zydra-calendar--clock now) " ") zydra-calendar-gutter t) 'face 'zydra-now)
                      (propertize (concat "●" (make-string (max 0 (- width zydra-calendar-gutter 2)) ?─)) 'face 'zydra-now))
              'zydra-day day))

(defun zydra-calendar--agenda-line (item width)
  "ITEM's line in the agenda, WIDTH columns."
  (let* ((start (plist-get item :start))
         (end (plist-get item :end))
         (gutter (zydra-look-fit (cond ((equal (plist-get item :type) "deadline") "due ")
                                       (start (concat (zydra-calendar--clock start) " "))
                                       (t ""))
                                 zydra-calendar-gutter t))
         (job (plist-get item :job))
         (detail (string-join (delq nil (list (and end (concat "until " (zydra-calendar--clock end)))
                                              (and (plist-get item :repeat) (concat "\U000F0456 " (plist-get item :repeat)))
                                              (zydra-calendar--status (plist-get item :run) t)))
                              "   "))
         (face (zydra-calendar--chip-face item))
         (room (- width zydra-calendar-gutter 4 (if (string-empty-p detail) 0 (+ 3 (string-width detail))))))
    (concat (propertize gutter 'face (if (equal (plist-get item :type) "deadline") 'zydra-bad 'zydra-muted))
            (propertize (concat " " (if job (concat (zydra-look-icon 'feed) " ") "")
                                (zydra-look-fit (plist-get item :title) (max 4 (- room (if job 2 0)))) " ")
                        'face face)
            (if (string-empty-p detail) "" (concat "   " (propertize detail 'face 'zydra-muted))))))

(defun zydra-calendar--header ()
  "The Calendar's header row."
  (pcase-let ((`(,first . ,days) (or zydra-calendar--range (cons (zydra-calendar--today) 7)))
              (system-time-locale "C"))
    (zydra-look-header (zydra-look-icon 'calendar) "Calendar"
                       '(("j" "new job") ("Enter" "open") ("d" "day") ("w" "week") ("." "today")
                         ("b f" "move") ("Ctrl+W" "close"))
                       (if (= days 1)
                           (format-time-string "%a %-d %b %Y" (zydra-calendar--time first))
                         (concat (format-time-string "%-d %b" (zydra-calendar--time first)) " to "
                                 (format-time-string "%-d %b %Y" (zydra-calendar--time (+ first days -1)))))
                       (zydra-look-width))))

(defun zydra-calendar--width ()
  "The columns the Calendar is drawn for."
  (let ((window (get-buffer-window (current-buffer) t)))
    (if window (window-max-chars-per-line window) 80)))

(defun zydra-calendar--height ()
  "The rows the Calendar has."
  (let ((window (get-buffer-window (current-buffer) t)))
    (if window (window-body-height window) 24)))

(defun zydra-calendar-refresh ()
  "Draw the Calendar again, keeping the day at point."
  (interactive)
  (let* ((day-at-point (get-text-property (point) 'zydra-day))
         (entry-at-point (plist-get (get-text-property (point) 'zydra-entry) :title))
         (today (zydra-calendar--today))
         (first (or zydra-calendar-start today))
         (days (if (eq zydra-calendar-span 'day) 1 7))
         (first (if (= days 7) (- first (mod (1- (calendar-day-of-week (calendar-gregorian-from-absolute first))) 7)) first))
         (width (zydra-calendar--width))
         (items (zydra-calendar-items first days))
         (grid (and (= days 7) (>= (/ (- width zydra-calendar-gutter) days) zydra-calendar-narrowest)))
         (inhibit-read-only t))
    (setq zydra-calendar--range (cons first days)
          header-line-format (zydra-calendar--header))
    (erase-buffer)
    (insert (if grid (zydra-calendar--week items first days width (zydra-calendar--height))
              (zydra-calendar--agenda items first days width))
            "\n")
    (goto-char (point-min))
    (let ((target (or (and entry-at-point
                           (seq-find (lambda (pos) (equal (plist-get (get-text-property pos 'zydra-entry) :title) entry-at-point))
                                     (zydra-calendar--entry-starts)))
                      (text-property-any (point-min) (point-max) 'zydra-day (or day-at-point today)))))
      (when target (goto-char target)))))

(defun zydra-calendar--entry-starts ()
  "Where each entry's text starts, in order."
  (let ((pos (point-min)) starts)
    (while (setq pos (next-single-property-change pos 'zydra-entry))
      (when (get-text-property pos 'zydra-entry) (push pos starts)))
    (nreverse starts)))

;;;; Keys

(defun zydra-calendar-new-job ()
  "Ask for a new job and write it to jobs.org; a bare hour means the
day at point."
  (interactive)
  (let ((day (get-text-property (point) 'zydra-day)))
    (zydra-jobs-new-job
     (and day (/= day (zydra-calendar--today)) (zydra-calendar--time day)))
    (zydra-calendar-refresh)))

(defun zydra-calendar-open ()
  "Open the entry at point in its file; Esc comes back."
  (interactive)
  (if-let* ((marker (plist-get (get-text-property (point) 'zydra-entry) :marker))
            (file (buffer-file-name (marker-buffer marker))))
      (zydra-look-open-org file (marker-position marker))
    (user-error "No entry here")))

(defun zydra-calendar-day ()
  "Show one day: the day at point."
  (interactive)
  (setq zydra-calendar-span 'day
        zydra-calendar-start (or (get-text-property (point) 'zydra-day) (zydra-calendar--today)))
  (zydra-calendar-refresh))

(defun zydra-calendar-week ()
  "Show the week of the day at point."
  (interactive)
  (setq zydra-calendar-span 'week
        zydra-calendar-start (or (get-text-property (point) 'zydra-day) (zydra-calendar--today)))
  (zydra-calendar-refresh))

(defun zydra-calendar-today ()
  "Back to today."
  (interactive)
  (setq zydra-calendar-start (zydra-calendar--today))
  (zydra-calendar-refresh))

(defun zydra-calendar--shift (sign)
  "A week (or a day) later, SIGN being 1, or earlier, -1."
  (setq zydra-calendar-start (+ (car zydra-calendar--range)
                                (* sign (if (eq zydra-calendar-span 'day) 1 7))))
  (zydra-calendar-refresh))

(defun zydra-calendar-forward ()
  "The next week, or day."
  (interactive)
  (zydra-calendar--shift 1))

(defun zydra-calendar-back ()
  "The week, or day, before."
  (interactive)
  (zydra-calendar--shift -1))

(defun zydra-calendar-next-entry ()
  "To the next entry."
  (interactive)
  (if-let* ((next (seq-find (lambda (pos) (> pos (point))) (zydra-calendar--entry-starts))))
      (goto-char next)
    (when-let* ((first (car (zydra-calendar--entry-starts)))) (goto-char first))))

(defvar-keymap zydra-calendar-mode-map
  :parent special-mode-map
  "j" #'zydra-calendar-new-job
  "RET" #'zydra-calendar-open
  "d" #'zydra-calendar-day
  "w" #'zydra-calendar-week
  "." #'zydra-calendar-today
  "f" #'zydra-calendar-forward
  "b" #'zydra-calendar-back
  "<tab>" #'zydra-calendar-next-entry
  "g" #'zydra-calendar-refresh)

(define-derived-mode zydra-calendar-mode special-mode "Calendar"
  "The Calendar: this week of the notes folder's org files."
  (zydra-look-view-buffer "Calendar" nil))

(defun zydra-calendar-view ()
  "Show this week of the notes folder's org files."
  (let ((buffer (get-buffer-create zydra-calendar-buffer)))
    (switch-to-buffer buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'zydra-calendar-mode)
        (zydra-calendar-mode))
      (setq zydra-calendar-start (zydra-calendar--today)
            zydra-calendar-span 'week)
      (zydra-calendar-refresh))))

(provide 'zydra-calendar)
;;; zydra-calendar.el ends here
