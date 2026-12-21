;;; zydra-layer-week.el --- The agenda as a week grid  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The `agenda' part of `zydra-layer-mode'.  `zydra-layer-week' shows the
;; agenda files (`org-agenda-files') as Zydra's Calendar shows its notes: a
;; week of days in columns, an hour gutter on the left, today's column lit
;; and a now line in the accent.  Each timed entry is a chip at its hour, as
;; tall as it lasts (an hour when it has no end).  A repeating entry ends
;; with 󰑖, a deadline shows as "! Title" in red, and entries without a
;; time sit in an "all day" row under the days.
;;
;; A window too narrow for seven columns of 14, and the day view (d), show
;; a tight agenda instead: each day's entries under it, the time in a
;; gutter, "until 14:00" and the repeat in words.
;;
;; The entries come from `org-agenda-get-day-entries', so repeaters, ranges,
;; diary sexps and your skip settings mean what they mean in the agenda.
;; Overdue and upcoming reminders are left out: an entry shows on its days.
;;
;; Keys: d day, w week, . today, b and f back and forward, t the TODO state
;; of the entry at point, Enter opens it, Tab goes to the next one, a the
;; usual agenda, g redraws, q quits.  `org-agenda' offers it under "z".

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'calendar)
(require 'org)
(require 'org-agenda)
(require 'zydra-layer)

(defconst zydra-layer-week-buffer "*Week*"
  "The week grid's buffer.")

(defconst zydra-layer-week-gutter 7
  "Columns of the hour gutter.")

(defcustom zydra-layer-week-narrowest 14
  "The narrowest day column; a narrower window shows the tight agenda."
  :type 'natnum
  :group 'zydra-layer)

(defcustom zydra-layer-week-agenda-key "z"
  "The key `org-agenda' offers the week grid under, or nil for none."
  :type '(choice (const nil) string)
  :group 'zydra-layer)

(defvar-local zydra-layer-week-start nil
  "The first day shown, an absolute day number.")

(defvar-local zydra-layer-week-span 'week
  "What the grid shows: `week' or `day'.")

(defvar-local zydra-layer-week--range nil
  "The days shown, as (FIRST . DAYS).")

;;;; Entries

(defun zydra-layer-week--today ()
  "Today, as an absolute day."
  (time-to-days (zydra-layer-now)))

(defun zydra-layer-week--minutes (hhmm)
  "HHMM (an integer like 930) as minutes after midnight."
  (and hhmm (+ (* 60 (/ hhmm 100)) (% hhmm 100))))

(defun zydra-layer-week--title (text todo)
  "An agenda TEXT without its TODO keyword, priority and tags."
  (let* ((text (substring-no-properties text))
         (text (string-trim (replace-regexp-in-string "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" "" text)))
         (text (if (and todo (string-prefix-p (concat todo " ") text)) (substring text (1+ (length todo))) text)))
    (string-trim (replace-regexp-in-string "\\`\\[#[A-Z0-9]\\] *" "" text))))

(defun zydra-layer-week--repeat (marker)
  "The repeat of the heading at MARKER, said in a word, or nil."
  (org-with-point-at marker
    (let* ((end (save-excursion (outline-next-heading) (point)))
           (repeater (save-excursion
                       (and (re-search-forward "<[0-9-]+ [^>]*?\\([.+]?\\+[0-9]+[hdwmy]\\)[^>]*>" end t)
                            (match-string 1)))))
      (when (and repeater (string-match "\\([0-9]+\\)\\([hdwmy]\\)\\'" repeater))
        (let ((count (string-to-number (match-string 1 repeater)))
              (unit (match-string 2 repeater)))
          (if (= count 1)
              (pcase unit ("h" "hourly") ("d" "daily") ("w" "weekly") ("m" "monthly") ("y" "yearly"))
            (format "every %d %s" count
                    (pcase unit ("h" "hours") ("d" "days") ("w" "weeks") ("m" "months") ("y" "years")))))))))

(defun zydra-layer-week--item (entry day)
  "An agenda ENTRY of DAY as a plist."
  (let* ((get (lambda (property) (get-text-property 0 property entry)))
         (marker (or (funcall get 'org-hd-marker) (funcall get 'org-marker)))
         (todo (funcall get 'todo-state))
         (start (zydra-layer-week--minutes (funcall get 'time-of-day)))
         (duration (funcall get 'duration)))
    (list :day day :start start
          :end (and start duration (> duration 0) (+ start (round duration)))
          :title (zydra-layer-week--title (or (funcall get 'txt) entry) todo)
          :type (funcall get 'type) :todo todo :marker marker
          :done (and todo (member todo org-done-keywords-for-agenda) t)
          :repeat (and marker (marker-buffer marker) (zydra-layer-week--repeat marker)))))

(defun zydra-layer-week-items (first days)
  "The agenda entries of DAYS days from FIRST (absolute), as plists
sorted by time, untimed first."
  (let* ((files (org-agenda-files nil 'ifmode))
         ;; A deadline on its day only.
         (org-deadline-warning-days 0)
         items)
    (org-agenda-prepare-buffers files)
    (dotimes (offset days)
      (let* ((day (+ first offset))
             (date (calendar-gregorian-from-absolute day)))
        (dolist (file files)
          (catch 'nextfile
            (dolist (entry (org-agenda-get-day-entries file date :deadline :scheduled :timestamp :sexp))
              ;; On its days, not as an overdue or upcoming reminder.
              (unless (member (get-text-property 0 'type entry) '("past-scheduled" "upcoming-deadline"))
                (push (zydra-layer-week--item entry day) items)))))))
    (sort (nreverse items)
          (lambda (a b)
            (let ((x (or (plist-get a :start) -1)) (y (or (plist-get b :start) -1)))
              (if (= (plist-get a :day) (plist-get b :day)) (< x y) (< (plist-get a :day) (plist-get b :day))))))))

;;;; Drawing

(defun zydra-layer-week--clock (minutes)
  "MINUTES after midnight as HH:MM."
  (format "%02d:%02d" (/ minutes 60) (% minutes 60)))

(defun zydra-layer-week--chip-face (item)
  "ITEM's chip face."
  (cond ((plist-get item :done) '(:inherit (zydra-layer-muted zydra-layer-surface) :strike-through t))
        ((equal (plist-get item :type) "deadline") '(:inherit (zydra-layer-bad zydra-layer-surface)))
        ((plist-get item :repeat) 'zydra-layer-repeat)
        (t 'zydra-layer-surface)))

(defun zydra-layer-week--chip-lines (item width rows)
  "ITEM as a chip WIDTH columns wide and ROWS rows tall, as a list of
lines: its time and title wrapped onto the rows, its repeat mark at the
end of the last."
  (let* ((marks (if (plist-get item :repeat) (zydra-layer-icon 'repeat) ""))
         (start (plist-get item :start))
         (face (zydra-layer-week--chip-face item))
         (words (split-string (concat (if (equal (plist-get item :type) "deadline") "! " "")
                                      (if start (concat (zydra-layer-week--clock start) " ") "")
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
        (when (and words (= row (1- rows)))
          (setq line (concat line " " (string-join words " "))
                words nil))
        (push (concat (propertize (concat " " (zydra-layer-fit line (max 1 room))) 'face face)
                      (if (and (= row (1- rows)) (not (string-empty-p marks)))
                          (concat (propertize " " 'face face) (propertize marks 'face (list :inherit face)))
                        ""))
              lines)))
    (nreverse lines)))

(defun zydra-layer-week--chip (item width)
  "ITEM as a one-row chip WIDTH columns wide."
  (car (zydra-layer-week--chip-lines item width 1)))

(defun zydra-layer-week--cell (text width face)
  "TEXT padded to WIDTH, in FACE where it has none."
  (let ((text (zydra-layer-fit text width)))
    (when face (font-lock-append-text-property 0 (length text) 'face face text))
    text))

(defun zydra-layer-week--place (items first days start-hour rows step)
  "Lay ITEMS out on DAYS columns from FIRST and ROWS rows of STEP minutes
from START-HOUR: a vector per day of rows, each nil or (ITEM ROW-OF-THE-ITEM
. ROWS-OF-THE-ITEM), and the untimed items per day."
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
              (while (and (< row rows) (aref cells row)) (setq row (1+ row)))
              (when (< row rows)
                (let ((span 1))
                  (while (and (< span want) (< (+ row span) rows) (not (aref cells (+ row span))))
                    (setq span (1+ span)))
                  (dotimes (index span)
                    (aset cells (+ row index) (cons item (cons index span)))))))))))
    (cons grid untimed)))

(defun zydra-layer-week--hours (items rows)
  "The first and last hour shown and the rows per hour (1 or 2): 8 to 18
at least, more for ITEMS outside, half hours when ROWS has room, then
later and earlier hours while it has more."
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

(defun zydra-layer-week--time (day)
  "Midnight of DAY (absolute)."
  (let ((date (calendar-gregorian-from-absolute day)))
    (encode-time (list 0 0 0 (nth 1 date) (nth 0 date) (nth 2 date) nil -1 nil))))

(defun zydra-layer-week--day-name (day &optional long)
  "DAY (absolute) as Mon 21, or Monday 21 December when LONG."
  (let ((system-time-locale "C"))
    (format-time-string (if long "%A %-d %B" "%a %-d") (zydra-layer-week--time day))))

(defun zydra-layer-week--now ()
  "Now, in minutes after midnight."
  (let ((now (decode-time (zydra-layer-now))))
    (+ (* 60 (decoded-time-hour now)) (decoded-time-minute now))))

(defun zydra-layer-week--day-face (day today)
  "The face of DAY's name, TODAY being today."
  (let ((weekday (calendar-day-of-week (calendar-gregorian-from-absolute day))))
    (cond ((= day today) 'zydra-layer-segment)
          ((< day today) '(:inherit (zydra-layer-faint zydra-layer-surface)))
          ((memq weekday '(0 6)) '(:inherit (zydra-layer-muted zydra-layer-surface)))
          (t '(:inherit (zydra-layer-title zydra-layer-surface))))))

(defun zydra-layer-week--grid (items first days width height)
  "The week grid of ITEMS: DAYS columns from FIRST in WIDTH columns and,
when the hours fit, HEIGHT rows."
  (let* ((today (zydra-layer-week--today))
         (column-width (/ (- width zydra-layer-week-gutter) days))
         (inner (1- column-width))
         (untimed-rows (seq-reduce (lambda (most item)
                                     (max most (seq-count (lambda (other)
                                                            (and (not (plist-get other :start))
                                                                 (= (plist-get other :day) (plist-get item :day))))
                                                          items)))
                                   items 0))
         (shape (zydra-layer-week--hours items (- height 2 untimed-rows)))
         (start-hour (nth 0 shape))
         (per-hour (nth 2 shape))
         (step (/ 60 per-hour))
         (rows (* per-hour (- (nth 1 shape) start-hour -1)))
         (placed (zydra-layer-week--place items first days start-hour rows step))
         (grid (car placed))
         (untimed (cdr placed))
         (now (zydra-layer-week--now))
         (now-row (and (<= first today) (< today (+ first days))
                       (<= (* 60 start-hour) now) (< now (+ (* 60 start-hour) (* rows step)))
                       (/ (- now (* 60 start-hour)) step)))
         (separator (propertize "│" 'face 'zydra-layer-rule))
         (columns (number-sequence 0 (1- days)))
         (lines nil))
    (cl-flet ((column-face (day) (if (= day today) 'zydra-layer-today nil))
              (gutter (text &optional face) (propertize (zydra-layer-fit text zydra-layer-week-gutter t)
                                                        'face (or face 'zydra-layer-faint))))
      (push (concat (make-string zydra-layer-week-gutter ?\s)
                    (mapconcat (lambda (column)
                                 (let ((day (+ first column)))
                                   (propertize (concat " " (propertize (zydra-layer-fit (zydra-layer-week--day-name day) (1- column-width))
                                                                       'face (zydra-layer-week--day-face day today)))
                                               'zydra-layer-day day)))
                               columns ""))
            lines)
      (dotimes (row untimed-rows)
        (push (concat (gutter (if (= row 0) "all day" ""))
                      (mapconcat (lambda (column)
                                   (let* ((day (+ first column))
                                          (item (nth row (aref untimed column))))
                                     (propertize (concat separator
                                                         (if item
                                                             (propertize (zydra-layer-week--chip item inner) 'zydra-layer-entry item)
                                                           (zydra-layer-week--cell "" inner (column-face day))))
                                                 'zydra-layer-day day)))
                                 columns ""))
              lines))
      (dotimes (row rows)
        (let ((minutes (+ (* 60 start-hour) (* row step))))
          (push (concat (gutter (if (= (% minutes 60) 0) (format "%2d:00 " (/ minutes 60)) ""))
                        (mapconcat (lambda (column)
                                     (let* ((day (+ first column))
                                            (cell (aref (aref grid column) row)))
                                       (propertize
                                        (concat separator
                                                (if (null cell)
                                                    (zydra-layer-week--cell "" inner (column-face day))
                                                  (propertize (nth (cadr cell) (zydra-layer-week--chip-lines (car cell) inner (cddr cell)))
                                                              'zydra-layer-entry (car cell))))
                                        'zydra-layer-day day)))
                                   columns ""))
                lines))
        (when (eql row now-row)
          (push (concat (gutter (concat (zydra-layer-week--clock now) " ") 'zydra-layer-now)
                        (mapconcat (lambda (column)
                                     (let ((day (+ first column)))
                                       (propertize
                                        (if (= day today)
                                            (propertize (concat "●" (make-string inner ?─)) 'face 'zydra-layer-now)
                                          (concat separator (zydra-layer-week--cell "" inner (column-face day))))
                                        'zydra-layer-day day)))
                                   columns ""))
                lines))))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun zydra-layer-week--now-line (now width day)
  "The agenda's now line: NOW in the gutter, a rule in the accent to WIDTH."
  (propertize (concat (propertize (zydra-layer-fit (concat (zydra-layer-week--clock now) " ") zydra-layer-week-gutter t)
                                  'face 'zydra-layer-now)
                      (propertize (concat "●" (make-string (max 0 (- width zydra-layer-week-gutter 2)) ?─))
                                  'face 'zydra-layer-now))
              'zydra-layer-day day))

(defun zydra-layer-week--agenda-line (item width)
  "ITEM's line in the tight agenda, WIDTH columns."
  (let* ((start (plist-get item :start))
         (end (plist-get item :end))
         (deadline (equal (plist-get item :type) "deadline"))
         (gutter (zydra-layer-fit (cond (deadline "due ")
                                        (start (concat (zydra-layer-week--clock start) " "))
                                        (t ""))
                                  zydra-layer-week-gutter t))
         (detail (string-join (delq nil (list (and end (concat "until " (zydra-layer-week--clock end)))
                                              (and (plist-get item :repeat)
                                                   (concat (zydra-layer-icon 'repeat) " " (plist-get item :repeat)))))
                              "   "))
         (face (zydra-layer-week--chip-face item))
         (room (- width zydra-layer-week-gutter 4 (if (string-empty-p detail) 0 (+ 3 (string-width detail))))))
    (concat (propertize gutter 'face (if deadline 'zydra-layer-bad 'zydra-layer-muted))
            (propertize (concat " " (if (plist-get item :todo) (concat (plist-get item :todo) " ") "")
                                (zydra-layer-fit (plist-get item :title)
                                                 (max 4 (- room (if (plist-get item :todo) (1+ (length (plist-get item :todo))) 0))))
                                " ")
                        'face face)
            (if (string-empty-p detail) "" (concat "   " (propertize detail 'face 'zydra-layer-muted))))))

(defun zydra-layer-week--agenda (items first days width)
  "ITEMS as a tight agenda: DAYS days from FIRST, WIDTH columns."
  (let ((today (zydra-layer-week--today))
        (now (zydra-layer-week--now))
        (lines nil))
    (dotimes (offset days)
      (let* ((day (+ first offset))
             (mine (seq-filter (lambda (item) (= (plist-get item :day) day)) items))
             (now-shown (/= day today)))
        (push (propertize (concat (propertize (zydra-layer-fit (concat " " (zydra-layer-week--day-name day t)) (- width 1))
                                              'face (if (= day today) 'zydra-layer-segment
                                                      '(:inherit (zydra-layer-title zydra-layer-surface))))
                                  " ")
                          'zydra-layer-day day)
              lines)
        (dolist (item mine)
          (let ((start (plist-get item :start)))
            (when (and (not now-shown) start (> start now))
              (setq now-shown t)
              (push (zydra-layer-week--now-line now width day) lines))
            (push (propertize (zydra-layer-week--agenda-line item width) 'zydra-layer-day day 'zydra-layer-entry item)
                  lines)))
        (unless now-shown (push (zydra-layer-week--now-line now width day) lines))
        (unless mine (push (propertize (concat (make-string zydra-layer-week-gutter ?\s)
                                               (propertize "Nothing" 'face 'zydra-layer-faint))
                                       'zydra-layer-day day)
                           lines))
        (push (propertize "" 'zydra-layer-day day) lines)))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun zydra-layer-week--header ()
  "The week grid's header row."
  (pcase-let ((`(,first . ,days) (or zydra-layer-week--range (cons (zydra-layer-week--today) 7)))
              (system-time-locale "C"))
    (zydra-layer-header (zydra-layer-icon 'calendar) (if (= days 1) "Day" "Week")
                        '(("Enter" "open") ("t" "todo") ("d" "day") ("w" "week") ("." "today")
                          ("b f" "move") ("a" "agenda") ("q" "quit"))
                        (if (= days 1)
                            (format-time-string "%a %-d %b %Y" (zydra-layer-week--time first))
                          (concat (format-time-string "%-d %b" (zydra-layer-week--time first)) " to "
                                  (format-time-string "%-d %b %Y" (zydra-layer-week--time (+ first days -1)))))
                        (zydra-layer-width))))

(defun zydra-layer-week--width ()
  "The columns the grid is drawn for."
  (let ((window (get-buffer-window (current-buffer) t)))
    (if window (window-max-chars-per-line window) 80)))

(defun zydra-layer-week--height ()
  "The rows the grid has."
  (let ((window (get-buffer-window (current-buffer) t)))
    (if window (window-body-height window) 24)))

(defun zydra-layer-week--first (day days)
  "The first day to show for DAY: DAY itself, or for a week the day the
week starts on (`calendar-week-start-day')."
  (if (= days 1)
      day
    (- day (mod (- (calendar-day-of-week (calendar-gregorian-from-absolute day)) calendar-week-start-day) 7))))

(defun zydra-layer-week-refresh ()
  "Draw the grid again, keeping the day or entry at point."
  (interactive)
  (let* ((day-at-point (get-text-property (point) 'zydra-layer-day))
         (entry-at-point (plist-get (get-text-property (point) 'zydra-layer-entry) :title))
         (today (zydra-layer-week--today))
         (days (if (eq zydra-layer-week-span 'day) 1 7))
         (first (zydra-layer-week--first (or zydra-layer-week-start today) days))
         (width (zydra-layer-week--width))
         (items (zydra-layer-week-items first days))
         (grid (and (= days 7) (>= (/ (- width zydra-layer-week-gutter) days) zydra-layer-week-narrowest)))
         (inhibit-read-only t))
    (setq zydra-layer-week--range (cons first days)
          header-line-format (zydra-layer-week--header))
    (erase-buffer)
    (insert (if grid (zydra-layer-week--grid items first days width (zydra-layer-week--height))
              (zydra-layer-week--agenda items first days width))
            "\n")
    (goto-char (point-min))
    (let ((target (or (and entry-at-point
                           (seq-find (lambda (pos) (equal (plist-get (get-text-property pos 'zydra-layer-entry) :title)
                                                          entry-at-point))
                                     (zydra-layer-week--entry-starts)))
                      (text-property-any (point-min) (point-max) 'zydra-layer-day (or day-at-point today)))))
      (when target (goto-char target)))))

(defun zydra-layer-week--entry-starts ()
  "Where each entry's text starts, in order."
  (let ((pos (point-min)) starts)
    (while (setq pos (next-single-property-change pos 'zydra-layer-entry))
      (when (get-text-property pos 'zydra-layer-entry) (push pos starts)))
    (nreverse starts)))

;;;; Keys

(defun zydra-layer-week--marker ()
  "The marker of the entry at point, or an error."
  (or (plist-get (get-text-property (point) 'zydra-layer-entry) :marker)
      (user-error "No entry here")))

(defun zydra-layer-week-open ()
  "Open the entry at point in its file."
  (interactive)
  (let* ((marker (zydra-layer-week--marker))
         (buffer (marker-buffer marker)))
    (switch-to-buffer buffer)
    (widen)
    (goto-char marker)
    (when (derived-mode-p 'org-mode) (org-fold-show-context) (org-fold-show-entry))))

(defun zydra-layer-week-todo ()
  "Change the TODO state of the entry at point, as `org-todo' does."
  (interactive)
  (let ((marker (zydra-layer-week--marker)))
    (org-with-point-at marker (call-interactively #'org-todo))
    (zydra-layer-week-refresh)))

(defun zydra-layer-week-day ()
  "Show one day: the day at point."
  (interactive)
  (setq zydra-layer-week-span 'day
        zydra-layer-week-start (or (get-text-property (point) 'zydra-layer-day) (zydra-layer-week--today)))
  (zydra-layer-week-refresh))

(defun zydra-layer-week-week ()
  "Show the week of the day at point."
  (interactive)
  (setq zydra-layer-week-span 'week
        zydra-layer-week-start (or (get-text-property (point) 'zydra-layer-day) (zydra-layer-week--today)))
  (zydra-layer-week-refresh))

(defun zydra-layer-week-today ()
  "Back to today."
  (interactive)
  (setq zydra-layer-week-start (zydra-layer-week--today))
  (zydra-layer-week-refresh))

(defun zydra-layer-week--shift (sign)
  "A week (or a day) later, SIGN being 1, or earlier, -1."
  (setq zydra-layer-week-start (+ (car zydra-layer-week--range)
                                  (* sign (if (eq zydra-layer-week-span 'day) 1 7))))
  (zydra-layer-week-refresh))

(defun zydra-layer-week-forward ()
  "The next week, or day."
  (interactive)
  (zydra-layer-week--shift 1))

(defun zydra-layer-week-back ()
  "The week, or day, before."
  (interactive)
  (zydra-layer-week--shift -1))

(defun zydra-layer-week-next-entry ()
  "To the next entry."
  (interactive)
  (if-let* ((next (seq-find (lambda (pos) (> pos (point))) (zydra-layer-week--entry-starts))))
      (goto-char next)
    (when-let* ((first (car (zydra-layer-week--entry-starts)))) (goto-char first))))

(defun zydra-layer-week-agenda ()
  "The usual agenda, for the week shown."
  (interactive)
  (let ((first (car zydra-layer-week--range))
        (span (if (eq zydra-layer-week-span 'day) 'day 'week)))
    (org-agenda-list nil (and first (calendar-gregorian-from-absolute first)) span)))

(defvar-keymap zydra-layer-week-mode-map
  :parent special-mode-map
  "RET" #'zydra-layer-week-open
  "t" #'zydra-layer-week-todo
  "d" #'zydra-layer-week-day
  "w" #'zydra-layer-week-week
  "." #'zydra-layer-week-today
  "f" #'zydra-layer-week-forward
  "b" #'zydra-layer-week-back
  "a" #'zydra-layer-week-agenda
  "<tab>" #'zydra-layer-week-next-entry
  "TAB" #'zydra-layer-week-next-entry
  "g" #'zydra-layer-week-refresh)

(define-derived-mode zydra-layer-week-mode special-mode "Week"
  "The agenda files as a week of days in columns."
  (zydra-layer-view-buffer nil)
  (setq-local cursor-type 'box
              cursor-in-non-selected-windows t
              zydra-layer-no-cursor nil)
  (add-hook 'window-size-change-functions #'zydra-layer-week--resized nil t))

(defun zydra-layer-week--resized (window)
  "Redraw when WINDOW (showing the grid) changed size."
  (with-current-buffer (window-buffer window)
    (when (derived-mode-p 'zydra-layer-week-mode)
      (zydra-layer-week-refresh))))

;;;###autoload
(defun zydra-layer-week (&optional day)
  "Show this week of the agenda files as a grid (or DAY's week)."
  (interactive)
  (let ((buffer (get-buffer-create zydra-layer-week-buffer)))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'zydra-layer-week-mode)
        (zydra-layer-week-mode))
      (setq zydra-layer-week-start (or day (zydra-layer-week--today))
            zydra-layer-week-span 'week)
      (zydra-layer-week-refresh))))

(defun zydra-layer-week-from-agenda (&rest _)
  "The week grid, as an `org-agenda' custom command."
  (zydra-layer-week))

(defun zydra-layer-week--command ()
  "The `org-agenda-custom-commands' entry for the grid."
  (list zydra-layer-week-agenda-key "Week grid (Zydra look)" #'zydra-layer-week-from-agenda ""))

(defun zydra-layer-week-setup ()
  "Offer the grid in `org-agenda' under `zydra-layer-week-agenda-key',
unless that key is taken."
  (when (and zydra-layer-week-agenda-key
             (not (assoc zydra-layer-week-agenda-key org-agenda-custom-commands)))
    (setq org-agenda-custom-commands (append org-agenda-custom-commands (list (zydra-layer-week--command))))))

(defun zydra-layer-week-teardown ()
  "Take the grid out of `org-agenda'."
  (setq org-agenda-custom-commands
        (seq-remove (lambda (entry) (and (proper-list-p entry) (eq (nth 2 entry) #'zydra-layer-week-from-agenda)))
                    org-agenda-custom-commands)))

(provide 'zydra-layer-week)
;;; zydra-layer-week.el ends here
