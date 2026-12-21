;;; zydra-jobs.el --- Agent jobs in the notes folder: the export, New job, reschedule  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; A job is an org heading tagged :agent: in an .org file directly in the
;; notes folder (ZPKM spec v2 section 7):
;;
;;   * TODO Morning mail digest                                :agent:email:
;;     SCHEDULED: <2026-12-22 Tue 08:00 +1d>
;;     :PROPERTIES:
;;     :ID:       0f8c...      (the job's id; FILE::HEADING when missing)
;;     :AGENT:    claude       (optional, as are :LIMIT:, :WAIT:, :TOOLS:)
;;     :END:
;;     The body is the prompt.
;;
;; agentd reads the jobs with bin/zydra-jobs-export DIR FROM TO, which runs
;;
;;   emacs --batch -Q -L SITE-LISP -l zydra-jobs -f zydra-jobs-export-batch -- DIR FROM TO
;;
;; and prints {"jobs": [...]}, one object per job, files by name, headings
;; in file order:
;;
;;   id          :ID:, or FILE::TITLE without one
;;   file        the file's name in DIR
;;   heading     the heading line as written ("* TODO Title   :agent:x:")
;;   title       the heading without stars, keyword, priority and tags
;;   tags        its own tags, in written order (not inherited ones)
;;   properties  its property drawer, keys upper-case
;;   body        its text up to the next heading, without the planning
;;               line, drawers and lines of only timestamps, unindented
;;   schedule    its timestamps as written, space-separated
;;   next        up to 16 times, unix seconds, in [FROM, TO)
;;
;; It reads each file into a buffer that visits nothing, so no file-local
;; variables, no `eval:' and no Babel; diary sexps are never evaluated, and
;; #+SETUPFILE: reads only plain local files (never a URL, a device or a
;; pipe).  A job's times are its SCHEDULED, its DEADLINE and the active
;; timestamps in its heading and body.  A repeater (+1d, ++1w, .+2h) counts
;; from the timestamp as written, the way the agenda shows it; the three
;; kinds only differ when you mark a heading done.  Date-only timestamps
;; mean local midnight.  DONE headings (by the file's own #+TODO: too) are
;; no jobs.
;;
;; Calendar's "New job" (`zydra-jobs-new-job', key j) writes a job into
;; jobs.org through `zydra-org-add-entry'.  agentd moves one with
;;
;;   (zydra-org-reschedule "{\"file\": F, \"id\": ID, \"timestamp\": T}")
;;       -> {"file": PATH}, the heading with :ID: ID in F gets SCHEDULED: T
;;          (\"YYYY-MM-DD\" or \"YYYY-MM-DD HH:MM\"), keeping its repeater
;;
;; through its buffer when one is open, like the other single-writer
;; functions in zydra-notes.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-element)
(require 'org-macs)
(require 'zydra-notes)

(defconst zydra-jobs-tag "agent"
  "The tag that makes an org heading a job.")

(defconst zydra-jobs-max-next 16
  "The most times the export lists per job.")

(defconst zydra-jobs-file "jobs.org"
  "Where New job writes, in the notes folder.")

(defconst zydra-jobs-repeats '("none" "daily" "weekdays" "weekly")
  "What New job offers for a repeat.")

;;;; Reading

(defun zydra-jobs--org-files (dir)
  "The plain .org files directly in DIR, by name; not hidden ones, not links."
  (seq-filter (lambda (file)
                (and (not (string-prefix-p "." (file-name-nondirectory file)))
                     (zydra-notes--plain-p file)))
              (directory-files dir t "\\.org\\'" )))

(defun zydra-jobs--times (stamp from to)
  "The times of timestamp STAMP in [FROM, TO), unix seconds, at most 16.
A repeater counts from STAMP as written: occurrence K is STAMP plus K
times the repeater, in local wall-clock time."
  (let* ((value (or (org-element-property :repeater-value stamp) 0))
         (unit (and (> value 0) (org-element-property :repeater-unit stamp)))
         (at (lambda (k)
               (let ((n (* k value)))
                 (time-convert
                  (encode-time
                   (list 0
                         (or (org-element-property :minute-start stamp) 0)
                         (+ (or (org-element-property :hour-start stamp) 0) (if (eq unit 'hour) n 0))
                         (+ (org-element-property :day-start stamp)
                            (pcase unit ('day n) ('week (* 7 n)) (_ 0)))
                         (+ (org-element-property :month-start stamp) (if (eq unit 'month) n 0))
                         (+ (org-element-property :year-start stamp) (if (eq unit 'year) n 0))
                         nil -1 nil))
                  'integer))))
         ;; Start just before FROM: the longest a step can take (a month of
         ;; 31 days, a year of 366) never jumps past an occurrence.
         (k (if (not unit)
                0
              (let ((longest (* value (pcase unit ('hour 3600) ('day 86400) ('week 604800)
                                             ('month 2678400) (_ 31622400)))))
                (max 0 (1- (floor (- from (funcall at 0)) longest))))))
         times time)
    (if (not unit)
        (let ((time (funcall at 0)))
          (and (<= from time) (< time to) (list time)))
      (while (and (< (length times) zydra-jobs-max-next)
                  (< (setq time (funcall at k)) to))
        (when (>= time from) (push time times))
        (setq k (1+ k)))
      (nreverse times))))

(defun zydra-jobs--stamps (headline section)
  "The active timestamps of HEADLINE (with its SECTION): SCHEDULED,
DEADLINE, then those in the heading and the body.  No diary sexps."
  (seq-uniq
   (seq-filter (lambda (stamp)
                 (and stamp (memq (org-element-property :type stamp) '(active active-range))))
               (append (list (org-element-property :scheduled headline)
                             (org-element-property :deadline headline))
                       (org-element-map (org-element-property :title headline) 'timestamp #'identity)
                       (and section (org-element-map section 'timestamp #'identity))))
   (lambda (a b) (eql (org-element-property :begin a) (org-element-property :begin b)))))

(defun zydra-jobs--properties (section)
  "SECTION's property drawer as an alist sorted by key, keys upper-case."
  (let (properties)
    (dolist (property (org-element-map section 'node-property #'identity nil nil 'headline))
      (setf (alist-get (intern (upcase (org-element-property :key property))) properties)
            (or (org-element-property :value property) "")))
    (sort properties (lambda (a b) (string< (car a) (car b))))))

(defconst zydra-jobs--when-line
  (concat "^[ \t]*\\(?:\\(?:<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^<>\n]*>"
          "\\(?:--<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^<>\n]*>\\)?"
          "\\|<%%[^\n]*?>\\)[ \t]*\\)+\n?")
  "A line of only active timestamps (or diary sexps): when, not what.")

(defun zydra-jobs--body (section)
  "SECTION's text without its planning line, drawers and lines of only
timestamps, its common indentation removed."
  (let ((text (mapconcat (lambda (element)
                           (if (memq (org-element-type element) '(planning property-drawer drawer))
                               ""
                             (buffer-substring-no-properties (org-element-property :begin element)
                                                             (org-element-property :end element))))
                         (and section (org-element-contents section))
                         "")))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward zydra-jobs--when-line nil t)
        (replace-match ""))
      (org-do-remove-indentation)
      (string-trim (buffer-string) "\\(?:[ \t]*\n\\)+" "[ \t\n]+"))))

(defun zydra-jobs--job (headline file from to)
  "HEADLINE, a job in FILE, as an alist with its times in [FROM, TO)."
  (let* ((section (seq-find (lambda (child) (eq (org-element-type child) 'section))
                            (org-element-contents headline)))
         (title (org-element-property :raw-value headline))
         (properties (and section (zydra-jobs--properties section)))
         (stamps (zydra-jobs--stamps headline section))
         (id (alist-get 'ID properties)))
    `((id . ,(if (and id (not (string-empty-p id)))
                 id
               (concat (file-name-nondirectory file) "::" title)))
      (file . ,(file-name-nondirectory file))
      (heading . ,(save-excursion
                    (goto-char (org-element-property :begin headline))
                    (buffer-substring-no-properties (point) (line-end-position))))
      (title . ,title)
      (tags . ,(vconcat (mapcar #'substring-no-properties (org-element-property :tags headline))))
      (properties . ,properties)
      (body . ,(zydra-jobs--body section))
      (schedule . ,(mapconcat (lambda (stamp) (org-element-property :raw-value stamp)) stamps " "))
      (next . ,(vconcat (seq-take (sort (seq-uniq (mapcan (lambda (stamp) (zydra-jobs--times stamp from to))
                                                          stamps))
                                        #'<)
                                  zydra-jobs-max-next))))))

(defun zydra-jobs--setup-file (read)
  "READ, `org-file-contents', for plain local files only.
A #+SETUPFILE: that is a URL, a device or a pipe reads as empty: no
download, no endless read."
  (lambda (file &rest args)
    (if (and (not (string-match-p "\\`[a-zA-Z][-a-zA-Z0-9+.]*://" file))
             (file-regular-p (expand-file-name file)))
        (apply read file args)
      "")))

(defun zydra-jobs--file-jobs (file from to)
  "The jobs in FILE, with their times in [FROM, TO).
FILE goes into a buffer that visits nothing: no file-local variables,
no mode hooks, nothing in it runs."
  (with-temp-buffer
    (let ((enable-local-variables nil)
          (enable-local-eval nil)
          (org-inhibit-startup t)
          (org-element-use-cache nil)
          (org-resource-download-policy nil)
          (default-directory (file-name-directory file))
          (coding-system-for-read 'utf-8))
      (condition-case err
          (progn
            (insert-file-contents file)
            (cl-letf (((symbol-function 'org-file-contents)
                       (zydra-jobs--setup-file (symbol-function 'org-file-contents))))
              (delay-mode-hooks (org-mode))))
        (error (error "%s: %s" (file-name-nondirectory file) (error-message-string err))))
      (org-element-map (org-element-parse-buffer) 'headline
        (lambda (headline)
          (and (member zydra-jobs-tag (org-element-property :tags headline))
               (not (eq (org-element-property :todo-type headline) 'done))
               (zydra-jobs--job headline file from to)))))))

(defun zydra-jobs-export (dir from to)
  "The jobs in DIR's .org files, with their times in [FROM, TO).
Nil when DIR has no .org files."
  (unless (file-directory-p dir)
    (error "%s is not a folder" dir))
  (unless (and (integerp from) (integerp to) (<= from to))
    (error "FROM and TO must be unix seconds, FROM first"))
  (mapcan (lambda (file) (zydra-jobs--file-jobs file from to))
          (zydra-jobs--org-files (file-name-as-directory (expand-file-name dir)))))

(defun zydra-jobs-export-json (dir from to)
  "DIR's jobs between FROM and TO as {\"jobs\": [...]}, pure ASCII JSON."
  (zydra-context--ascii
   (json-serialize (list (cons 'jobs (vconcat (zydra-jobs-export dir from to)))))))

(defun zydra-jobs--seconds (text)
  "TEXT, unix seconds, as an integer."
  (unless (string-match-p "\\`[0-9]+\\'" text)
    (error "Not unix seconds: %s" text))
  (string-to-number text))

(defun zydra-jobs-export-batch ()
  "bin/zydra-jobs-export: print DIR's jobs between FROM and TO as JSON.
The arguments are the rest of the command line, after \"--\".  Exits 0
with the JSON on stdout, 2 when DIR has no .org files, 1 with one line
on stderr otherwise."
  (let ((args command-line-args-left)
        (status 1))
    (setq command-line-args-left nil)
    (when (equal (car args) "--")
      (pop args))
    (condition-case err
        (pcase args
          (`(,dir ,from ,to)
           (let ((from (zydra-jobs--seconds from))
                 (to (zydra-jobs--seconds to)))
             (unless (file-directory-p dir)
               (error "%s is not a folder" dir))
             (if (not (zydra-jobs--org-files dir))
                 (progn (message "zydra-jobs-export: no org files in the folder")
                        (setq status 2))
               (princ (zydra-jobs-export-json dir from to))
               (terpri)
               (setq status 0))))
          (_ (error "Usage: zydra-jobs-export DIR FROM TO")))
      (error (message "zydra-jobs-export: %s"
                      (zydra-notes--clean-line (error-message-string err)))))
    ;; Org's caches write to the home on exit; nothing here needs them.
    (let ((kill-emacs-hook nil))
      (kill-emacs status))))

;;;; New job

(defun zydra-jobs--stamp (time with-hour &optional repeater)
  "TIME as an active org timestamp, with its hour when WITH-HOUR,
and REPEATER (like \"+1d\") when given."
  (let ((system-time-locale "C"))
    (concat (format-time-string (if with-hour "<%Y-%m-%d %a %H:%M" "<%Y-%m-%d %a") time)
            (if repeater (concat " " repeater) "")
            ">")))

(defun zydra-jobs--weekdays (time)
  "The first Monday to Friday from TIME's day on, each at TIME's hour."
  (let ((decoded (decode-time time)) days)
    (dotimes (offset 7)
      (let ((day (encode-time (list 0 (decoded-time-minute decoded) (decoded-time-hour decoded)
                                    (+ (decoded-time-day decoded) offset)
                                    (decoded-time-month decoded) (decoded-time-year decoded)
                                    nil -1 nil))))
        (when (<= 1 (decoded-time-weekday (decode-time day)) 5)
          (push day days))))
    (nreverse days)))

(defun zydra-jobs-new (title time with-hour repeat instruction)
  "Write a job into jobs.org through `zydra-org-add-entry'; return its file.
TITLE is the heading, TIME when it first runs (with its hour when
WITH-HOUR), REPEAT one of `zydra-jobs-repeats' and INSTRUCTION the
prompt.  The heading is TODO, tagged :agent:, with a fresh :ID:."
  (let ((title (zydra-notes--clean-line title))
        (instruction (string-trim instruction)))
    (when (string-empty-p title)
      (error "A job needs a title"))
    (when (string-empty-p instruction)
      (error "A job needs an instruction"))
    (unless (member repeat zydra-jobs-repeats)
      (error "Repeat must be one of %s" (string-join zydra-jobs-repeats ", ")))
    (let ((drawer (concat ":PROPERTIES:\n:ID:       " (org-id-uuid) "\n:END:\n")))
      (alist-get 'file
                 (json-parse-string
                  (zydra-org-add-entry
                   (json-serialize
                    (list :file zydra-jobs-file
                          :heading (concat "TODO " title " :" zydra-jobs-tag ":")
                          :body (concat
                                 (pcase repeat
                                   ("weekdays"
                                    (concat drawer
                                            (mapconcat (lambda (day) (zydra-jobs--stamp day with-hour "+1w"))
                                                       (zydra-jobs--weekdays time) " ")
                                            "\n"))
                                   (_ (concat "SCHEDULED: "
                                              (zydra-jobs--stamp time with-hour
                                                                 (pcase repeat ("daily" "+1d") ("weekly" "+1w")))
                                              "\n" drawer)))
                                 instruction "\n"))))
                  :object-type 'alist)))))

;; Org sets this when the answer had an hour, but only where it's bound
;; dynamically, and org.el's defvar has no value: say it's special here.
(defvar org-time-was-given)

(defun zydra-jobs-new-job (&optional day)
  "Ask for a job's title, time, repeat and instruction; write it to jobs.org.
DAY (a time) is the day a bare hour means; today by default."
  (interactive)
  (let* ((title (read-string "Job's title: "))
         (_ (when (string-blank-p title) (user-error "A job needs a title")))
         (org-read-date-popup-calendar nil)
         (org-time-was-given nil)
         (time (org-read-date t t nil "When (8:00, tue 8:00, 2026-12-24 8:00): " day))
         (with-hour org-time-was-given)
         (repeat (completing-read "Repeat (none, daily, weekdays, weekly): "
                                  zydra-jobs-repeats nil t nil nil "none"))
         (instruction (read-string "Instruction: ")))
    (when (string-blank-p instruction)
      (user-error "A job needs an instruction"))
    (zydra-jobs-new title time with-hour repeat instruction)
    (message "New job in %s" zydra-jobs-file)))

;;;; Reschedule

(defconst zydra-jobs--repeater-regexp
  "\\([.+-]+[0-9]+[hdwmy]\\(?:[/ ][-+]?[0-9]+[hdwmy]\\)?\\)"
  "A timestamp's repeater, as org finds it when it reschedules.")

(defun zydra-jobs-reschedule (name id timestamp)
  "Set SCHEDULED of the heading with :ID: ID in NAME to TIMESTAMP.
NAME is an existing .org file directly in the notes folder, TIMESTAMP
\"YYYY-MM-DD\" or \"YYYY-MM-DD HH:MM\".  The old repeater stays, so does
a DEADLINE.  Returns the file."
  (let* ((file (zydra-notes--org-file name))
         (stamp (zydra-notes--org-time timestamp)))
    (unless (file-exists-p file)
      (error "No file %s" file))
    (zydra-notes--edit
     file
     (lambda ()
       (unless (derived-mode-p 'org-mode)
         (error "%s is not in org-mode" file))
       (goto-char (or (org-find-property "ID" id)
                      (error "No heading with ID %s in %s" id file)))
       (let* ((old (org-entry-get nil "SCHEDULED"))
              (repeater (and old (string-match zydra-jobs--repeater-regexp old)
                             (match-string 1 old))))
         ;; The stamp without its brackets: org reads its date and hour.
         (org-add-planning-info 'scheduled (substring stamp 1 -1))
         (when repeater
           (org-back-to-heading t)
           (when (re-search-forward (concat org-scheduled-string " "
                                            (regexp-quote org-last-inserted-timestamp))
                                    (line-end-position 2) t)
             (goto-char (1- (match-end 0)))
             (insert " " repeater))))))))

;;;###autoload
(defun zydra-org-reschedule (json)
  "Move a heading's SCHEDULED from JSON {file, id, timestamp}.
Answers {\"file\": PATH}."
  (let-alist (zydra-notes--args json "zydra-org-reschedule"
                                '(file string t) '(id string t) '(timestamp string t))
    (zydra-notes--answer (zydra-jobs-reschedule .file .id .timestamp))))

(provide 'zydra-jobs)
;;; zydra-jobs.el ends here
