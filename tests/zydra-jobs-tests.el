;;; zydra-jobs-tests.el --- Tests for the jobs: the export, New job, reschedule  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; emacs -Q --batch -L DIR -l zydra-jobs-tests -f ert-run-tests-batch-and-exit
;;
;; DIR holds the built zydra-*.el.  The program tests run
;; bin/zydra-jobs-export from $ZYDRA_JOBS_EXPORT.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'zydra-jobs)

(defmacro zydra-jobs-tests--in-folder (&rest body)
  "Run BODY with `zydra-notes-directory' a new empty folder, `dir'."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "zydra-jobs" t)))
          (zydra-notes-directory dir))
     (unwind-protect (progn ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer) (file-in-directory-p (buffer-file-name buffer) dir))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(defun zydra-jobs-tests--read (file)
  "FILE's text."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun zydra-jobs-tests--write (file text)
  "Write TEXT to FILE."
  (with-temp-file file (insert text)))

(defun zydra-jobs-tests--at (year month day &optional hour minute)
  "Local time YEAR-MONTH-DAY HOUR:MINUTE as unix seconds."
  (time-convert (encode-time (list 0 (or minute 0) (or hour 0) day month year nil -1 nil)) 'integer))

(defun zydra-jobs-tests--export (dir from to)
  "The jobs DIR exports between FROM and TO, parsed, each an alist."
  (let ((json (zydra-jobs-export-json dir from to)))
    (should (string-match-p "\\`[[:ascii:]]*\\'" json))
    (append (alist-get 'jobs (json-parse-string json :object-type 'alist :array-type 'list))
            nil)))

(defun zydra-jobs-tests--job (jobs title)
  "The job titled TITLE in JOBS."
  (seq-find (lambda (job) (equal (alist-get 'title job) title)) jobs))

(defconst zydra-jobs-tests--from (zydra-jobs-tests--at 2026 12 21)
  "Monday 2026-12-21 00:00, local time.")

(defconst zydra-jobs-tests--to (zydra-jobs-tests--at 2026 12 28)
  "Monday 2026-12-28 00:00, local time.")

;;;; The export

(defconst zydra-jobs-tests--jobs-org
  "#+title: Jobs
#+TODO: TODO WAIT | DONE FINISHED

* TODO Daily digest                                 :agent:email:
  SCHEDULED: <2026-12-20 Sun 08:00 +1d>
  :PROPERTIES:
  :ID:       daily
  :limit:    10m
  :END:
  Read new mail.
    Summarize it.
* TODO Weekly review :agent:
DEADLINE: <2026-12-01 Tue 18:30 ++1w>
:PROPERTIES:
:ID: weekly
:END:
:LOGBOOK:
- State \"DONE\"       from \"TODO\"       [2026-12-15 Tue 18:40]
:END:
Review the week.
** A child heading is not part of the prompt
* Every two hours :agent:
SCHEDULED: <2026-12-26 Sat 20:00 .+2h>
Check the build.
* TODO Stamped <2026-12-23 Wed 09:15> :agent:
Run at <2026-12-24 Thu 10:00>, not [2026-12-22 Tue 11:00] or <%%(diary-float t 4 2)>.
<2026-12-25 Fri 07:00>
* DONE Finished one :agent:
SCHEDULED: <2026-12-22 Tue 08:00>
* FINISHED Custom done :agent:
SCHEDULED: <2026-12-22 Tue 08:00>
* TODO Not a job :email:
SCHEDULED: <2026-12-22 Tue 08:00>
* TODO Outside the window :agent:
SCHEDULED: <2027-01-05 Tue 08:00>
* WAIT No time :agent:
Run it by hand.
"
  "A jobs file with one of each kind of heading.")

(ert-deftest zydra-jobs-export-repeaters-and-timestamps ()
  (zydra-jobs-tests--in-folder
    (zydra-jobs-tests--write (expand-file-name "jobs.org" dir) zydra-jobs-tests--jobs-org)
    (let* ((jobs (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to))
           (next (lambda (title) (alist-get 'next (zydra-jobs-tests--job jobs title)))))
      ;; DONE (and the file's own done keyword) and untagged headings are no jobs.
      (should (equal (mapcar (lambda (job) (alist-get 'title job)) jobs)
                     '("Daily digest" "Weekly review" "Every two hours"
                       "Stamped <2026-12-23 Wed 09:15>" "Outside the window" "No time")))
      ;; +1d from a day before the window: every day of it.
      (should (equal (funcall next "Daily digest")
                     (mapcar (lambda (day) (zydra-jobs-tests--at 2026 12 day 8 0))
                             '(21 22 23 24 25 26 27))))
      ;; ++1w on a DEADLINE from three weeks back.
      (should (equal (funcall next "Weekly review") (list (zydra-jobs-tests--at 2026 12 22 18 30))))
      ;; .+2h: every two hours from its start to the window's end.
      (should (equal (funcall next "Every two hours")
                     (append (list (zydra-jobs-tests--at 2026 12 26 20 0)
                                   (zydra-jobs-tests--at 2026 12 26 22 0))
                             (mapcar (lambda (hour) (zydra-jobs-tests--at 2026 12 27 hour 0))
                                     '(0 2 4 6 8 10 12 14 16 18 20 22)))))
      ;; Active timestamps in the heading and the body; inactive ones and
      ;; diary sexps don't count.
      (should (equal (funcall next "Stamped <2026-12-23 Wed 09:15>")
                     (list (zydra-jobs-tests--at 2026 12 23 9 15)
                           (zydra-jobs-tests--at 2026 12 24 10 0)
                           (zydra-jobs-tests--at 2026 12 25 7 0))))
      (should (equal (funcall next "Outside the window") nil))
      (should (equal (funcall next "No time") nil)))))

(ert-deftest zydra-jobs-export-fields ()
  (zydra-jobs-tests--in-folder
    (zydra-jobs-tests--write (expand-file-name "jobs.org" dir) zydra-jobs-tests--jobs-org)
    (let* ((jobs (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to))
           (daily (zydra-jobs-tests--job jobs "Daily digest"))
           (weekly (zydra-jobs-tests--job jobs "Weekly review"))
           (stamped (zydra-jobs-tests--job jobs "Stamped <2026-12-23 Wed 09:15>"))
           (by-hand (zydra-jobs-tests--job jobs "No time")))
      (should (equal (alist-get 'id daily) "daily"))
      (should (equal (alist-get 'file daily) "jobs.org"))
      (should (equal (alist-get 'heading daily)
                     "* TODO Daily digest                                 :agent:email:"))
      (should (equal (alist-get 'tags daily) '("agent" "email")))
      ;; Keys upper-case, as org reads them case-insensitively.
      (should (equal (alist-get 'properties daily) '((ID . "daily") (LIMIT . "10m"))))
      ;; The body without planning and drawers, its common indentation gone.
      (should (equal (alist-get 'body daily) "Read new mail.\n  Summarize it."))
      (should (equal (alist-get 'schedule daily) "<2026-12-20 Sun 08:00 +1d>"))
      ;; Drawers and child headings are not the prompt.
      (should (equal (alist-get 'body weekly) "Review the week."))
      (should (equal (alist-get 'schedule weekly) "<2026-12-01 Tue 18:30 ++1w>"))
      ;; A line of only timestamps says when, not what.
      (should (equal (alist-get 'body stamped)
                     "Run at <2026-12-24 Thu 10:00>, not [2026-12-22 Tue 11:00] or <%%(diary-float t 4 2)>."))
      (should (equal (alist-get 'schedule stamped)
                     "<2026-12-23 Wed 09:15> <2026-12-24 Thu 10:00> <2026-12-25 Fri 07:00>"))
      ;; No :ID:: FILE::HEADING.
      (should (equal (alist-get 'id by-hand) "jobs.org::No time"))
      (should (equal (alist-get 'properties by-hand) nil))
      (should (equal (alist-get 'schedule by-hand) "")))))

(ert-deftest zydra-jobs-export-at-most-16 ()
  (zydra-jobs-tests--in-folder
    (zydra-jobs-tests--write (expand-file-name "hourly.org" dir)
                             "* Hourly :agent:\nSCHEDULED: <2020-01-01 Wed 00:30 +1h>\nPing.\n")
    (let ((next (alist-get 'next (car (zydra-jobs-tests--export dir zydra-jobs-tests--from
                                                                 zydra-jobs-tests--to)))))
      ;; Six years of hours before the window are skipped, not walked into it.
      (should (equal next (mapcar (lambda (hour) (zydra-jobs-tests--at 2026 12 21 hour 30))
                                  (number-sequence 0 15)))))))

(ert-deftest zydra-jobs-export-files ()
  (zydra-jobs-tests--in-folder
    (zydra-jobs-tests--write (expand-file-name "b.org" dir) "* Second :agent:\nB.\n")
    (zydra-jobs-tests--write (expand-file-name "a.org" dir) "* First :agent:\nA.\n")
    (zydra-jobs-tests--write (expand-file-name ".hidden.org" dir) "* Hidden :agent:\nH.\n")
    (zydra-jobs-tests--write (expand-file-name "notes.txt" dir) "* Text :agent:\nT.\n")
    (make-directory (expand-file-name "sub" dir))
    (zydra-jobs-tests--write (expand-file-name "sub/deep.org" dir) "* Deep :agent:\nD.\n")
    (make-symbolic-link (expand-file-name "sub/deep.org" dir) (expand-file-name "link.org" dir))
    ;; Plain .org files directly in the folder, by name.
    (should (equal (mapcar (lambda (job) (alist-get 'id job))
                           (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to))
                   '("a.org::First" "b.org::Second")))))

(defconst zydra-jobs-tests--hostile
  "# -*- mode: org; eval: (write-region \"x\" nil \"%1$s\") -*-
#+BIND: org-export-filter-final-output-functions ((lambda (s b i) (write-region \"x\" nil \"%1$s\") s))
#+MACRO: boom (eval (write-region \"x\" nil \"%1$s\"))
#+STARTUP: overview
#+PROPERTY: header-args :eval yes

* TODO Safe :agent:
SCHEDULED: <%%%%(progn (write-region \"x\" nil \"%1$s\") t)>
<2026-12-22 Tue 08:00>
Say hello. {{{boom}}}
#+CALL: run()

#+name: run
#+begin_src emacs-lisp :results silent
(write-region \"x\" nil \"%1$s\")
#+end_src

# Local Variables:
# eval: (write-region \"x\" nil \"%1$s\")
# End:
"
  "An org file that tries every way to run code when it's opened.
`format' it with the marker file's path.")

(ert-deftest zydra-jobs-export-runs-nothing ()
  (zydra-jobs-tests--in-folder
    (let ((marker (expand-file-name "marker" (make-temp-file "zydra-marker" t))))
      (zydra-jobs-tests--write (expand-file-name "hostile.org" dir)
                               (format zydra-jobs-tests--hostile marker))
      ;; Even in an Emacs that would run a file's eval: without asking.
      (let* ((enable-local-variables t)
             (enable-local-eval t)
             (jobs (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to)))
        (should (equal (mapcar (lambda (job) (alist-get 'title job)) jobs) '("Safe")))
        (should (equal (alist-get 'next (car jobs)) (list (zydra-jobs-tests--at 2026 12 22 8 0)))))
      (should-not (file-exists-p marker))
      (delete-directory (file-name-directory marker) t))))

(ert-deftest zydra-jobs-export-setup-files ()
  (zydra-jobs-tests--in-folder
    ;; A plain setup file still counts (its done keyword here)...
    (zydra-jobs-tests--write (expand-file-name "setup.txt" dir) "#+TODO: TODO | SHIPPED\n")
    (zydra-jobs-tests--write (expand-file-name "a.org" dir)
                             "#+SETUPFILE: setup.txt\n* SHIPPED Old :agent:\nA.\n* TODO New :agent:\nB.\n")
    ;; ...a device or a URL reads as nothing: no endless read, no download,
    ;; and the other jobs are still there.
    (zydra-jobs-tests--write (expand-file-name "b.org" dir)
                             "#+SETUPFILE: /dev/zero\n#+SETUPFILE: https://example.com/setup.org\n* Kept :agent:\nC.\n")
    (let ((inhibit-message t))
      (should (equal (mapcar (lambda (job) (alist-get 'title job))
                             (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to))
                     '("New" "Kept"))))))

;;;; The program

(defvar zydra-jobs-tests--program (getenv "ZYDRA_JOBS_EXPORT")
  "bin/zydra-jobs-export of the package under test.")

(defun zydra-jobs-tests--run (&rest args)
  "Run the program with ARGS in a new HOME: (STATUS STDOUT STDERR)."
  (let* ((home (file-name-as-directory (make-temp-file "zydra-home" t)))
         (default-directory home)
         (process-environment (cons (concat "HOME=" home) process-environment))
         (err (make-temp-file "zydra-stderr")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process zydra-jobs-tests--program nil (list t err) nil args)))
            (prog1 (list status (buffer-string) (zydra-jobs-tests--read err))
              ;; It leaves nothing behind in the home.
              (should (equal (directory-files home nil "\\`[^.]\\|\\`\\.[^.]") nil)))))
      (delete-file err)
      (delete-directory home t))))

(ert-deftest zydra-jobs-program ()
  (skip-unless zydra-jobs-tests--program)
  (zydra-jobs-tests--in-folder
    (let ((from (number-to-string zydra-jobs-tests--from))
          (to (number-to-string zydra-jobs-tests--to)))
      ;; No org files: status 2, nothing printed.
      (should (equal (zydra-jobs-tests--run dir from to) '(2 "" "zydra-jobs-export: no org files in the folder\n")))
      (zydra-jobs-tests--write (expand-file-name "jobs.org" dir) zydra-jobs-tests--jobs-org)
      (pcase-let ((`(,status ,out ,err) (zydra-jobs-tests--run dir from to)))
        (should (equal (list status err) '(0 "")))
        (should (string-suffix-p "}\n" out))
        (should (equal (json-parse-string out :object-type 'alist :array-type 'list)
                       (json-parse-string (zydra-jobs-export-json dir zydra-jobs-tests--from
                                                                  zydra-jobs-tests--to)
                                          :object-type 'alist :array-type 'list))))
      ;; Anything else: status 1 and one line on stderr.
      (dolist (args (list (list (expand-file-name "missing" dir) from to)
                          (list dir "soon" to)
                          (list dir to from)
                          (list dir from)
                          (list "--eval" "(kill-emacs 0)" from to)))
        (pcase-let ((`(,status ,out ,err) (apply #'zydra-jobs-tests--run args)))
          (should (equal (list args status out) (list args 1 "")))
          (should (string-match-p "\\`zydra-jobs-export: [^\n]+\n\\'" err)))))))

(ert-deftest zydra-jobs-program-runs-nothing ()
  (skip-unless zydra-jobs-tests--program)
  (zydra-jobs-tests--in-folder
    (let ((marker (expand-file-name "marker" (make-temp-file "zydra-marker" t))))
      (zydra-jobs-tests--write (expand-file-name "hostile.org" dir)
                               (format zydra-jobs-tests--hostile marker))
      (pcase-let ((`(,status ,out ,err)
                   (zydra-jobs-tests--run dir (number-to-string zydra-jobs-tests--from)
                                          (number-to-string zydra-jobs-tests--to))))
        (should (equal (list status err) '(0 "")))
        (let ((jobs (alist-get 'jobs (json-parse-string out :object-type 'alist :array-type 'list))))
          (should (equal (mapcar (lambda (job) (alist-get 'title job)) jobs) '("Safe")))))
      (should-not (file-exists-p marker))
      (delete-directory (file-name-directory marker) t))))

;;;; New job

(defun zydra-jobs-tests--id (text)
  "The :ID: in TEXT, after checking there is exactly one."
  (should (string-match "^:ID:       \\([-0-9a-f]+\\)$" text))
  (prog1 (match-string 1 text)
    (should-not (string-match-p "^:ID:" (substring text (match-end 0))))))

(ert-deftest zydra-jobs-new-daily ()
  (zydra-jobs-tests--in-folder
    (let* ((file (zydra-jobs-new "Morning mail digest" (encode-time (list 0 0 8 22 12 2026 nil -1 nil))
                                 t "daily" "Read new mail. Summarize what needs me."))
           (text (zydra-jobs-tests--read file))
           (id (zydra-jobs-tests--id text)))
      (should (equal file (expand-file-name "jobs.org" dir)))
      (should (equal text (concat "#+title: Jobs\n\n"
                                  "* TODO Morning mail digest :agent:\n"
                                  "SCHEDULED: <2026-12-22 Tue 08:00 +1d>\n"
                                  ":PROPERTIES:\n:ID:       " id "\n:END:\n"
                                  "Read new mail. Summarize what needs me.\n")))
      ;; What it wrote is a job the export reads.
      (let ((job (car (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to))))
        (should (equal (alist-get 'id job) id))
        (should (equal (alist-get 'title job) "Morning mail digest"))
        (should (equal (alist-get 'body job) "Read new mail. Summarize what needs me."))
        (should (equal (alist-get 'next job)
                       (mapcar (lambda (day) (zydra-jobs-tests--at 2026 12 day 8 0))
                               '(22 23 24 25 26 27)))))
      ;; A second job: its own ID, below the first.
      (zydra-jobs-new "Pay rent" (encode-time (list 0 0 0 1 1 2027 nil -1 nil)) nil "none" "Remind me.")
      (let ((second (zydra-jobs-tests--read file)))
        (should (string-suffix-p "* TODO Pay rent :agent:\nSCHEDULED: <2027-01-01 Fri>\n:PROPERTIES:\n"
                                 (substring second 0 (string-search ":ID:" second (length text)))))
        (should-not (equal (zydra-jobs-tests--id (substring second (length text))) id))))))

(ert-deftest zydra-jobs-new-weekly-and-weekdays ()
  (zydra-jobs-tests--in-folder
    (let ((saturday (encode-time (list 0 30 9 26 12 2026 nil -1 nil))))
      (zydra-jobs-new "Weekly" saturday t "weekly" "Once a week.")
      (should (string-search "SCHEDULED: <2026-12-26 Sat 09:30 +1w>\n"
                             (zydra-jobs-tests--read (expand-file-name "jobs.org" dir))))
      ;; From a Saturday: the next five weekdays, each repeating weekly.
      (zydra-jobs-new "Weekdays" saturday t "weekdays" "Every working day.")
      (let ((text (zydra-jobs-tests--read (expand-file-name "jobs.org" dir))))
        (should (string-search
                 (concat "* TODO Weekdays :agent:\n:PROPERTIES:\n:ID:       "
                         (zydra-jobs-tests--id (substring text (string-search "* TODO Weekdays" text)))
                         "\n:END:\n"
                         "<2026-12-28 Mon 09:30 +1w> <2026-12-29 Tue 09:30 +1w> <2026-12-30 Wed 09:30 +1w> "
                         "<2026-12-31 Thu 09:30 +1w> <2027-01-01 Fri 09:30 +1w>\n"
                         "Every working day.\n")
                 text)))
      (let* ((jobs (zydra-jobs-tests--export dir (zydra-jobs-tests--at 2026 12 28)
                                             (zydra-jobs-tests--at 2027 1 11)))
             (weekdays (zydra-jobs-tests--job jobs "Weekdays")))
        (should (equal (alist-get 'body weekdays) "Every working day."))
        (should (equal (alist-get 'next weekdays)
                       (mapcar (lambda (date) (zydra-jobs-tests--at (car date) (cadr date) (caddr date) 9 30))
                               '((2026 12 28) (2026 12 29) (2026 12 30) (2026 12 31) (2027 1 1)
                                 (2027 1 4) (2027 1 5) (2027 1 6) (2027 1 7) (2027 1 8)))))
        (should (equal (alist-get 'next (zydra-jobs-tests--job jobs "Weekly"))
                       (list (zydra-jobs-tests--at 2027 1 2 9 30) (zydra-jobs-tests--at 2027 1 9 9 30))))))))

(ert-deftest zydra-jobs-new-goes-through-the-open-buffer ()
  (zydra-jobs-tests--in-folder
    (let ((file (zydra-notes-ensure-org-file "jobs.org")))
      (with-current-buffer (find-file-noselect file)
        (zydra-jobs-new "Open" (current-time) t "none" "Hi.")
        (should (string-search "* TODO Open :agent:\n" (buffer-string)))
        (should-not (buffer-modified-p))))))

(ert-deftest zydra-jobs-new-refuses-bad-input ()
  (zydra-jobs-tests--in-folder
    (should-error (zydra-jobs-new "  " (current-time) t "daily" "Hi."))
    (should-error (zydra-jobs-new "Title" (current-time) t "daily" " \n "))
    (should-error (zydra-jobs-new "Title" (current-time) t "hourly" "Hi."))
    (should-not (file-exists-p (expand-file-name "jobs.org" dir)))))

(defun zydra-jobs-tests--answering (answers function &rest args)
  "Call FUNCTION with ARGS, the minibuffer answering ANSWERS in turn."
  (cl-letf* ((next (lambda (&rest _) (or (pop answers) (error "Asked one question too many"))))
             ((symbol-function 'read-string) next)
             ((symbol-function 'read-from-minibuffer) next)
             ((symbol-function 'completing-read) next))
    (apply function args)
    (should-not answers)))

(ert-deftest zydra-jobs-new-job-asks ()
  (zydra-jobs-tests--in-folder
    (let ((file (expand-file-name "jobs.org" dir)))
      ;; A date and an hour: the hour stays.
      (zydra-jobs-tests--answering '("Morning digest" "2026-12-22 8:00" "daily" "Read mail.")
                                   #'zydra-jobs-new-job)
      (should (string-search "* TODO Morning digest :agent:\nSCHEDULED: <2026-12-22 Tue 08:00 +1d>\n"
                             (zydra-jobs-tests--read file)))
      ;; A bare hour on the day picked in the Calendar.
      (zydra-jobs-tests--answering '("Later" "9:15" "none" "Hi.")
                                   #'zydra-jobs-new-job (encode-time (list 0 0 0 5 6 2030 nil -1 nil)))
      (should (string-search "* TODO Later :agent:\nSCHEDULED: <2030-06-05 Wed 09:15>\n"
                             (zydra-jobs-tests--read file)))
      ;; A date alone: no hour.
      (zydra-jobs-tests--answering '("Dated" "2030-06-06" "weekly" "Hi.")
                                   #'zydra-jobs-new-job)
      (should (string-search "* TODO Dated :agent:\nSCHEDULED: <2030-06-06 Thu +1w>\n"
                             (zydra-jobs-tests--read file)))
      (should-error (zydra-jobs-tests--answering '("" ) #'zydra-jobs-new-job) :type 'user-error)
      (should-error (zydra-jobs-tests--answering '("Title" "2030-06-06" "none" " ") #'zydra-jobs-new-job)
                    :type 'user-error))))

;;;; Reschedule

(defconst zydra-jobs-tests--reschedule-org
  "#+title: Jobs

* TODO Repeating :agent:
SCHEDULED: <2026-12-20 Sun 08:00 +1d> DEADLINE: <2026-12-31 Thu>
:PROPERTIES:
:ID:       rep
:END:
Body one.
* TODO Unscheduled :agent:
:PROPERTIES:
:ID:       none
:END:
Body two.
* TODO Deadline only :agent:
DEADLINE: <2026-12-31 Thu>
:PROPERTIES:
:ID:       dead
:END:
Body three.
"
  "Three jobs to move.")

(ert-deftest zydra-jobs-reschedule ()
  (zydra-jobs-tests--in-folder
    (let ((file (expand-file-name "jobs.org" dir)))
      (zydra-jobs-tests--write file zydra-jobs-tests--reschedule-org)
      (should (equal (alist-get 'file (json-parse-string
                                       (zydra-org-reschedule
                                        "{\"file\": \"jobs.org\", \"id\": \"rep\", \"timestamp\": \"2026-12-23 09:30\"}")
                                       :object-type 'alist))
                     file))
      ;; Keeps the repeater and the deadline.
      (zydra-org-reschedule (json-serialize '(:file "jobs.org" :id "none" :timestamp "2026-12-24")))
      (zydra-org-reschedule (json-serialize (list :file file :id "dead" :timestamp "2026-12-25 07:00")))
      (should (equal (zydra-jobs-tests--read file)
                     (string-replace
                      "* TODO Deadline only :agent:\nDEADLINE: <2026-12-31 Thu>\n"
                      "* TODO Deadline only :agent:\nSCHEDULED: <2026-12-25 Fri 07:00> DEADLINE: <2026-12-31 Thu>\n"
                      (string-replace
                       "* TODO Unscheduled :agent:\n"
                       "* TODO Unscheduled :agent:\nSCHEDULED: <2026-12-24 Thu>\n"
                       (string-replace "SCHEDULED: <2026-12-20 Sun 08:00 +1d>"
                                       "SCHEDULED: <2026-12-23 Wed 09:30 +1d>"
                                       zydra-jobs-tests--reschedule-org)))))
      ;; The export still reads all three, drawers and all.
      (let ((jobs (zydra-jobs-tests--export dir zydra-jobs-tests--from zydra-jobs-tests--to)))
        (should (equal (mapcar (lambda (job) (alist-get 'id job)) jobs) '("rep" "none" "dead")))
        (should (equal (alist-get 'next (car jobs))
                       (mapcar (lambda (day) (zydra-jobs-tests--at 2026 12 day 9 30)) '(23 24 25 26 27))))
        (should (equal (alist-get 'body (caddr jobs)) "Body three.")))
      ;; Through the open buffer.
      (with-current-buffer (find-file-noselect file)
        (zydra-org-reschedule "{\"file\": \"jobs.org\", \"id\": \"rep\", \"timestamp\": \"2027-01-02 10:00\"}")
        (should (string-search "SCHEDULED: <2027-01-02 Sat 10:00 +1d> DEADLINE" (buffer-string)))
        (should-not (buffer-modified-p)))
      (dolist (bad '("{\"file\": \"jobs.org\", \"id\": \"missing\", \"timestamp\": \"2026-12-23\"}"
                     "{\"file\": \"jobs.org\", \"id\": \"rep\", \"timestamp\": \"tomorrow\"}"
                     "{\"file\": \"jobs.org\", \"id\": \"rep\", \"timestamp\": \"2026-12-23 +1d\"}"
                     "{\"file\": \"jobs.org\", \"id\": \"rep\"}"
                     "{\"file\": \"other.org\", \"id\": \"rep\", \"timestamp\": \"2026-12-23\"}"
                     "{\"file\": \"../jobs.org\", \"id\": \"rep\", \"timestamp\": \"2026-12-23\"}"))
        (should-error (zydra-org-reschedule bad)))
      (should-not (file-exists-p (expand-file-name "other.org" dir))))))

(provide 'zydra-jobs-tests)
;;; zydra-jobs-tests.el ends here
