;;; zydra-notes-tests.el --- Tests for the notes, the views and the daemon  -*- lexical-binding: t; -*-

;; emacs -Q --batch -L DIR -l zydra-notes-tests -f ert-run-tests-batch-and-exit
;;
;; DIR holds the built zydra-*.el (zydra-views.el with Graphviz's path), and
;; Denote is on the load path.  The daemon tests run bin/zydra-emacs-daemon
;; from $ZYDRA_EMACS_DAEMON with a temporary HOME and XDG_RUNTIME_DIR.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'denote)
(require 'zydra-notes)
(require 'zydra-views)

(defmacro zydra-notes-tests--in-folder (&rest body)
  "Run BODY with `zydra-notes-directory' a new empty folder, `dir'."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "zydra-notes" t)))
          (zydra-notes-directory dir)
          (denote-directory dir))
     (unwind-protect (progn ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer) (file-in-directory-p (buffer-file-name buffer) dir))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(defun zydra-notes-tests--read (file)
  "FILE's text."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun zydra-notes-tests--write (file text)
  "Write TEXT to FILE."
  (with-temp-file file (insert text)))

(defun zydra-notes-tests--answer (json)
  "JSON (a single-writer answer) parsed, after checking that it is ASCII
and that what emacsclient prints for it reads back as a JSON string."
  (should (stringp json))
  (should (string-match-p "\\`[[:ascii:]]*\\'" json))
  (let ((printed (prin1-to-string json)))
    (should (equal (json-parse-string (concat "[" printed "]")) (vector json))))
  (json-parse-string json :object-type 'alist))

(defconst zydra-notes-tests--time
  (encode-time (list 1 3 14 21 12 2026 nil -1 nil))
  "2026-12-21 14:03:01, local time.")

;;;; Names

(ert-deftest zydra-notes-slugs ()
  (should (equal (zydra-notes-slug "Plan the trip: Rome & Naples!") "plan-the-trip-rome-naples"))
  (should (equal (zydra-notes-slug "  Don't   panic -- 42 ") "dont-panic-42"))
  (should (equal (zydra-notes-slug "Café über Straße") "cafe-uber-strasse"))
  (should (equal (zydra-notes-slug "naïve résumé") "naive-resume"))
  (should (equal (zydra-notes-slug "日本") ""))
  (should (equal (zydra-notes-tag "Travel Plans!") "travelplans"))
  (should (equal (zydra-notes-tag "2027") "2027"))
  (should (equal (zydra-notes--tags '("Travel" "travel" "!!" "Rome")) '("travel" "rome"))))

(ert-deftest zydra-notes-names-are-denote-names ()
  ;; What we write, Denote reads back: identifier, title, tags, front matter.
  (zydra-notes-tests--in-folder
    (let* ((file (zydra-notes-create "Plan the trip: Rome & Naples!" '("Travel" "Rome") "Trains first."
                                     zydra-notes-tests--time))
           (name (file-name-nondirectory file)))
      (should (equal name "20261221T140301--plan-the-trip-rome-naples__travel_rome.org"))
      (should (equal (zydra-notes-parse-name name)
                     '("20261221T140301" "plan-the-trip-rome-naples" ("travel" "rome") "org")))
      (should (denote-file-is-note-p file))
      (should (equal (denote-retrieve-filename-identifier file) "20261221T140301"))
      (should (equal (denote-retrieve-filename-title file) "plan-the-trip-rome-naples"))
      (should (equal (denote-extract-keywords-from-path file) '("travel" "rome")))
      (should (equal (denote-retrieve-front-matter-title-value file 'org)
                     "Plan the trip: Rome & Naples!"))
      (should (equal (denote-retrieve-front-matter-keywords-value file 'org) '("travel" "rome")))
      ;; Byte for byte what Denote itself writes for a new note.
      (should (equal (zydra-notes-tests--read file)
                     (concat (let ((system-time-locale "C"))
                               (denote--format-front-matter
                                "Plan the trip: Rome & Naples!" zydra-notes-tests--time
                                '("travel" "rome") "20261221T140301" "" 'org))
                             "Trains first.\n")))
      ;; No tags: no "__" part, and Denote's empty #+filetags: line.
      (let ((plain (zydra-notes-create "Groceries" nil "" zydra-notes-tests--time)))
        (should (equal (file-name-nondirectory plain) "20261221T140302--groceries.org"))
        (should (equal (zydra-notes-tests--read plain)
                       (let ((system-time-locale "C"))
                         (denote--format-front-matter "Groceries" (time-add zydra-notes-tests--time 1)
                                                      nil "20261221T140302" "" 'org))))))
    (should-not (zydra-notes-parse-name "20261221T140301--Upper.org"))
    (should-not (zydra-notes-parse-name "../20261221T140301--x.org"))
    (should-not (zydra-notes-parse-name "2026122AT140301--x.org"))
    (should (zydra-notes-parse-name "20261221T140301.org"))))

;;;; Writing

(ert-deftest zydra-notes-create-never-overwrites ()
  (zydra-notes-tests--in-folder
    (let ((taken (expand-file-name "20261221T140301--plan-the-trip__travel.org" dir)))
      (zydra-notes-tests--write taken "keep")
      (let ((first (zydra-notes--answer
                    (zydra-notes-create "Plan the trip" '("travel") "Rome first." zydra-notes-tests--time)))
            (second (zydra-notes-create "Plan the trip" nil "Again." zydra-notes-tests--time)))
        (should (equal (alist-get 'file (zydra-notes-tests--answer first))
                       (expand-file-name "20261221T140302--plan-the-trip__travel.org" dir)))
        (should (equal (file-name-nondirectory second) "20261221T140303--plan-the-trip.org"))
        (should (equal (zydra-notes-tests--read taken) "keep"))
        (should (equal (length (directory-files dir nil "\\`[^.]")) 3))))
    (should-error (zydra-notes-create "  " nil "" zydra-notes-tests--time))
    (should-error (zydra-note-create "{\"tags\": []}"))
    (should-error (zydra-note-create "{\"title\": 3}"))
    (should-error (zydra-note-create "not json"))))

(ert-deftest zydra-notes-create-from-json ()
  (zydra-notes-tests--in-folder
    (let* ((answer (zydra-notes-tests--answer
                    (zydra-note-create "{\"title\": \"Café \\\"plans\\\"\", \"tags\": [\"été\"], \"body\": \"Line é\\n\"}")))
           (file (alist-get 'file answer)))
      (should (string-match-p "--cafe-plans__ete\\.org\\'" file))
      (should (equal (file-name-directory file) dir))
      (should (string-match-p "\\`#\\+title:      Café \"plans\"\n" (zydra-notes-tests--read file)))
      (should (string-suffix-p "\n\nLine é\n" (zydra-notes-tests--read file))))))

(ert-deftest zydra-notes-append-lands-in-the-open-buffer ()
  (zydra-notes-tests--in-folder
    (let* ((file (zydra-notes-create "Rome trip" nil "Trains." zydra-notes-tests--time))
           (buffer (find-file-noselect file)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 1)
        (let ((point (point)))
          (zydra-notes-tests--answer
           (zydra-note-append "{\"id\": \"20261221T140301\", \"text\": \"Book the hotel.\"}"))
          ;; In the buffer, saved, and the cursor stays where it was.
          (should (string-suffix-p "Trains.\nBook the hotel.\n" (buffer-string)))
          (should-not (buffer-modified-p))
          (should (= (point) point))))
      (should (string-suffix-p "Trains.\nBook the hotel.\n" (zydra-notes-tests--read file)))
      (should (eq (get-file-buffer file) buffer)))))

(ert-deftest zydra-notes-append-without-a-buffer ()
  (zydra-notes-tests--in-folder
    (let ((file (zydra-notes-create "Rome trip" nil "Trains" zydra-notes-tests--time)))
      (zydra-notes-tests--write file (string-trim-right (zydra-notes-tests--read file)))
      (zydra-note-append "{\"id\": \"20261221T140301\", \"text\": \"one\\n\"}")
      (should (string-suffix-p "Trains\none\n" (zydra-notes-tests--read file)))
      (should-not (get-file-buffer file)))
    (should-error (zydra-note-append "{\"id\": \"20991231T235959\", \"text\": \"x\"}"))
    (should-error (zydra-note-append "{\"id\": \"../20261221T140301\", \"text\": \"x\"}"))
    (should-error (zydra-note-append "{\"id\": \"20261221T140301\"}"))))

(ert-deftest zydra-notes-append-refuses-a-hidden-conflict ()
  ;; Unsaved edits in the buffer and a change on disk: no silent merge.
  (zydra-notes-tests--in-folder
    (let* ((file (zydra-notes-create "Rome trip" nil "Trains." zydra-notes-tests--time))
           (buffer (find-file-noselect file)))
      (with-current-buffer buffer (goto-char (point-max)) (insert "mine\n"))
      (sleep-for 1.1)
      (zydra-notes-tests--write file "theirs\n")
      (should-error (zydra-notes-append "20261221T140301" "agent"))
      (should (equal (zydra-notes-tests--read file) "theirs\n")))))

(ert-deftest zydra-notes-append-refuses-links ()
  (zydra-notes-tests--in-folder
    (let ((outside (make-temp-file "zydra-outside" nil ".org" "secret\n")))
      (unwind-protect
          (progn
            (make-symbolic-link outside (expand-file-name "20261221T140301--link.org" dir))
            ;; A link is no note: not followed, not written through.
            (should (equal (should-error (zydra-notes-append "20261221T140301" "x"))
                           '(error "No note 20261221T140301")))
            (should (equal (zydra-notes-tests--read outside) "secret\n")))
        (delete-file outside)))))

(ert-deftest zydra-notes-add-entry ()
  (zydra-notes-tests--in-folder
    (let ((file (alist-get 'file (zydra-notes-tests--answer
                                  (zydra-org-add-entry
                                   "{\"file\": \"calendar.org\", \"heading\": \"Call the dentist\", \"scheduled\": \"2026-12-22 09:30\", \"body\": \"Ask about Tuesday.\\n* not a heading\"}")))))
      (should (equal file (expand-file-name "calendar.org" dir)))
      (should (equal (zydra-notes-tests--read file)
                     (concat "#+title: Calendar\n\n"
                             "* Call the dentist\nSCHEDULED: <2026-12-22 Tue 09:30>\n"
                             "Ask about Tuesday.\n * not a heading\n")))
      ;; An absolute path in the folder, a date without a time, no body.
      (zydra-org-add-entry (json-serialize (list :file file :heading "Pay rent" :scheduled "2027-01-01")))
      (should (string-suffix-p "* Pay rent\nSCHEDULED: <2027-01-01 Fri>\n" (zydra-notes-tests--read file)))
      ;; It goes through the open buffer too.
      (with-current-buffer (find-file-noselect file)
        (zydra-notes-add-entry "calendar.org" "Water plants")
        (should (string-suffix-p "* Water plants\n" (buffer-string)))
        (should-not (buffer-modified-p))))
    (dolist (bad '("{\"file\": \"../x.org\", \"heading\": \"h\"}"
                   "{\"file\": \"/etc/x.org\", \"heading\": \"h\"}"
                   "{\"file\": \"sub/x.org\", \"heading\": \"h\"}"
                   "{\"file\": \"x.txt\", \"heading\": \"h\"}"
                   "{\"file\": \"x.org\", \"heading\": \" \"}"
                   "{\"file\": \"x.org\", \"heading\": \"h\", \"scheduled\": \"2026-02-30\"}"
                   "{\"file\": \"x.org\", \"heading\": \"h\", \"scheduled\": \"tomorrow\"}"))
      (should-error (zydra-org-add-entry bad)))
    (should-not (directory-files dir nil "\\`x\\."))))

(ert-deftest zydra-notes-ping ()
  (should (eq (zydra-notes-ping) t)))

;;;; Links, views and Brain

(defun zydra-notes-tests--seed ()
  "Three notes: Alpha links to Beta twice and to a missing note."
  (list (zydra-notes-create "Alpha" '("a") "See [[denote:20261221T140302][beta]], [[denote:20261221T140302]] and [[denote:20991231T235959]].\n" zydra-notes-tests--time)
        (zydra-notes-create "Beta" nil "No links." zydra-notes-tests--time)
        (zydra-notes-create "Gamma \"quoted\"" nil "Back to [[denote:20261221T140301]]." zydra-notes-tests--time)))

(ert-deftest zydra-notes-links-and-backlinks ()
  (zydra-notes-tests--in-folder
    (pcase-let ((`(,alpha ,beta ,_gamma) (zydra-notes-tests--seed)))
      (should (equal (zydra-notes-links alpha) '("20261221T140302" "20991231T235959")))
      (should (equal (mapcar (lambda (note) (plist-get note :title)) (zydra-notes-backlinks "20261221T140302"))
                     '("Alpha")))
      (should (equal (mapcar (lambda (note) (plist-get note :title)) (zydra-notes-backlinks "20261221T140301"))
                     '("Gamma \"quoted\"")))
      ;; Denote finds the same backlinks.
      (should (equal (denote-get-backlinks beta) (list alpha))))))

(ert-deftest zydra-notes-views ()
  (zydra-notes-tests--in-folder
    (zydra-notes-tests--seed)
    (zydra-notes-add-entry "calendar.org" "Call the dentist" (format-time-string "%Y-%m-%d 09:30"))
    (zydra-view "notes")
    (should (equal (buffer-name) "*Notes*"))
    (should (string-match-p "Notes" header-line-format))
    ;; Newest first, with each note's tags and backlinks.
    (should (equal (mapcar (lambda (line) (string-trim (replace-regexp-in-string " +" " " line)))
                           (split-string (buffer-string) "\n" t))
                   '("Date Title Tags Linked from"
                     "2026-12-21 Gamma \"quoted\""
                     "2026-12-21 Beta Alpha"
                     "2026-12-21 Alpha a Gamma \"quoted\"")))
    ;; Enter opens the note, whose header names its backlinks.
    (goto-char (point-min))
    (search-forward "Beta")
    (let ((find-file-hook (cons #'zydra-notes--note-setup find-file-hook)))
      (zydra-notes-open-at-point))
    (should (string-match-p "--beta\\.org\\'" buffer-file-name))
    (should (equal zydra-title "Beta"))
    (should (string-match-p "Linked from: Alpha" header-line-format))
    (zydra-view "calendar")
    (should (equal (buffer-name) "*Calendar*"))
    (should (string-match-p "Calendar" header-line-format))
    (should (string-match-p "9:30.* Call the dentist" (buffer-string)))
    ;; A redo (the folder changed) keeps the buffer and its header.
    (org-agenda-redo)
    (should (equal (buffer-name) "*Calendar*"))
    (should (string-match-p "Calendar" header-line-format))
    (zydra-view "inbox")
    (should (equal buffer-file-name (expand-file-name "inbox.org" dir)))
    (should (equal zydra-title "Inbox"))
    (should-error (zydra-view "feed"))))

(ert-deftest zydra-notes-brain-export ()
  (zydra-notes-tests--in-folder
    (zydra-notes-tests--seed)
    (let ((svg (expand-file-name "brain.svg" (make-temp-file "zydra-brain" t))))
      (should (equal (zydra-brain-export svg) svg))
      (let ((text (zydra-notes-tests--read svg)))
        (should (string-match-p "<svg" text))
        (dolist (title '("Alpha" "Beta" "Gamma &quot;quoted&quot;"))
          (should (string-search title text)))
        ;; Alpha to Beta, Gamma to Alpha; the missing note is no node.
        (should (= (cl-count-if (lambda (line) (string-search "class=\"edge\"" line))
                                (split-string text "\n"))
                   2))
        (should-not (string-search "20991231T235959" text)))
      (should-not (directory-files (file-name-directory svg) nil "\\`\\.brain"))
      (delete-directory (file-name-directory svg) t))
    (should-error (zydra-brain-export "brain.svg"))
    (should-error (zydra-brain-export "/tmp/brain.png"))))

;;;; The daemon, started the way the desktop starts it

(defvar zydra-notes-tests--daemon (getenv "ZYDRA_EMACS_DAEMON")
  "bin/zydra-emacs-daemon of the package under test.")

(defun zydra-notes-tests--client ()
  "The emacsclient beside this Emacs."
  (expand-file-name "emacsclient" invocation-directory))

(defmacro zydra-notes-tests--with-daemon (files &rest body)
  "Start the daemon in a new HOME holding FILES ((NAME . TEXT)), then BODY.
In BODY, `ask' evaluates a form in the daemon and returns what
emacsclient printed, read back; `home' is the HOME."
  (declare (indent 1))
  `(progn
     (skip-unless zydra-notes-tests--daemon)
     (let* ((home (file-name-as-directory (make-temp-file "zydra-home" t)))
            (default-directory home)
            (run (expand-file-name "run" home))
            (process-environment (append (list (concat "HOME=" home)
                                               (concat "XDG_RUNTIME_DIR=" run)
                                               "XDG_CONFIG_HOME" "XDG_STATE_HOME")
                                         process-environment))
            (socket (expand-file-name "emacs/zydra" run))
            (log (generate-new-buffer " *zydra-daemon*"))
            daemon)
       (make-directory run)
       (set-file-modes run #o700)
       (pcase-dolist (`(,name . ,text) ,files)
         (let ((file (expand-file-name name home)))
           (make-directory (file-name-directory file) t)
           (zydra-notes-tests--write file text)))
       (unwind-protect
           (cl-flet ((ask (form)
                       (with-temp-buffer
                         (let ((status (call-process (zydra-notes-tests--client) nil t nil
                                                     "-s" "zydra" "--eval" (prin1-to-string form))))
                           (unless (eql status 0)
                             (error "emacsclient: %s" (buffer-string)))
                           (car (read-from-string (buffer-string)))))))
             (setq daemon (make-process :name "zydra-daemon" :buffer log :noquery t
                                        :command (list zydra-notes-tests--daemon)
                                        :connection-type 'pipe))
             (let ((deadline (+ (float-time) 60)))
               (while (and (not (file-exists-p socket)) (process-live-p daemon)
                           (< (float-time) deadline))
                 (accept-process-output nil 0.1)))
             (unless (file-exists-p socket)
               (error "The daemon didn't start: %s" (with-current-buffer log (buffer-string))))
             ,@body)
         (ignore-errors (call-process (zydra-notes-tests--client) nil nil nil
                                      "-s" "zydra" "--eval" "(kill-emacs)"))
         (let ((deadline (+ (float-time) 10)))
           (while (and daemon (process-live-p daemon) (< (float-time) deadline))
             (accept-process-output nil 0.1)))
         (when (and daemon (process-live-p daemon)) (delete-process daemon))
         (kill-buffer log)
         (delete-directory home t)))))

(defun zydra-notes-tests--key-chords (map)
  "Every key MAP binds directly, as event vectors."
  (let (keys)
    (map-keymap (lambda (event _binding) (push event keys)) map)
    keys))

(ert-deftest zydra-notes-daemon-config ()
  (zydra-notes-tests--with-daemon
      '((".config/zydra/emacs/init.el" . "(setq zydra-tests-saw-init (featurep 'zydra-init))\n"))
    ;; Zydra's config, then yours on top of it.
    (should (eq (ask '(featurep 'zydra-init)) t))
    (should (eq (ask 'zydra-tests-saw-init) t))
    (should (equal (ask '(list cua-mode zydra-keys-mode global-auto-revert-mode
                               auto-save-visited-mode menu-bar-mode create-lockfiles
                               make-backup-files enable-local-eval))
                   '(t t t t nil nil nil nil)))
    (should (equal (ask '(list org-link-elisp-confirm-function org-link-shell-confirm-function))
                   '(yes-or-no-p yes-or-no-p)))
    ;; No Meta and no Shift in Zydra's keys.
    (dolist (key (ask '(let (keys)
                         (map-keymap (lambda (event _) (push event keys)) zydra-keys-map)
                         keys)))
      (when (integerp key)
        (should-not (memq 'meta (event-modifiers key)))
        (should-not (memq 'shift (event-modifiers key)))))
    (should (equal (ask '(mapcar (lambda (key) (key-binding (kbd key)))
                                 '("C-s" "C-f" "C-n" "C-o" "C-k" "C-w" "C-y")))
                   '(save-buffer isearch-forward zydra-note-new zydra-note-open
                                 execute-extended-command zydra-close undo-redo)))
    ;; Code blocks in notes never run.
    (should (equal (ask '(let ((file (zydra-notes-create "Code" nil "#+begin_src emacs-lisp\n(setq zydra-tests-ran t)\n#+end_src\n")))
                           (with-current-buffer (find-file-noselect file)
                             (goto-char (point-max))
                             (re-search-backward "setq")
                             (condition-case err
                                 (progn (org-babel-execute-src-block) 'ran)
                               (user-error (cadr err))))))
                   "Code blocks in notes don't run"))
    (should-not (ask '(bound-and-true-p zydra-tests-ran)))
    ;; The single-writer functions answer through emacsclient.
    (should (eq (ask '(zydra-notes-ping)) t))
    (let ((file (alist-get 'file (zydra-notes-tests--answer
                                  (ask '(zydra-note-create "{\"title\": \"From the agent\", \"body\": \"Hi.\"}"))))))
      (should (file-exists-p file))
      (should (equal (file-name-directory file) (expand-file-name "notes/" home))))))

(ert-deftest zydra-notes-daemon-own-config ()
  (zydra-notes-tests--with-daemon
      '((".config/zydra/emacs/own-config" . "(setq zydra-tests-own t)\n")
        (".config/zydra/emacs/init.el" . "(setq zydra-tests-saw-init t)\n"))
    ;; Your config instead of Zydra's (and not init.el), the views still there.
    (should (equal (ask '(list (featurep 'zydra-init) (bound-and-true-p zydra-tests-own)
                               (bound-and-true-p zydra-tests-saw-init) (fboundp 'zydra-view)
                               (bound-and-true-p cua-mode)))
                   '(nil t nil t nil)))))

(ert-deftest zydra-notes-daemon-survives-a-broken-init ()
  (zydra-notes-tests--with-daemon
      '((".config/zydra/emacs/init.el" . "(setq zydra-tests-half-loaded t)\n(this-function-does-not-exist)\n"))
    ;; Started again without it: nothing of it ran, and the Inbox says why.
    (should (eq (ask '(featurep 'zydra-init)) t))
    (should-not (ask '(bound-and-true-p zydra-tests-half-loaded)))
    (let ((inbox (zydra-notes-tests--read (expand-file-name "notes/inbox.org" home))))
      (should (string-match-p "^\\* Emacs started without your config$" inbox))
      (should (string-search "~/.config/zydra/emacs/init.el: Symbol’s function definition is void: this-function-does-not-exist" inbox)))
    (should-not (file-exists-p (expand-file-name ".local/state/zydra/emacs-config-error" home)))))

(ert-deftest zydra-notes-enter-asks-the-desktop-for-the-notes-window ()
  "Enter on a note asks the desktop for the note's own window; when the
desktop says no, or there is none, the note opens in the Notes window.
The note's window shows the note, and only a Denote identifier names one."
  (zydra-notes-tests--in-folder
    (zydra-notes-tests--seed)
    (let* ((socket (expand-file-name "sock" (make-temp-file "zydra-desktop" t)))
           (asked nil)
           (answer "{\"id\":1,\"result\":{\"window_id\":\"6c1f\"}}\n")
           (server (make-network-process
                    :name "zydra-fake-desktop" :family 'local :service socket :server t :noquery t
                    :filter (lambda (process text)
                              (push (json-parse-string (string-trim text) :object-type 'alist :array-type 'list)
                                    asked)
                              (process-send-string process answer)))))
      (unwind-protect
          (let ((zydra-views-desktop-socket socket))
            (zydra-view "notes")
            (goto-char (point-min))
            (search-forward "Beta")
            (zydra-notes-open-at-point)
            (should (equal (buffer-name) "*Notes*"))
            (should (equal asked '(((id . 1) (method . "open_terminal")
                                    (params (command "zydra-emacs-view" "note" "20261221T140302"))))))
            (setq answer "{\"id\":1,\"error\":{\"code\":\"rate_limited\",\"message\":\"wait a little\"}}\n")
            (zydra-notes-open-at-point)
            (should (string-match-p "--beta\\.org\\'" buffer-file-name))
            (should (= (length asked) 2)))
        (delete-process server)))
    (let ((zydra-views-desktop-socket nil))
      (zydra-view "notes")
      (goto-char (point-min))
      (search-forward "Beta")
      (should (equal (buffer-name) "*Notes*"))
      (zydra-notes-open-at-point)
      (should (string-match-p "--beta\\.org\\'" buffer-file-name)))
    (zydra-view "note:20261221T140302")
    (should (string-match-p "--beta\\.org\\'" buffer-file-name))
    (should-not (window-prev-buffers))
    (zydra-view "note:20991231T235959")
    (should (equal (buffer-name) "*Note gone*"))
    (dolist (name '("note:2026122lT140302" "note:20261221T140302\")" "note:20261221T14030"
                    "note: 20261221T140302" "note:../20261221T140302"))
      (should-error (zydra-view name)))))

(provide 'zydra-notes-tests)
;;; zydra-notes-tests.el ends here
