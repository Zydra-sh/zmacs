;;; zydra-layer-tests.el --- ERT for the Zydra look layer  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; emacs -Q --batch -L . -l zydra-layer-tests.el -f ert-run-tests-batch-and-exit
;; (with org, and denote on the load path for the notes tests).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'zydra-layer)
(require 'zydra-layer-theme)
(require 'zydra-layer-header)
(require 'zydra-layer-week)
(require 'zydra-layer-notes)

(defmacro zydra-layer-tests--with-dir (var &rest body)
  "Bind VAR to a fresh temporary folder for BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "zydra-layer-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun zydra-layer-tests--write (file text)
  "Write TEXT to FILE."
  (with-temp-file file (insert text)))

;;;; Colours

(ert-deftest zydra-layer-colors-own-dark-is-the-system-theme ()
  (let ((zydra-layer-own-palette '((bg . "#282c34") (fg . "#bbc2cf") (accent . "#a9a1e1")
                                   (violet . "#a9a1e1") (red . "#ff6c6b") (green . "#98be65")
                                   (yellow . "#ECBE7B") (blue . "#51afef") (magenta . "#c678dd")
                                   (cyan . "#46D9FF") (base4 . "#3f3f3f") (base8 . "#dfdfdf"))))
    (let ((colors (zydra-layer-colors 'own 'dark)))
      (should (equal (plist-get colors :background) "#282c34"))
      (should (equal (plist-get colors :foreground) "#bbc2cf"))
      ;; The accent, violet, takes the blue slot the views read it from.
      (should (equal (aref (plist-get colors :palette) 4) "#a9a1e1"))
      (should (equal (aref (plist-get colors :palette) 12) "#51afef")))))

(ert-deftest zydra-layer-colors-own-light-keeps-the-accent-hue ()
  (let ((zydra-layer-own-palette '((bg . "#282c34") (fg . "#bbc2cf") (accent . "#a9a1e1") (violet . "#a9a1e1"))))
    (let ((colors (zydra-layer-colors 'own 'light)))
      (should-not (zydra-layer-dark-p (plist-get colors :background)))
      ;; Doom One Light's violet.
      (should (equal (aref (plist-get colors :palette) 4) "#b751b6")))))

(ert-deftest zydra-layer-roles-text-reads-on-its-ground ()
  (dolist (palette '(own zydra))
    (dolist (variant '(dark light))
      (let ((r (zydra-layer-roles (zydra-layer-colors palette variant))))
        (dolist (pair `((:fg . :canvas) (:accent . :canvas) (:muted . :canvas) (:danger . :canvas)
                        (:segment-text . :segment) (:warning . :canvas) (:ok . :canvas)))
          (should (>= (zydra-layer-contrast (plist-get r (car pair)) (plist-get r (cdr pair)))
                      (if (eq (car pair) :muted) 3.0 4.5))))))))

;;;; The header row

(ert-deftest zydra-layer-header-row-has-segment-keycaps-and-right-text ()
  (let ((row (zydra-layer-header "I" "Notes" '(("Enter" "open") ("q" "quit")) "3 notes" 80)))
    (should (string-prefix-p " I Notes \ue0b0" row))
    (should (eq (get-text-property 1 'face row) 'zydra-layer-segment))
    (should (string-match-p "\ue0b6Enter\ue0b4 open" row))
    (should (string-suffix-p "3 notes " row))))

(ert-deftest zydra-layer-header-row-drops-right-text-then-keys-when-narrow ()
  (let ((row (zydra-layer-header "I" "Notes" '(("Enter" "open") ("c" "new") ("q" "quit")) "3 notes" 32)))
    (should-not (string-match-p "3 notes" row))
    (should (string-match-p "quit" row))
    (should (<= (string-width row) 32))))

(ert-deftest zydra-layer-header-mode-shows-org-keys-and-gives-back-the-row ()
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Reading list\n\n* Books\n")
    (zydra-layer-header-mode 1)
    (unwind-protect
        (progn
          (should zydra-layer-header--on)
          (let ((row (progn (should (equal header-line-format (quote (:eval (zydra-layer-header-line))))) (zydra-layer-header-line))))
            (should (string-match-p "Reading list" row))
            ;; The key is the buffer's own binding for org-todo.
            (should (string-match-p (regexp-quote (concat "\ue0b6" (zydra-layer-key-for 'org-todo) "\ue0b4 todo")) row))))
      (zydra-layer-header-mode -1))
    (should-not zydra-layer-header--on)
    (should-not header-line-format)))

(ert-deftest zydra-layer-header-mode-leaves-a-header-the-buffer-had ()
  (with-temp-buffer
    (org-mode)
    (setq-local header-line-format "mine")
    (zydra-layer-header-mode 1)
    (unwind-protect (should (equal header-line-format "mine"))
      (zydra-layer-header-mode -1))
    (should (equal header-line-format "mine"))))

(ert-deftest zydra-layer-header-mode-takes-over-breadcrumb-and-gives-it-back ()
  (with-temp-buffer
    (org-mode)
    (setq-local breadcrumb-local-mode t)
    (setq-local header-line-format '("crumbs"))
    (zydra-layer-header-mode 1)
    (unwind-protect (should (equal header-line-format '(:eval (zydra-layer-header-line))))
      (zydra-layer-header-mode -1))
    (should (equal header-line-format '("crumbs")))))

;;;; The theme

(ert-deftest zydra-layer-theme-puts-back-the-themes-it-found ()
  (let ((custom-enabled-themes custom-enabled-themes)
        (frame-background-mode nil)
        (zydra-layer-light-base-theme nil))
    (deftheme zydra-layer-test-base "A stand-in for doom-one-violet.")
    (custom-theme-set-faces 'zydra-layer-test-base '(default ((t :foreground "#123456"))))
    (enable-theme 'zydra-layer-test-base)
    (unwind-protect
        (progn
          (let ((zydra-layer-variant 'light))
            (zydra-layer-theme-enable)
            (should (custom-theme-enabled-p 'zydra-layer))
            (should-not (custom-theme-enabled-p 'zydra-layer-test-base))
            (should (eq frame-background-mode 'light))
            (zydra-layer-theme-disable))
          (should-not (custom-theme-enabled-p 'zydra-layer))
          (should (custom-theme-enabled-p 'zydra-layer-test-base))
          (should (null frame-background-mode))
          (let ((zydra-layer-variant 'dark))
            (zydra-layer-theme-enable)
            ;; In Dark the themes that were on stay under the layer's.
            (should (custom-theme-enabled-p 'zydra-layer-test-base))
            (should (eq (car custom-enabled-themes) 'zydra-layer))
            (zydra-layer-theme-disable)))
      (disable-theme 'zydra-layer-test-base))))

(ert-deftest zydra-layer-theme-switching-variant-changes-the-faces ()
  ;; Dark, off, Light: the theme's specs are the Light ones, not the Dark
  ;; ones it had first.
  (let ((custom-enabled-themes custom-enabled-themes)
        (frame-background-mode nil)
        (zydra-layer-light-base-theme nil)
        (zydra-layer-palette 'own))
    (unwind-protect
        (progn
          (let ((zydra-layer-variant 'dark)) (zydra-layer-theme-enable) (zydra-layer-theme-disable))
          (let ((zydra-layer-variant 'light))
            (zydra-layer-theme-enable)
            (let ((spec (cadr (assq 'zydra-layer (get 'fringe 'theme-face)))))
              (should (equal (plist-get (cdr (car spec)) :background)
                             (plist-get (zydra-layer-roles) :canvas))))
            (should-not (zydra-layer-dark-p (plist-get (zydra-layer-roles) :canvas)))))
      (zydra-layer-theme-disable))))

;;;; The week grid

(defun zydra-layer-tests--week (dir width height &optional span)
  "Draw the grid of DIR's agenda files at WIDTH x HEIGHT; the buffer text."
  (let ((org-agenda-files (list dir))
        (zydra-layer--now (encode-time (list 0 30 10 23 12 2026 nil -1 nil))) ; Wed 23 Dec 2026, 10:30
        (calendar-week-start-day 1))
    (with-temp-buffer
      (zydra-layer-week-mode)
      (setq zydra-layer-week-start (zydra-layer-week--today)
            zydra-layer-week-span (or span 'week))
      (cl-letf (((symbol-function 'zydra-layer-week--width) (lambda () width))
                ((symbol-function 'zydra-layer-week--height) (lambda () height)))
        (zydra-layer-week-refresh))
      (buffer-string))))

(ert-deftest zydra-layer-week-grid-shows-the-week-in-columns ()
  (zydra-layer-tests--with-dir dir
    (zydra-layer-tests--write
     (expand-file-name "plan.org" dir)
     (concat "* Dentist\n<2026-12-22 Tue 09:00-10:00>\n"
             "* TODO Pay rent\nDEADLINE: <2026-12-24 Thu>\n"
             "* Standup\n<2026-12-21 Mon 11:00 +1d>\n"))
    (let* ((text (zydra-layer-tests--week dir 150 40))
           (lines (split-string text "\n")))
      ;; Monday first, the seven days in order on the first line.
      (should (string-match-p "Mon 21 +Tue 22 +Wed 23 +Thu 24 +Fri 25 +Sat 26 +Sun 27" (car lines)))
      ;; The deadline sits in the all-day row, marked.
      (should (string-match-p "all day.*! Pay rent" text))
      ;; A timed entry at its hour, a repeat on each of its days.
      (should (string-match-p " 9:00 .*09:00 Dentist" text))
      (should (= 7 (with-temp-buffer (insert text) (how-many "11:00 Standup" (point-min) (point-max)))))
      ;; The now line, in today's column only.
      (should (string-match-p "10:30 " text))
      (should (string-match-p "●─" text)))))

(ert-deftest zydra-layer-week-narrow-window-is-a-tight-agenda ()
  (zydra-layer-tests--with-dir dir
    (zydra-layer-tests--write (expand-file-name "plan.org" dir) "* Dentist\n<2026-12-23 Wed 14:00-15:00>\n")
    (let ((text (zydra-layer-tests--week dir 80 30)))
      (should (string-match-p "Wednesday 23 December" text))
      (should (string-match-p "14:00  Dentist +until 15:00" text)))))

(ert-deftest zydra-layer-week-offered-in-org-agenda-and-taken-back ()
  (let ((org-agenda-custom-commands '(("p" . "Projects") ("n" "Next" todo "NEXT"))))
    (zydra-layer-week-setup)
    (should (assoc "z" org-agenda-custom-commands))
    (zydra-layer-week-teardown)
    (should (equal org-agenda-custom-commands '(("p" . "Projects") ("n" "Next" todo "NEXT"))))))

;;;; The note list

(ert-deftest zydra-layer-notes-list-shows-titles-not-file-names ()
  (zydra-layer-tests--with-dir dir
    (zydra-layer-tests--write (expand-file-name "20261222T081500--meeting-with-sara__work_people.org" dir)
                              "#+title:      Meeting with Sara\n#+date:       [2026-12-22 Tue 08:15]\n#+filetags:   :work:people:\n#+identifier: 20261222T081500\n\nAgenda for the call.\n")
    (zydra-layer-tests--write (expand-file-name "20261101T120000--old-idea__ideas.org" dir)
                              "#+title:      Old idea\n\nText.\n")
    (let ((zydra-layer--now (encode-time (list 0 0 12 22 12 2026 nil -1 nil)))
          (denote-directory dir))
      (with-temp-buffer
        (zydra-layer-notes-mode)
        (setq zydra-layer-notes-directory dir)
        (cl-letf (((symbol-function 'zydra-layer-notes--width) (lambda () 100))
                  ((symbol-function 'zydra-layer-width) (lambda () 140)))
          (zydra-layer-notes-refresh))
        (let ((text (buffer-string)))
          (should-not (string-match-p "20261222T081500" text))
          (should (string-match-p "Meeting with Sara +#work #people +Today 08:15" text))
          ;; Newest first.
          (should (< (string-match "Meeting with Sara" text) (string-match "Old idea" text)))
          (should (string-match-p "2 notes" header-line-format)))
        (zydra-layer-notes-filter "idea")
        (should (string-match-p "Old idea" (buffer-string)))
        (should-not (string-match-p "Sara" (buffer-string)))))))

(ert-deftest zydra-layer-notes-preview-drops-the-front-matter ()
  (zydra-layer-tests--with-dir dir
    (let ((file (expand-file-name "20261222T081500--meeting-with-sara__work.org" dir)))
      (zydra-layer-tests--write file "#+title:      Meeting with Sara\n#+filetags:   :work:\n#+identifier: 20261222T081500\n\nAgenda for the call.\n")
      (let ((org-mode-hook (list (lambda () (error "The pane ran org-mode-hook")))))
        (zydra-layer-notes--preview (zydra-layer-notes--read file)))
      (with-current-buffer zydra-layer-notes-preview-buffer
        (let ((text (buffer-string)))
          (should (string-match-p "\\`\nMeeting with Sara\nTue 22 Dec 2026, 08:15  ·  #work" text))
          (should (string-match-p "Agenda for the call" text))
          (should-not (string-match-p "#\\+title" text))))
      (kill-buffer zydra-layer-notes-preview-buffer))))

;;;; The mode

(ert-deftest zydra-layer-mode-off-gives-everything-back ()
  (let ((custom-enabled-themes custom-enabled-themes)
        (org-agenda-custom-commands nil)
        (zydra-layer-parts '(theme header agenda notes))
        (zydra-layer-light-base-theme nil))
    (with-temp-buffer
      (org-mode)
      (zydra-layer-mode 1)
      (unwind-protect
          (progn
            (should (custom-theme-enabled-p 'zydra-layer))
            (should zydra-layer-header-mode)
            (should (assoc "z" org-agenda-custom-commands))
            (should (equal (face-attribute 'zydra-layer-segment :background)
                           (plist-get (zydra-layer-roles) :segment))))
        (zydra-layer-mode -1))
      (should-not (custom-theme-enabled-p 'zydra-layer))
      (should-not zydra-layer-header-mode)
      (should-not header-line-format)
      (should-not (assoc "z" org-agenda-custom-commands)))))

(provide 'zydra-layer-tests)
;;; zydra-layer-tests.el ends here
