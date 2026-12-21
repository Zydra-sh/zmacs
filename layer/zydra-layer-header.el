;;; zydra-layer-header.el --- Zydra's header row in Org, agenda and Dired  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The `header' part of `zydra-layer-mode'.  Buffers in the modes of
;; `zydra-layer-header-modes' get a header row like Zydra's bar: an icon and
;; the buffer's name (an Org file's title, the agenda, a folder) in a
;; powerline segment, then the mode's keys as keycaps with what they do,
;; then a date or a count at the right edge.  The keys are looked up in
;; the buffer's own keymaps, so they are whatever you bound, and a command
;; with no key isn't shown.  A narrow window drops the right text first,
;; then keys from the right.
;;
;; A buffer that already has a header row of its own keeps it.  Off takes
;; the rows away again.

;;; Code:

(require 'zydra-layer)

(defcustom zydra-layer-header-modes
  '((org-mode . zydra-layer-header-org)
    (org-agenda-mode . zydra-layer-header-agenda)
    (dired-mode . zydra-layer-header-dired))
  "Major modes that get the header row, each with the function that
describes it: called in the buffer, it returns (ICON NAME KEYS RIGHT),
KEYS a list of (COMMAND WHAT)."
  :type '(alist :key-type symbol :value-type function)
  :group 'zydra-layer)

(defvar-local zydra-layer-header--on nil
  "Non-nil when this buffer's header row is the layer's.")

(defvar-local zydra-layer-header--parts nil
  "This buffer's header as (ICON NAME KEYS RIGHT), KEYS resolved to
\(KEY WHAT).")

(defun zydra-layer-header--spec ()
  "The describing function for this buffer's mode, or nil."
  (seq-some (lambda (entry) (and (derived-mode-p (car entry)) (cdr entry)))
            zydra-layer-header-modes))

(defun zydra-layer-header--resolve (keys)
  "KEYS as (COMMAND WHAT), each with its key here, as (KEY WHAT); the
commands without a key left out."
  (delq nil (mapcar (lambda (entry)
                      (when-let* ((key (if (stringp (car entry))
                                           (car entry)
                                         (and (fboundp (car entry)) (zydra-layer-key-for (car entry))))))
                        (list key (cadr entry))))
                    keys)))

(defun zydra-layer-header-update ()
  "Work out this buffer's header row again (its name, keys and date)."
  (interactive)
  (when-let* ((describe (zydra-layer-header--spec)))
    (pcase-let ((`(,icon ,name ,keys ,right) (funcall describe)))
      (setq zydra-layer-header--parts (list icon name (zydra-layer-header--resolve keys) right)))))

(defun zydra-layer-header-line ()
  "This buffer's header row, for its window's width."
  (pcase-let ((`(,icon ,name ,keys ,right) zydra-layer-header--parts))
    (zydra-layer-header icon (or name (buffer-name)) keys
                        (if (functionp right) (funcall right) right)
                        (window-total-width))))

(defvar-local zydra-layer-header--previous nil
  "The header row this buffer had before the layer's, to put back.")

(defun zydra-layer-header--replaceable-p ()
  "Non-nil if this buffer's own header row can make way for the layer's:
none, or breadcrumb's (whose heading path the layer's row shows on the
right)."
  (or (null header-line-format)
      (bound-and-true-p breadcrumb-local-mode)))

(defun zydra-layer-header--setup ()
  "Give this buffer the header row when its mode is one of
`zydra-layer-header-modes' and its own header row can make way."
  (when (and (zydra-layer-header--spec)
             (or zydra-layer-header--on (zydra-layer-header--replaceable-p)))
    (unless zydra-layer-header--on
      (setq zydra-layer-header--previous
            (and (local-variable-p 'header-line-format) (list header-line-format))))
    (setq zydra-layer-header--on t)
    (zydra-layer-header-update)
    (setq-local header-line-format '(:eval (zydra-layer-header-line)))
    (zydra-layer-bar)))

(defun zydra-layer-header--remove ()
  "Put back the header row this buffer had before the layer's."
  (when zydra-layer-header--on
    (if zydra-layer-header--previous
        (setq-local header-line-format (car zydra-layer-header--previous))
      (kill-local-variable 'header-line-format))
    (kill-local-variable 'zydra-layer-header--parts)
    (kill-local-variable 'zydra-layer-header--previous)
    (zydra-layer-unbar)
    (setq zydra-layer-header--on nil)))

(defun zydra-layer-header--after-save ()
  "A save may have changed the title or the tags."
  (when zydra-layer-header--on (zydra-layer-header-update)))

;;;###autoload
(define-minor-mode zydra-layer-header-mode
  "Zydra's header row in the buffers of `zydra-layer-header-modes'."
  :global t
  :group 'zydra-layer
  (if zydra-layer-header-mode
      (progn
        (add-hook 'after-change-major-mode-hook #'zydra-layer-header--setup)
        (add-hook 'after-save-hook #'zydra-layer-header--after-save)
        (add-hook 'org-agenda-finalize-hook #'zydra-layer-header--setup)
        (dolist (buffer (buffer-list))
          (with-current-buffer buffer (zydra-layer-header--setup))))
    (remove-hook 'after-change-major-mode-hook #'zydra-layer-header--setup)
    (remove-hook 'after-save-hook #'zydra-layer-header--after-save)
    (remove-hook 'org-agenda-finalize-hook #'zydra-layer-header--setup)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer (zydra-layer-header--remove)))))

;;;; The modes' rows

(declare-function org-get-title "org")
(declare-function org-collect-keywords "org")
(declare-function breadcrumb-imenu-crumbs "breadcrumb")

(defun zydra-layer-header--denote-time (file)
  "The time in FILE's Denote identifier, or nil."
  (when-let* ((name (and file (file-name-nondirectory file)))
              ((string-match "\\`\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)T\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)" name)))
    (encode-time (list (string-to-number (match-string 6 name)) (string-to-number (match-string 5 name))
                       (string-to-number (match-string 4 name)) (string-to-number (match-string 3 name))
                       (string-to-number (match-string 2 name)) (string-to-number (match-string 1 name))
                       nil -1 nil))))

(defun zydra-layer-header--org-title ()
  "This Org buffer's #+title, or nil."
  (let ((title (if (fboundp 'org-get-title)
                   (org-get-title)
                 (cadr (assoc "TITLE" (org-collect-keywords '("TITLE")))))))
    (and title (not (string-empty-p title)) (substring-no-properties title))))

(defun zydra-layer-header--crumbs ()
  "The heading path at point, as breadcrumb shows it, or nil."
  (when (and (bound-and-true-p breadcrumb-local-mode) (fboundp 'breadcrumb-imenu-crumbs))
    (let ((crumbs (ignore-errors (breadcrumb-imenu-crumbs))))
      (and (stringp crumbs) (not (string-empty-p crumbs))
           (substring-no-properties crumbs)))))

(defun zydra-layer-header-org ()
  "An Org buffer's header: its title, its keys, and on the right the
heading path at point (with breadcrumb) or the note's Denote date."
  (let* ((time (zydra-layer-header--denote-time buffer-file-name))
         (date (and time (zydra-layer-when time))))
    (list (zydra-layer-icon (if time 'note 'org))
          (or (zydra-layer-header--org-title) (buffer-name))
          '((org-todo "todo") (org-schedule "schedule") (org-deadline "due")
            (org-insert-link "link") (org-export-dispatch "export"))
          (lambda () (or (zydra-layer-header--crumbs) date)))))

(defvar org-agenda-current-span)

(defun zydra-layer-header-agenda ()
  "The agenda's header: its span, its keys."
  (list (zydra-layer-icon 'agenda) "Agenda"
        `((org-agenda-todo "todo") (org-agenda-schedule "schedule")
          (org-agenda-earlier "back") (org-agenda-later "forward")
          (org-agenda-goto-today "today")
          ,@(and (fboundp 'zydra-layer-week) '((zydra-layer-week "week grid")))
          (org-agenda-quit "quit"))
        (let ((span (bound-and-true-p org-agenda-current-span)))
          (and span (format "%s" (if (numberp span) (format "%d days" span) span))))))

(defun zydra-layer-header-dired ()
  "A folder's header: its name, its keys, how many files."
  (list (zydra-layer-icon 'folder)
        (abbreviate-file-name (directory-file-name default-directory))
        '((dired-find-file "open") (dired-create-directory "new folder")
          (dired-do-rename "rename") (dired-flag-file-deletion "delete")
          (quit-window "quit"))
        nil))

(provide 'zydra-layer-header)
;;; zydra-layer-header.el ends here
