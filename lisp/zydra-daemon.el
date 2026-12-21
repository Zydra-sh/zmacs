;;; zydra-daemon.el --- How Zydra's Emacs daemon starts  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; bin/zydra-emacs-daemon runs
;;
;;   emacs --fg-daemon=zydra -Q -L SITE-LISP -l zydra-daemon -f zydra-daemon-start
;;
;; which loads, in order:
;;
;;   1. the views and the single-writer functions (zydra-views, zydra-notes)
;;   2. Zydra's config (zydra-init), then yours: ~/.config/zydra/emacs/init.el
;;      or, when ~/.config/zydra/emacs/own-config exists, that file instead
;;      of both (it is Emacs Lisp; `(load "~/.emacs.d/init.el")' brings your
;;      usual config)
;;
;; If your file signals an error, the daemon writes the error to
;; `zydra-daemon-error-file' and exits with status 3.  The script then
;; starts it again with ZYDRA_EMACS_SAFE=1: Zydra's config only, and the
;; error as an entry in ~/notes/inbox.org.

;;; Code:

(require 'zydra-notes)
(require 'zydra-views)

(defvar zydra-daemon-config-directory
  (expand-file-name "zydra/emacs/" (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Where your layer lives: init.el, or own-config instead of Zydra's.")

(defvar zydra-daemon-error-file
  (expand-file-name "zydra/emacs-config-error"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Where a failed start leaves its error for the next start.")

(defconst zydra-daemon-failed-status 3
  "The exit status that tells the script to start again without your layer.")

(defun zydra-daemon--load-yours (file)
  "Load FILE; on an error, leave the error behind and exit."
  (condition-case err
      (load file nil t t)
    (error
     (let ((line (format "%s: %s" (abbreviate-file-name file) (error-message-string err))))
       (make-directory (file-name-directory zydra-daemon-error-file) t)
       (let ((coding-system-for-write 'utf-8-unix))
         (write-region line nil zydra-daemon-error-file nil 'silent))
       (message "zydra-daemon: %s" line)
       (kill-emacs zydra-daemon-failed-status)))))

(defun zydra-daemon--report ()
  "Put the last failed start's error in the Inbox, once."
  (when (file-exists-p zydra-daemon-error-file)
    (let ((line (with-temp-buffer
                  (insert-file-contents zydra-daemon-error-file)
                  (string-trim (buffer-string)))))
      (zydra-notes-add-entry
       "inbox.org" "Emacs started without your config"
       nil
       (concat line "\n"
               "Zydra's own config is running.  Fix the error, and your file "
               "loads the next time Emacs starts.\n"))
      (delete-file zydra-daemon-error-file))))

(defun zydra-daemon-start ()
  "Load the views, then Zydra's config and yours, or your own-config."
  (let ((own (expand-file-name "own-config" zydra-daemon-config-directory))
        (init (expand-file-name "init.el" zydra-daemon-config-directory))
        (safe (equal (getenv "ZYDRA_EMACS_SAFE") "1")))
    (zydra-views-setup)
    (cond ((and (not safe) (file-exists-p own))
           (zydra-daemon--load-yours own))
          (t
           (require 'zydra-init)
           (when (and (not safe) (file-exists-p init))
             (zydra-daemon--load-yours init))))
    (when safe
      (zydra-daemon--report))))

(provide 'zydra-daemon)
;;; zydra-daemon.el ends here
