;;; zydra-init.el --- Zydra's shipped Emacs config  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The config the daemon runs unless ~/.config/zydra/emacs/own-config
;; replaces it (ZPKM spec v1 5.4).  Your ~/.config/zydra/emacs/init.el
;; loads after this file.
;;
;; Keys a normal editor has, and nothing else needed:
;;
;;   Ctrl+C Ctrl+X Ctrl+V  copy, cut, paste (on a selection; cua-mode)
;;   Ctrl+Z Ctrl+Y         undo, redo
;;   Ctrl+S                save (files also save themselves after a second)
;;   Ctrl+F                find (again for the next match)
;;   Ctrl+N Ctrl+O         new note, open a note
;;   Ctrl+K                commands (search them by name)
;;   Ctrl+W                close this window
;;   Esc                   back out: a prompt, a selection, a note
;;
;; Nothing is bound to Meta, because Zydra owns the Alt chords, and nothing
;; needs Ctrl+Shift, which terminals without the Kitty keyboard protocol
;; send as plain Ctrl.  Colours are the desktop theme's, as the terminal
;; reports them (zydra-look.el), so the faces follow the theme.

;;; Code:

(require 'cua-base)
(require 'autorevert)
(require 'icomplete)
(require 'org)
(require 'ob-core)
(require 'ol)
(require 'server)
(require 'zydra-views)

;;;; Chrome

(menu-bar-mode -1)
(setq inhibit-startup-screen t
      inhibit-startup-echo-area-message t
      initial-scratch-message nil
      ring-bell-function #'ignore
      use-dialog-box nil
      use-short-answers t
      server-client-instructions nil)
(setq-default mode-line-format nil)

(defun zydra-init-file-header ()
  "The header row of a buffer that no view gave its own."
  (zydra-look-header (zydra-look-icon 'note)
                     (concat (or zydra-title (buffer-name))
                             (if (and buffer-file-name (buffer-modified-p)) " *" ""))
                     (append (and zydra-views-back '(("Esc" "back")))
                             '(("Ctrl+S" "save") ("Ctrl+K" "commands") ("Ctrl+W" "close")))))

(setq-default header-line-format '(:eval (zydra-init-file-header)))

;;;; Files

(setq create-lockfiles nil
      make-backup-files nil
      auto-save-default nil
      auto-save-visited-interval 1
      auto-revert-verbose nil
      auto-revert-avoid-polling t
      org-agenda-files (list (zydra-notes--dir)))
(auto-save-visited-mode 1)
(global-auto-revert-mode 1)
(add-hook 'text-mode-hook #'visual-line-mode)

;;;; Safety: nothing in a file runs code without asking

(setq enable-local-eval nil
      enable-local-variables :safe
      org-link-elisp-confirm-function #'yes-or-no-p
      org-link-shell-confirm-function #'yes-or-no-p
      org-confirm-babel-evaluate t
      org-export-use-babel nil)

(defun zydra-init--no-babel (run &rest args)
  "Call RUN with ARGS, except in the notes folder: code blocks there never run."
  (if (and buffer-file-name
           (file-in-directory-p buffer-file-name (zydra-notes--dir)))
      (user-error "%s" "Code blocks in notes don't run")
    (apply run args)))

(advice-add 'org-babel-execute-src-block :around #'zydra-init--no-babel)

;;;; Keys

(defun zydra-escape ()
  "Back out: leave the prompt, drop the selection, or leave a note."
  (interactive)
  (cond ((minibufferp) (abort-minibuffers))
        ((region-active-p) (deactivate-mark))
        ((and (or (zydra-notes-note-buffer-p) zydra-views-back) (window-prev-buffers))
         (previous-buffer))
        (t (keyboard-quit))))

(defun zydra-close ()
  "Close this window: save its file, then end the emacsclient that shows it."
  (interactive)
  (save-some-buffers t (lambda () (and buffer-file-name (buffer-modified-p))))
  (if (frame-parameter nil 'client)
      (save-buffers-kill-terminal)
    (delete-window)))

(defvar-keymap zydra-keys-map
  :doc "Zydra's keys.  None uses Meta or needs Shift."
  "<remap> <undo>" #'undo-only
  "C-y" #'undo-redo
  "C-s" #'save-buffer
  "C-f" #'isearch-forward
  "C-n" #'zydra-note-new
  "C-o" #'zydra-note-open
  "C-k" #'execute-extended-command
  "C-w" #'zydra-close
  "<escape>" #'zydra-escape)

(define-minor-mode zydra-keys-mode
  "Zydra's keys, everywhere but the minibuffer."
  :global t
  :group 'zydra
  :keymap zydra-keys-map)

(defun zydra-init--minibuffer-keys ()
  "Leave the minibuffer its own keys (Ctrl+N and Ctrl+P move in completions)."
  (setq-local zydra-keys-mode nil))

(add-hook 'minibuffer-setup-hook #'zydra-init--minibuffer-keys)
(keymap-set minibuffer-local-map "<escape>" #'abort-minibuffers)
(keymap-set isearch-mode-map "C-f" #'isearch-repeat-forward)
(keymap-set isearch-mode-map "<escape>" #'isearch-exit)

(cua-mode 1)
(zydra-keys-mode 1)
(xterm-mouse-mode 1)
;; The daemon starts with `mouse-wheel-mode' on but mwheel not loaded, so
;; the wheel events xterm-mouse makes (<wheel-up>, <wheel-down>) had no
;; binding and the wheel scrolled nothing.  Turning the mode on binds them.
(require 'mwheel)
(mouse-wheel-mode 1)
(fido-vertical-mode 1)

;; A terminal sends Esc as the first byte of other keys (arrows are ESC [ A),
;; so Emacs reads a lone Esc as the start of a Meta key.  When nothing follows
;; it within `zydra-init-esc-delay', it is <escape>.

(defvar zydra-init-esc-delay 0.02
  "Seconds to wait after Esc for the rest of a key sequence.")

(defun zydra-init--esc (map)
  "<escape> when Esc came alone, else MAP (the Esc prefix map)."
  (if (and (let ((keys (this-single-command-keys)))
             (and (> (length keys) 0) (eq (aref keys (1- (length keys))) ?\e)))
           (sit-for zydra-init-esc-delay t))
      [escape]
    map))

(defun zydra-init--esc-setup ()
  "Make a lone Esc <escape> on this terminal."
  (let ((map (lookup-key input-decode-map [?\e])))
    (unless (and (consp map) (eq (car map) 'menu-item))
      (define-key input-decode-map [?\e]
                  `(menu-item "" ,(or map (make-sparse-keymap)) :filter zydra-init--esc)))))

(add-hook 'tty-setup-hook #'zydra-init--esc-setup 90)

;;;; Look

;; The faces follow the desktop's theme: its colours as the terminal
;; reports them (zydra-look.el), in truecolor, else the terminal's named
;; ANSI colours.  The default face keeps the terminal's own foreground
;; and background.

(deftheme zydra "Zydra's faces, in the desktop theme's colours.")

(defun zydra-init--faces ()
  "The zydra theme's faces for the current colours."
  (let* ((r (zydra-look-roles))
         (c (lambda (role fallback) (if r (plist-get r role) fallback)))
         (tag (lambda (index fallback) (if r (aref (plist-get r :tags) index) fallback)))
         (accent (funcall c :accent "blue"))
         (fg (funcall c :fg "white")))
    `((header-line ((t :inherit nil :weight normal :foreground ,fg ,@(and r (list :background (plist-get r :base))))))
      (mode-line ((t :inverse-video t)))
      (vertical-border ((t :foreground ,(funcall c :rule "white"))))
      (minibuffer-prompt ((t :weight bold :foreground ,accent)))
      (region ((t ,@(if r (list :background (plist-get r :select)) '(:inverse-video t)))))
      (highlight ((t ,@(if r (list :background (plist-get r :select)) '(:inverse-video t)))))
      (hl-line ((t ,@(if r (list :background (plist-get r :surface)) '(:underline t)))))
      (isearch ((t :foreground ,(funcall c :canvas "black") :background ,(funcall c :warning "yellow"))))
      (lazy-highlight ((t ,@(if r (list :background (plist-get r :surface-strong)) '(:underline t)))))
      (completions-common-part ((t :foreground ,accent)))
      (icomplete-selected-match ((t ,@(if r (list :background (plist-get r :select)) '(:inverse-video t)))))
      (shadow ((t :foreground ,(funcall c :muted "white") :weight ,(if r 'normal 'light))))
      (link ((t :foreground ,accent :underline t)))
      (error ((t :foreground ,(funcall c :danger "red") :weight bold)))
      (warning ((t :foreground ,(funcall c :warning "yellow") :weight bold)))
      (success ((t :foreground ,(funcall c :ok "green") :weight bold)))
      (font-lock-comment-face ((t :foreground ,(funcall c :muted "white") :slant italic)))
      (font-lock-string-face ((t :foreground ,(funcall tag 3 "green"))))
      (font-lock-keyword-face ((t :foreground ,(funcall tag 1 "magenta"))))
      (font-lock-function-name-face ((t :foreground ,accent)))
      (font-lock-type-face ((t :foreground ,(funcall tag 4 "yellow"))))
      (font-lock-constant-face ((t :foreground ,(funcall tag 2 "cyan"))))
      (font-lock-variable-name-face ((t :foreground ,(funcall tag 5 "red"))))
      (org-document-title ((t :weight bold :foreground ,fg)))
      (org-document-info-keyword ((t :foreground ,(funcall c :faint "white"))))
      (org-meta-line ((t :foreground ,(funcall c :faint "white"))))
      (org-drawer ((t :foreground ,(funcall c :faint "white"))))
      (org-special-keyword ((t :foreground ,(funcall c :faint "white"))))
      (org-property-value ((t :foreground ,(funcall c :muted "white"))))
      (org-block ((t ,@(and r (list :background (plist-get r :surface) :extend t)))))
      (org-block-begin-line ((t :foreground ,(funcall c :faint "white"))))
      (org-block-end-line ((t :foreground ,(funcall c :faint "white"))))
      (org-level-1 ((t :weight bold :foreground ,accent)))
      (org-level-2 ((t :weight bold :foreground ,(funcall tag 1 "magenta"))))
      (org-level-3 ((t :weight bold :foreground ,(funcall tag 2 "cyan"))))
      (org-level-4 ((t :weight bold :foreground ,(funcall tag 3 "green"))))
      (org-todo ((t :weight bold :foreground ,(funcall c :danger "red"))))
      (org-done ((t :weight bold :foreground ,(funcall c :ok "green"))))
      (org-date ((t :foreground ,(funcall c :muted "cyan") :underline nil)))
      (org-tag ((t :foreground ,(funcall c :muted "white"))))
      (org-link ((t :inherit link)))
      (org-checkbox ((t :foreground ,accent :weight bold)))
      (org-list-dt ((t :weight bold))))))

(defun zydra-init-faces ()
  "Give the zydra theme the current colours."
  (apply #'custom-theme-set-faces 'zydra (zydra-init--faces))
  (enable-theme 'zydra))

(let ((table (or standard-display-table (setq standard-display-table (make-display-table)))))
  (set-display-table-slot table 'vertical-border (make-glyph-code ?│ 'vertical-border)))

(zydra-init-faces)
(add-hook 'zydra-look-change-hook #'zydra-init-faces)

(provide 'zydra-init)
;;; zydra-init.el ends here
