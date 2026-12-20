;;; zydra-init.el --- Zydra's shipped Emacs config  -*- lexical-binding: t; -*-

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
;; send as plain Ctrl.  Colours are the terminal's eight ANSI colours, which
;; Zydra sets from the desktop's theme, so the faces follow the theme.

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
  "The header line of a buffer that no view gave its own."
  (zydra-views-header (concat (buffer-name) (if (and buffer-file-name (buffer-modified-p)) " *" ""))
                      '("Ctrl+S" "save") '("Ctrl+K" "commands") '("Ctrl+W" "close")))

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
        ((and (zydra-notes-note-buffer-p) (window-prev-buffers))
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

(deftheme zydra "Zydra's faces, in the terminal's ANSI colours.")

(custom-theme-set-faces
 'zydra
 '(header-line ((t :inherit nil :weight normal)))
 '(zydra-header ((t :weight bold :foreground "blue")))
 '(zydra-key ((t :foreground "black" :background "white")))
 '(mode-line ((t :inverse-video t)))
 '(minibuffer-prompt ((t :weight bold :foreground "blue")))
 '(region ((t :inverse-video t)))
 '(isearch ((t :foreground "black" :background "yellow")))
 '(lazy-highlight ((t :underline t)))
 '(shadow ((t :weight light)))
 '(link ((t :foreground "blue" :underline t)))
 '(error ((t :foreground "red" :weight bold)))
 '(warning ((t :foreground "yellow" :weight bold)))
 '(success ((t :foreground "green" :weight bold)))
 '(font-lock-comment-face ((t :weight light :slant italic)))
 '(font-lock-string-face ((t :foreground "green")))
 '(font-lock-keyword-face ((t :foreground "magenta")))
 '(font-lock-function-name-face ((t :foreground "blue")))
 '(font-lock-type-face ((t :foreground "yellow")))
 '(font-lock-constant-face ((t :foreground "cyan")))
 '(font-lock-variable-name-face ((t :foreground "red")))
 '(org-document-title ((t :weight bold :foreground "blue")))
 '(org-document-info-keyword ((t :weight light)))
 '(org-meta-line ((t :weight light)))
 '(org-level-1 ((t :weight bold :foreground "blue")))
 '(org-level-2 ((t :weight bold :foreground "magenta")))
 '(org-level-3 ((t :weight bold :foreground "cyan")))
 '(org-level-4 ((t :weight bold :foreground "green")))
 '(org-todo ((t :weight bold :foreground "red")))
 '(org-done ((t :weight bold :foreground "green")))
 '(org-date ((t :foreground "cyan")))
 '(org-tag ((t :weight light)))
 '(org-agenda-date ((t :foreground "blue")))
 '(org-agenda-date-today ((t :weight bold :foreground "blue" :underline t)))
 '(org-agenda-date-weekend ((t :foreground "blue" :weight light)))
 '(org-scheduled ((t :foreground "green")))
 '(org-scheduled-today ((t :foreground "green" :weight bold)))
 '(org-agenda-structure ((t :weight bold))))

(enable-theme 'zydra)

(provide 'zydra-init)
;;; zydra-init.el ends here
