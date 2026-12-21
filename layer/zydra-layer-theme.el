;;; zydra-layer-theme.el --- The layer's theme: faces from one palette  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The `theme' part of `zydra-layer-mode'.  A custom theme, `zydra-layer',
;; computed from the palette (`zydra-layer-colors') the way Zydra's views
;; are drawn: headings in the accent and the tag colours, blocks on a
;; surface a step off the canvas, meta lines faint, the selection a tint of
;; the accent, the mode line on the bar's glass.
;;
;; It sits on a base theme that covers the faces it doesn't name (Magit,
;; diffs and so on): in Dark, the themes that were on when the layer
;; started (for example doom-one); in Light, `zydra-layer-light-base-theme'
;; (doom-one-light) when it can be loaded.  Off puts back the themes that
;; were on before.

;;; Code:

(require 'zydra-layer)

(deftheme zydra-layer "Zydra's look, from one palette.")

(defcustom zydra-layer-light-base-theme 'doom-one-light
  "The theme under the layer's own in Light, or nil for none.
In Dark the layer keeps the themes that were on."
  :type '(choice (const :tag "None" nil) symbol)
  :group 'zydra-layer)

(defvar zydra-layer-theme--saved nil
  "The themes that were on when the layer's theme started, or `none'.")

(defvar zydra-layer-theme--base nil
  "The base theme the layer loaded itself, to unload when it stops.")

(defvar zydra-layer-theme--background-mode nil
  "`frame-background-mode' before the layer set it, as (VALUE).")

(defun zydra-layer-theme--spec (r)
  "The theme's face specs for the roles R (`zydra-layer-roles')."
  (let* ((c (lambda (role) (plist-get r role)))
         (tag (lambda (index) (aref (plist-get r :tags) index)))
         (fg (funcall c :fg))
         (canvas (funcall c :canvas))
         (accent (funcall c :accent))
         (muted (funcall c :muted))
         (faint (funcall c :faint))
         (base (funcall c :base))
         (surface (funcall c :surface))
         (surface-strong (funcall c :surface-strong))
         (select (funcall c :select))
         (rule (funcall c :rule))
         (danger (funcall c :danger))
         (warning (funcall c :warning))
         (ok (funcall c :ok))
         ;; The canvas on graphical frames and truecolor terminals; a
         ;; 256-colour terminal keeps its own background.
         (ground (lambda (&rest attributes)
                   `((((type graphic)) ,@attributes :background ,canvas)
                     (((min-colors 257)) ,@attributes :background ,canvas)
                     (t ,@attributes)))))
    `((default ,(funcall ground :foreground fg))
      (cursor ((t :background ,accent)))
      (fringe ((t :foreground ,faint :background ,canvas)))
      (header-line ((t :inherit nil :foreground ,fg :background ,base :box nil :underline nil :overline nil)))
      (mode-line ((t :inherit nil :foreground ,fg :background ,base :box nil :overline nil :underline nil)))
      (mode-line-active ((t :inherit mode-line)))
      (mode-line-inactive ((t :inherit nil :foreground ,muted :background ,surface :box nil :overline nil :underline nil)))
      (mode-line-emphasis ((t :foreground ,accent :weight bold)))
      (mode-line-highlight ((t :background ,select)))
      (mode-line-buffer-id ((t :weight bold)))
      (doom-modeline-bar ((t :background ,accent)))
      (doom-modeline-bar-inactive ((t :background ,surface)))
      (doom-modeline-buffer-file ((t :weight bold)))
      (doom-modeline-buffer-modified ((t :foreground ,warning :weight bold)))
      (doom-modeline-project-dir ((t :foreground ,accent :weight bold)))
      (doom-modeline-info ((t :foreground ,ok)))
      (doom-modeline-warning ((t :foreground ,warning)))
      (doom-modeline-urgent ((t :foreground ,danger)))
      (solaire-default-face ,(funcall ground :inherit 'default))
      (solaire-fringe-face ((t :inherit fringe)))
      (solaire-line-number-face ((t :inherit line-number)))
      (solaire-hl-line-face ((t :inherit hl-line)))
      (solaire-mode-line-face ((t :inherit mode-line)))
      (solaire-mode-line-inactive-face ((t :inherit mode-line-inactive)))
      (solaire-header-line-face ((t :inherit header-line)))
      (vertical-border ((t :foreground ,rule)))
      (window-divider ((t :foreground ,rule)))
      (window-divider-first-pixel ((t :foreground ,rule)))
      (window-divider-last-pixel ((t :foreground ,rule)))
      (line-number ((t :foreground ,faint :background ,canvas)))
      (line-number-current-line ((t :foreground ,fg :background ,surface :weight bold)))
      (minibuffer-prompt ((t :weight bold :foreground ,accent)))
      (region ((t :background ,select :extend t)))
      (secondary-selection ((t :background ,surface-strong :extend t)))
      (highlight ((t :background ,select :foreground ,fg)))
      (hl-line ((t :background ,surface :extend t)))
      (isearch ((t :foreground ,canvas :background ,warning :weight bold)))
      (isearch-fail ((t :foreground ,danger :background ,surface)))
      (lazy-highlight ((t :background ,surface-strong :foreground ,fg)))
      (match ((t :foreground ,accent :weight bold)))
      (show-paren-match ((t :foreground ,accent :background ,surface-strong :weight bold)))
      (show-paren-mismatch ((t :foreground ,canvas :background ,danger)))
      (shadow ((t :foreground ,muted)))
      (link ((t :foreground ,accent :underline t)))
      (link-visited ((t :foreground ,(funcall tag 1) :underline t)))
      (button ((t :inherit link)))
      (tooltip ((t :foreground ,fg :background ,base)))
      (error ((t :foreground ,danger :weight bold)))
      (warning ((t :foreground ,warning :weight bold)))
      (success ((t :foreground ,ok :weight bold)))
      (trailing-whitespace ((t :background ,danger)))
      (escape-glyph ((t :foreground ,(funcall tag 2))))
      (completions-common-part ((t :foreground ,accent)))
      (completions-first-difference ((t :weight bold)))
      (vertico-current ((t :background ,select :extend t)))
      (vertico-group-title ((t :foreground ,muted :slant italic)))
      (vertico-group-separator ((t :foreground ,rule :strike-through t)))
      (icomplete-selected-match ((t :background ,select)))
      (orderless-match-face-0 ((t :foreground ,accent :weight bold)))
      (orderless-match-face-1 ((t :foreground ,(funcall tag 1) :weight bold)))
      (orderless-match-face-2 ((t :foreground ,(funcall tag 2) :weight bold)))
      (orderless-match-face-3 ((t :foreground ,(funcall tag 3) :weight bold)))
      (marginalia-documentation ((t :foreground ,muted :slant italic)))
      (consult-file ((t :foreground ,fg)))
      (which-key-key-face ((t :foreground ,accent :weight bold)))
      (which-key-command-description-face ((t :foreground ,fg)))
      (which-key-group-description-face ((t :foreground ,(funcall tag 1))))
      (which-key-separator-face ((t :foreground ,faint)))
      (font-lock-comment-face ((t :foreground ,muted :slant italic)))
      (font-lock-comment-delimiter-face ((t :foreground ,faint :slant italic)))
      (font-lock-doc-face ((t :foreground ,muted :slant italic)))
      (font-lock-string-face ((t :foreground ,(funcall tag 3))))
      (font-lock-keyword-face ((t :foreground ,(funcall tag 1))))
      (font-lock-builtin-face ((t :foreground ,(funcall tag 1))))
      (font-lock-function-name-face ((t :foreground ,accent)))
      (font-lock-type-face ((t :foreground ,(funcall tag 4))))
      (font-lock-constant-face ((t :foreground ,(funcall tag 2))))
      (font-lock-variable-name-face ((t :foreground ,(funcall tag 5))))
      (font-lock-warning-face ((t :foreground ,warning :weight bold)))
      (font-lock-preprocessor-face ((t :foreground ,(funcall tag 1))))
      (font-lock-negation-char-face ((t :foreground ,danger)))
      (rainbow-delimiters-depth-1-face ((t :foreground ,accent)))
      (rainbow-delimiters-depth-2-face ((t :foreground ,(funcall tag 1))))
      (rainbow-delimiters-depth-3-face ((t :foreground ,(funcall tag 2))))
      (rainbow-delimiters-depth-4-face ((t :foreground ,(funcall tag 3))))
      (rainbow-delimiters-depth-5-face ((t :foreground ,(funcall tag 4))))
      (rainbow-delimiters-depth-6-face ((t :foreground ,(funcall tag 5))))
      (rainbow-delimiters-depth-7-face ((t :foreground ,accent)))
      (rainbow-delimiters-depth-8-face ((t :foreground ,(funcall tag 1))))
      (rainbow-delimiters-depth-9-face ((t :foreground ,(funcall tag 2))))
      (rainbow-delimiters-unmatched-face ((t :foreground ,danger :weight bold)))
      (hl-todo ((t :foreground ,warning :weight bold)))
      (dashboard-banner-logo-title ((t :foreground ,accent :weight bold)))
      (dashboard-heading ((t :foreground ,accent :weight bold)))
      (dashboard-items-face ((t :foreground ,fg :weight normal)))
      (dashboard-no-items-face ((t :foreground ,muted)))
      (dashboard-footer-face ((t :foreground ,muted :slant italic)))
      (dired-directory ((t :foreground ,accent :weight bold)))
      (dired-header ((t :foreground ,accent :weight bold)))
      (dired-marked ((t :foreground ,warning :weight bold)))
      (dired-flagged ((t :foreground ,danger :weight bold)))
      (dired-symlink ((t :foreground ,(funcall tag 2))))
      (dired-ignored ((t :foreground ,faint)))
      (denote-faces-date ((t :foreground ,muted)))
      (denote-faces-time ((t :foreground ,muted)))
      (denote-faces-title ((t :foreground ,fg)))
      (denote-faces-keywords ((t :foreground ,accent)))
      (denote-faces-signature ((t :foreground ,warning)))
      (denote-faces-extension ((t :foreground ,faint)))
      (denote-faces-delimiter ((t :foreground ,faint)))
      (denote-faces-subdirectory ((t :foreground ,muted :weight bold)))
      (denote-faces-link ((t :inherit link)))
      (org-document-title ((t :weight bold :foreground ,fg :height 1.2)))
      (org-document-info ((t :foreground ,muted)))
      (org-document-info-keyword ((t :foreground ,faint)))
      (org-meta-line ((t :foreground ,faint)))
      (org-drawer ((t :foreground ,faint)))
      (org-special-keyword ((t :foreground ,faint)))
      (org-property-value ((t :foreground ,muted)))
      (org-block ((t :background ,surface :extend t)))
      (org-block-begin-line ((t :foreground ,faint :background ,surface :extend t)))
      (org-block-end-line ((t :foreground ,faint :background ,surface :extend t)))
      (org-code ((t :foreground ,(funcall tag 2))))
      (org-verbatim ((t :foreground ,(funcall tag 3))))
      (org-quote ((t :background ,surface :slant italic :extend t)))
      (org-table ((t :foreground ,fg)))
      (org-formula ((t :foreground ,(funcall tag 2))))
      (org-level-1 ((t :weight bold :foreground ,accent :height 1.1)))
      (org-level-2 ((t :weight bold :foreground ,(funcall tag 1))))
      (org-level-3 ((t :weight bold :foreground ,(funcall tag 2))))
      (org-level-4 ((t :weight bold :foreground ,(funcall tag 3))))
      (org-level-5 ((t :weight bold :foreground ,(funcall tag 4))))
      (org-level-6 ((t :weight bold :foreground ,(funcall tag 5))))
      (org-level-7 ((t :weight bold :foreground ,accent)))
      (org-level-8 ((t :weight bold :foreground ,(funcall tag 1))))
      (org-headline-done ((t :foreground ,muted)))
      (org-todo ((t :weight bold :foreground ,danger)))
      (org-done ((t :weight bold :foreground ,ok)))
      (org-date ((t :foreground ,muted :underline nil)))
      (org-tag ((t :foreground ,muted :weight normal)))
      (org-link ((t :inherit link)))
      (org-footnote ((t :foreground ,accent)))
      (org-checkbox ((t :foreground ,accent :weight bold)))
      (org-checkbox-statistics-todo ((t :foreground ,warning)))
      (org-checkbox-statistics-done ((t :foreground ,ok)))
      (org-list-dt ((t :weight bold)))
      (org-priority ((t :foreground ,warning)))
      (org-ellipsis ((t :foreground ,faint)))
      (org-warning ((t :foreground ,warning :weight bold)))
      (org-agenda-structure ((t :foreground ,accent :weight bold)))
      (org-agenda-date ((t :foreground ,fg :weight bold)))
      (org-agenda-date-today ((t :foreground ,accent :weight bold)))
      (org-agenda-date-weekend ((t :foreground ,muted :weight bold)))
      (org-agenda-done ((t :foreground ,muted)))
      (org-agenda-current-time ((t :foreground ,accent :weight bold)))
      (org-time-grid ((t :foreground ,faint)))
      (org-scheduled ((t :foreground ,fg)))
      (org-scheduled-today ((t :foreground ,fg :weight bold)))
      (org-scheduled-previously ((t :foreground ,warning)))
      (org-upcoming-deadline ((t :foreground ,warning)))
      (org-upcoming-distant-deadline ((t :foreground ,muted)))
      (org-imminent-deadline ((t :foreground ,danger :weight bold)))
      (org-super-agenda-header ((t :foreground ,accent :weight bold)))
      (org-modern-label ((t :height 0.9 :width condensed :weight regular :underline nil)))
      (org-modern-tag ((t :inherit org-modern-label :foreground ,fg :background ,surface-strong)))
      (org-modern-todo ((t :inherit org-modern-label :weight bold :foreground ,canvas :background ,danger)))
      (org-modern-done ((t :inherit org-modern-label :foreground ,fg :background ,surface-strong)))
      (org-modern-date-active ((t :inherit org-modern-label :foreground ,fg :background ,select)))
      (org-modern-time-active ((t :inherit org-modern-label :weight bold :foreground ,canvas :background ,accent)))
      (org-modern-date-inactive ((t :inherit org-modern-label :foreground ,muted :background ,surface)))
      (org-modern-time-inactive ((t :inherit org-modern-label :foreground ,muted :background ,surface-strong)))
      (org-modern-priority ((t :inherit org-modern-label :foreground ,canvas :background ,warning)))
      (org-modern-statistics ((t :inherit org-modern-label :foreground ,muted)))
      (org-modern-block-name ((t :foreground ,faint)))
      (org-modern-horizontal-rule ((t :foreground ,rule :strike-through t)))
      (org-modern-symbol ((t :foreground ,accent)))
      (valign-table-fallback ((t :foreground ,fg))))))

(defun zydra-layer-theme--frames ()
  "Tell every frame its background mode changed."
  (dolist (frame (frame-list))
    (frame-set-background-mode frame)))

(defun zydra-layer-theme--loadable-p (theme)
  "Non-nil if THEME is defined or its file can be found."
  (or (custom-theme-p theme)
      (locate-file (concat (symbol-name theme) "-theme.el") (custom-theme--load-path) '("" "c"))))

(defvar highlight-indent-guides-auto-enabled)
(declare-function highlight-indent-guides-auto-set-faces "highlight-indent-guides")

(defun zydra-layer-theme--quietly (switch)
  "Call SWITCH, which turns themes on and off, then let the packages that
derive faces from the default face (highlight-indent-guides) look once.
In between, a terminal frame can have no default colours at all, and
highlight-indent-guides would complain at each step."
  (let ((guides (and (boundp 'highlight-indent-guides-auto-enabled) highlight-indent-guides-auto-enabled)))
    (let ((highlight-indent-guides-auto-enabled nil))
      (funcall switch))
    (when (and guides (fboundp 'highlight-indent-guides-auto-set-faces))
      (highlight-indent-guides-auto-set-faces))))

(defun zydra-layer-theme--enable ()
  "Put the layer's theme on, over the base theme of its variant."
  (unless zydra-layer-theme--saved
    (setq zydra-layer-theme--saved (or (remq 'zydra-layer custom-enabled-themes) 'none)
          zydra-layer-theme--background-mode (list frame-background-mode)))
  (let ((saved (if (eq zydra-layer-theme--saved 'none) nil zydra-layer-theme--saved)))
    (when (custom-theme-enabled-p 'zydra-layer) (disable-theme 'zydra-layer))
    (if (eq zydra-layer-variant 'light)
        (progn
          (mapc #'disable-theme saved)
          (when (and zydra-layer-light-base-theme
                     (not (memq zydra-layer-light-base-theme saved))
                     (zydra-layer-theme--loadable-p zydra-layer-light-base-theme))
            (condition-case err
                (progn (load-theme zydra-layer-light-base-theme t)
                       (setq zydra-layer-theme--base zydra-layer-light-base-theme))
              (error (message "Zydra look: no light base theme (%s)" (error-message-string err))))))
      (when zydra-layer-theme--base
        (disable-theme zydra-layer-theme--base)
        (setq zydra-layer-theme--base nil))
      (dolist (theme (reverse saved))
        (unless (custom-theme-enabled-p theme) (enable-theme theme)))))
  (setq frame-background-mode zydra-layer-variant)
  (zydra-layer-theme--frames)
  ;; A disabled theme keeps its old settings, and `enable-theme' would put
  ;; them back over the new ones: start the theme empty each time.
  (put 'zydra-layer 'theme-settings nil)
  (apply #'custom-theme-set-faces 'zydra-layer (zydra-layer-theme--spec (zydra-layer-roles)))
  (enable-theme 'zydra-layer))

(defun zydra-layer-theme--disable ()
  "Put back the themes that were on, then take the layer's theme off."
  (when zydra-layer-theme--saved
    (let ((saved (if (eq zydra-layer-theme--saved 'none) nil zydra-layer-theme--saved)))
      (dolist (theme (reverse saved))
        (unless (custom-theme-enabled-p theme) (enable-theme theme)))))
  (when (custom-theme-enabled-p 'zydra-layer) (disable-theme 'zydra-layer))
  (when zydra-layer-theme--base
    (disable-theme zydra-layer-theme--base)
    (setq zydra-layer-theme--base nil))
  (when zydra-layer-theme--saved
    (setq frame-background-mode (car zydra-layer-theme--background-mode)
          zydra-layer-theme--saved nil
          zydra-layer-theme--background-mode nil)
    (zydra-layer-theme--frames)))

(defun zydra-layer-theme-enable ()
  "Put the layer's theme on, over the base theme of its variant."
  (zydra-layer-theme--quietly #'zydra-layer-theme--enable))

(defun zydra-layer-theme-disable ()
  "Take the layer's theme off and put back the themes that were on."
  (zydra-layer-theme--quietly #'zydra-layer-theme--disable))

(provide 'zydra-layer-theme)
;;; zydra-layer-theme.el ends here
