;;; zydra-layer.el --- Zydra's look for an everyday Emacs  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The look of Zydra's Emacs views (the ZPKM Notes and Calendar windows),
;; as a layer for an ordinary Emacs config.  Off until you turn it on:
;;
;;   (require 'zydra-layer)
;;   (zydra-layer-mode 1)
;;
;; `zydra-layer-parts' picks what it changes:
;;
;;   theme   faces from one palette, in truecolor, Dark or Light
;;           (zydra-layer-theme.el)
;;   header  a header row like Zydra's bar: the buffer's icon and name in a
;;           powerline segment, then the mode's keys as keycaps
;;           (zydra-layer-header.el)
;;   agenda  `zydra-layer-week': the agenda as a week grid, days in columns
;;           (zydra-layer-week.el)
;;   notes   `zydra-layer-notes': the Denote notes as a list with a reading
;;           pane (zydra-layer-notes.el)
;;
;; The palette is your own theme's (`zydra-layer-own-palette', which zmacs's
;; home-manager module fills from programs.zmacs.look.ownPalette) or Zydra's desktop presets, chosen by
;; `zydra-layer-palette'; `zydra-layer-variant' picks Dark or Light.  The
;; colours of the header row, the week grid and the note list are derived
;; from that palette the way Zydra's desktop derives its bar: the bar's
;; glass over the canvas, the accent's tint for the segment, keycaps in the
;; ink.  Turning the mode off puts back the themes and header rows it found.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'face-remap)

(defgroup zydra-layer nil
  "Zydra's look for an everyday Emacs."
  :group 'faces
  :prefix "zydra-layer-")

;;;; Settings

(defcustom zydra-layer-parts '(theme header agenda notes)
  "What `zydra-layer-mode' changes.
A list of `theme' (faces from the palette), `header' (Zydra's header
row in Org, agenda and Dired buffers), `agenda' (the week grid,
`zydra-layer-week', also under \"z\" in `org-agenda') and `notes' (the
Denote note list, `zydra-layer-notes').  Set it before turning the
mode on, or use `zydra-layer-toggle-part'."
  :type '(set (const theme) (const header) (const agenda) (const notes))
  :group 'zydra-layer)

(defcustom zydra-layer-palette 'own
  "Whose colours: `own' (your theme's, `zydra-layer-own-palette') or
`zydra' (Zydra desktop's Dark and Light presets)."
  :type '(choice (const own) (const zydra))
  :group 'zydra-layer)

(defcustom zydra-layer-variant 'dark
  "`dark' or `light'.  `zydra-layer-toggle-variant' switches it."
  :type '(choice (const dark) (const light))
  :group 'zydra-layer)

(defvar zydra-layer-own-palette nil
  "Your theme's colours as an alist of (NAME . \"#rrggbb\"), NAME one of
bg, fg, alt-bg, alt-fg, accent, base0 to base8, and red, orange, green,
teal, yellow, blue, magenta, violet, cyan, pink (each also as NAME-dark).
zmacs's home-manager module sets it from programs.zmacs.look.ownPalette.
Nil means Doom One's.")

(defconst zydra-layer--doom-one
  '((bg . "#282c34") (fg . "#bbc2cf") (alt-bg . "#21242b") (alt-fg . "#5B6268")
    (accent . "#a9a1e1") (base4 . "#3f3f3f") (base8 . "#dfdfdf")
    (red . "#ff6c6b") (orange . "#da8548") (green . "#98be65") (teal . "#4db5bd")
    (yellow . "#ECBE7B") (blue . "#51afef") (magenta . "#c678dd") (violet . "#a9a1e1")
    (cyan . "#46D9FF") (pink . "#D588D2"))
  "Doom One's colours, when no own palette is set.")

(defconst zydra-layer--doom-one-light
  '((bg . "#fafafa") (fg . "#383a42") (base4 . "#c9c9c9") (base8 . "#1b2229")
    (red . "#e45649") (orange . "#da8548") (green . "#50a14f") (teal . "#4db5bd")
    (yellow . "#986801") (blue . "#4078f2") (magenta . "#a626a4") (violet . "#b751b6")
    (cyan . "#0184bc") (pink . "#c74fb4"))
  "Doom One Light, the light counterpart of the own palette.")

(defconst zydra-layer--zydra-dark
  '(:foreground "#e1e5ef" :background "#161a24"
    :palette ["#161a24" "#da484b" "#78c882" "#d6ac5c" "#7aa2eb" "#9a6dcd" "#319dab" "#e1e5ef"
              "#2d3342" "#da484b" "#78c882" "#d6ac5c" "#7aa2eb" "#9a6dcd" "#319dab" "#ffffff"])
  "Zydra desktop's Dark preset.")

(defconst zydra-layer--zydra-light
  '(:foreground "#23262d" :background "#f7f7f2"
    :palette ["#f7f7f2" "#da484b" "#4e9a5a" "#966814" "#3460b2" "#9a6dcd" "#319dab" "#23262d"
              "#dce0e4" "#da484b" "#4e9a5a" "#966814" "#3460b2" "#9a6dcd" "#319dab" "#000000"])
  "Zydra desktop's Light preset.")

(defconst zydra-layer--danger "#c8625c"
  "The desktop's muted red of failures.")

(defconst zydra-layer--green "#78c882"
  "The desktop's soft green.")

;;;; Colour arithmetic

(defun zydra-layer--rgb (hex)
  "HEX (\"#rrggbb\") as a list of three bytes."
  (list (string-to-number (substring hex 1 3) 16)
        (string-to-number (substring hex 3 5) 16)
        (string-to-number (substring hex 5 7) 16)))

(defun zydra-layer--hex (rgb)
  "RGB (three numbers 0 to 255) as \"#rrggbb\"."
  (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (max 0 (min 255 (round c)))) rgb)))

(defun zydra-layer-mix (base top amount)
  "AMOUNT (0 to 1) of TOP over BASE, both \"#rrggbb\"."
  (zydra-layer--hex (seq-mapn (lambda (b c) (+ b (* (- c b) amount)))
                              (zydra-layer--rgb base) (zydra-layer--rgb top))))

(defun zydra-layer--luminance (hex)
  "HEX's WCAG relative luminance."
  (pcase-let ((`(,r ,g ,b)
               (mapcar (lambda (c)
                         (let ((c (/ c 255.0)))
                           (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4))))
                       (zydra-layer--rgb hex))))
    (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))

(defun zydra-layer-contrast (a b)
  "The WCAG contrast ratio of A and B."
  (let ((a (zydra-layer--luminance a)) (b (zydra-layer--luminance b)))
    (/ (+ (max a b) 0.05) (+ (min a b) 0.05))))

(defun zydra-layer-text-on (fill text)
  "TEXT as it reads on FILL (4.5:1): itself, else mixed in tenths toward
black or white, whichever reads better there."
  (let ((toward (if (>= (zydra-layer-contrast "#ffffff" fill) (zydra-layer-contrast "#000000" fill))
                    "#ffffff" "#000000")))
    (or (seq-find (lambda (colour) (>= (zydra-layer-contrast colour fill) 4.5))
                  (mapcar (lambda (step) (zydra-layer-mix text toward (/ step 10.0))) (number-sequence 0 10)))
        toward)))

(defun zydra-layer-dark-p (hex)
  "Non-nil if HEX is a dark colour, as Zydra's desktop decides it."
  (pcase-let ((`(,r ,g ,b) (zydra-layer--rgb hex)))
    (< (+ (* 54 r) (* 183 g) (* 19 b)) (* 128 256))))

;;;; The palette

(defun zydra-layer--normal (hex)
  "HEX lower-cased with its #, or nil when HEX isn't #rrggbb."
  (and (stringp hex)
       (let ((hex (if (string-prefix-p "#" hex) hex (concat "#" hex))))
         (and (string-match-p "\\`#[[:xdigit:]]\\{6\\}\\'" hex) (downcase hex)))))

(defun zydra-layer--own ()
  "The own palette alist, with Doom One's colours where it has none."
  (let ((own (seq-filter (lambda (pair) (and (symbolp (car pair)) (zydra-layer--normal (cdr pair))))
                         zydra-layer-own-palette)))
    (append own zydra-layer--doom-one)))

(defun zydra-layer--accent-name (own)
  "The name of OWN's colour the accent is (violet for Doom One's)."
  (let ((accent (zydra-layer--normal (alist-get 'accent own))))
    (or (seq-find (lambda (name) (equal (zydra-layer--normal (alist-get name own)) accent))
                  '(violet blue magenta cyan teal green yellow orange red pink))
        'blue)))

(defun zydra-layer--sixteen (alist accent)
  "The 16 ANSI colours from ALIST with ACCENT in the blue slot (4)."
  (let ((c (lambda (name) (zydra-layer--normal (alist-get name alist)))))
    (vector (funcall c 'bg) (funcall c 'red) (funcall c 'green) (funcall c 'yellow)
            accent (funcall c 'magenta) (funcall c 'cyan) (funcall c 'fg)
            (or (funcall c 'base4) (funcall c 'bg)) (funcall c 'red) (funcall c 'green) (funcall c 'yellow)
            (funcall c 'blue) (funcall c 'magenta) (funcall c 'cyan) (or (funcall c 'base8) (funcall c 'fg)))))

(defun zydra-layer-colors (&optional palette variant)
  "The colours for PALETTE and VARIANT (default the settings), as a plist
of :foreground, :background and :palette (16 colours, the accent fifth)."
  (let ((palette (or palette zydra-layer-palette))
        (variant (or variant zydra-layer-variant)))
    (if (eq palette 'zydra)
        (if (eq variant 'light) zydra-layer--zydra-light zydra-layer--zydra-dark)
      (let* ((own (zydra-layer--own))
             (name (zydra-layer--accent-name own))
             (alist (if (eq variant 'light) zydra-layer--doom-one-light own))
             (accent (zydra-layer--normal (if (eq variant 'light) (alist-get name alist) (alist-get 'accent own)))))
        (list :foreground (zydra-layer--normal (alist-get 'fg alist))
              :background (zydra-layer--normal (alist-get 'bg alist))
              :palette (zydra-layer--sixteen alist accent))))))

(defun zydra-layer-roles (&optional colors)
  "The look's colours from COLORS (default `zydra-layer-colors'), as a plist."
  (let* ((colors (or colors (zydra-layer-colors)))
         (fg (plist-get colors :foreground))
         (canvas (plist-get colors :background))
         (palette (plist-get colors :palette))
         (dark (zydra-layer-dark-p canvas))
         ;; The bar's glass over the canvas (the desktop's `panel_base').
         (base (zydra-layer-mix canvas (if dark "#ffffff" "#000000") (* (/ 32 255.0) (/ 224 255.0))))
         (accent (aref palette 4))
         (accent-text (zydra-layer-text-on canvas accent))
         (segment (zydra-layer-mix base accent (/ 56 255.0))))
    (list :fg fg :canvas canvas :dark dark :base base
          :muted (zydra-layer-mix canvas fg (/ 150 255.0))
          :faint (zydra-layer-mix canvas fg 0.38)
          :label (zydra-layer-mix base fg (/ 200 255.0))
          :accent accent-text
          :accent-raw accent
          :segment segment
          :segment-text (zydra-layer-text-on segment accent)
          :cap (zydra-layer-mix base fg (if dark 0.16 0.12))
          :cap-text (zydra-layer-mix base fg (/ 235 255.0))
          :rule (zydra-layer-mix canvas (if dark "#ffffff" "#000000") (if dark 0.2 0.18))
          :surface (zydra-layer-mix canvas fg (if dark 0.07 0.05))
          :surface-strong (zydra-layer-mix canvas fg (if dark 0.12 0.09))
          :select (zydra-layer-mix canvas accent (if dark 0.24 0.16))
          :today (zydra-layer-mix canvas accent (if dark 0.09 0.07))
          :job (zydra-layer-mix canvas accent (if dark 0.22 0.15))
          :warning (zydra-layer-text-on canvas (aref palette 3))
          :danger (zydra-layer-text-on canvas zydra-layer--danger)
          :ok (zydra-layer-text-on canvas (zydra-layer-mix zydra-layer--green fg (/ 77 255.0)))
          :tags (vconcat (mapcar (lambda (index) (zydra-layer-text-on canvas (aref palette index)))
                                 '(4 5 6 2 3 1))))))

;;;; Faces

(defface zydra-layer-bar '((t :inherit header-line))
  "The header row's ground, the desktop's bar glass."
  :group 'zydra-layer)

(defface zydra-layer-segment '((t :inverse-video t :weight bold))
  "The buffer's icon and name, the bar's segment."
  :group 'zydra-layer)

(defface zydra-layer-segment-tip '((t :inherit default))
  "The segment's arrow."
  :group 'zydra-layer)

(defface zydra-layer-key '((t :inverse-video t))
  "A key in the header row, drawn as a keycap."
  :group 'zydra-layer)

(defface zydra-layer-key-edge '((t :inherit default))
  "A keycap's rounded ends."
  :group 'zydra-layer)

(defface zydra-layer-hint '((t :inherit header-line))
  "What a key does, after its keycap."
  :group 'zydra-layer)

(defface zydra-layer-muted '((t :inherit shadow))
  "Secondary text: dates, counts, column names."
  :group 'zydra-layer)

(defface zydra-layer-faint '((t :inherit shadow))
  "Text further back than `zydra-layer-muted': hour lines, empty days."
  :group 'zydra-layer)

(defface zydra-layer-accent '((t :inherit link :underline nil))
  "The palette's accent as text."
  :group 'zydra-layer)

(defface zydra-layer-title '((t :weight bold))
  "A title: a note's, a day's."
  :group 'zydra-layer)

(defface zydra-layer-rule '((t :inherit shadow))
  "Hairlines: dividers and separators."
  :group 'zydra-layer)

(defface zydra-layer-select '((t :inherit region :extend t))
  "The selected row."
  :group 'zydra-layer)

(defface zydra-layer-surface '((t :inherit default))
  "A chip's or card's ground."
  :group 'zydra-layer)

(defface zydra-layer-today '((t :inherit default))
  "Today's column in the week grid."
  :group 'zydra-layer)

(defface zydra-layer-now '((t :inherit link :underline nil :weight bold))
  "The week grid's now line, in the accent."
  :group 'zydra-layer)

(defface zydra-layer-repeat '((t :inherit default))
  "A repeating entry's chip in the week grid."
  :group 'zydra-layer)

(defface zydra-layer-ok '((t :inherit success))
  "Something done."
  :group 'zydra-layer)

(defface zydra-layer-bad '((t :inherit error))
  "A deadline, something failed."
  :group 'zydra-layer)

(defconst zydra-layer--faces
  '(zydra-layer-bar zydra-layer-segment zydra-layer-segment-tip zydra-layer-key zydra-layer-key-edge
    zydra-layer-hint zydra-layer-muted zydra-layer-faint zydra-layer-accent zydra-layer-title
    zydra-layer-rule zydra-layer-select zydra-layer-surface zydra-layer-today zydra-layer-now
    zydra-layer-repeat zydra-layer-ok zydra-layer-bad)
  "The layer's own faces.")

(defun zydra-layer--face (face &rest attributes)
  "Set FACE's ATTRIBUTES for every frame, new frames included."
  (apply #'set-face-attribute face nil attributes)
  (apply #'set-face-attribute face t attributes))

(defvar zydra-layer-change-hook nil
  "Run after the layer's colours changed (variant, palette, on or off).")

(defun zydra-layer-apply-faces ()
  "Give the layer's faces the current palette's colours."
  (let* ((r (zydra-layer-roles))
         (p (lambda (role) (plist-get r role))))
    (zydra-layer--face 'zydra-layer-bar :inherit nil :foreground (funcall p :fg) :background (funcall p :base)
                       :weight 'normal :box nil :underline nil :overline nil)
    (zydra-layer--face 'zydra-layer-segment :inherit nil :inverse-video nil :foreground (funcall p :segment-text)
                       :background (funcall p :segment) :weight 'bold)
    (zydra-layer--face 'zydra-layer-segment-tip :inherit nil :foreground (funcall p :segment)
                       :background (funcall p :base))
    (zydra-layer--face 'zydra-layer-key :inherit nil :inverse-video nil :foreground (funcall p :cap-text)
                       :background (funcall p :cap) :weight 'normal)
    (zydra-layer--face 'zydra-layer-key-edge :inherit nil :foreground (funcall p :cap) :background (funcall p :base))
    (zydra-layer--face 'zydra-layer-hint :inherit nil :foreground (funcall p :label) :background (funcall p :base))
    (zydra-layer--face 'zydra-layer-muted :inherit nil :foreground (funcall p :muted) :weight 'normal)
    (zydra-layer--face 'zydra-layer-faint :inherit nil :foreground (funcall p :faint) :weight 'normal)
    (zydra-layer--face 'zydra-layer-accent :inherit nil :foreground (funcall p :accent) :underline nil)
    (zydra-layer--face 'zydra-layer-title :inherit nil :foreground (funcall p :fg) :weight 'bold)
    (zydra-layer--face 'zydra-layer-rule :inherit nil :foreground (funcall p :rule) :weight 'normal)
    (zydra-layer--face 'zydra-layer-select :inherit nil :background (funcall p :select) :extend t)
    (zydra-layer--face 'zydra-layer-surface :inherit nil :background (funcall p :surface) :extend t)
    (zydra-layer--face 'zydra-layer-today :inherit nil :background (funcall p :today))
    (zydra-layer--face 'zydra-layer-now :inherit nil :foreground (funcall p :accent) :underline nil :weight 'bold)
    (zydra-layer--face 'zydra-layer-repeat :inherit nil :foreground (funcall p :fg) :background (funcall p :job))
    (zydra-layer--face 'zydra-layer-ok :inherit nil :foreground (funcall p :ok))
    (zydra-layer--face 'zydra-layer-bad :inherit nil :foreground (funcall p :danger))))

(defun zydra-layer-reset-faces ()
  "Give the layer's faces back their plain definitions."
  (dolist (face zydra-layer--faces)
    (face-spec-set face (get face 'face-defface-spec) 'reset)))

;;;; What the views and the header row share

(defconst zydra-layer-icons
  '((notes . "\U000F082E") (note . "\U000F0219") (journal . "\U000F00ED")
    (calendar . "\U000F00ED") (agenda . "\U000F00ED") (folder . "\U000F024B")
    (org . "\U000F0219") (ledger . "\U000F0219") (repeat . "\U000F0456"))
  "Symbols Nerd Font icons: notebook, document, calendar, agenda, folder,
ledger and repeat.")

(defun zydra-layer-icon (name)
  "The icon called NAME."
  (alist-get name zydra-layer-icons))

(defvar zydra-layer--now nil
  "The time the views take as now, or nil for the clock's (tests set it).")

(defun zydra-layer-now ()
  "Now, as the views see it."
  (or zydra-layer--now (current-time)))

(defun zydra-layer-when (time)
  "TIME said briefly: Today 08:15, Yesterday, Tomorrow, Sat 19 Dec,
19 Dec, 19 Dec 2025."
  (let* ((system-time-locale "C")
         (now (zydra-layer-now))
         (days (- (time-to-days now) (time-to-days time))))
    (cond ((= days 0) (format-time-string "Today %H:%M" time))
          ((= days 1) "Yesterday")
          ((= days -1) "Tomorrow")
          ((< -7 days 7) (format-time-string "%a %-d %b" time))
          ((equal (format-time-string "%Y" time) (format-time-string "%Y" now))
           (format-time-string "%-d %b" time))
          (t (format-time-string "%-d %b %Y" time)))))

(defun zydra-layer-width ()
  "The columns this buffer's window has, else the selected window's."
  (window-total-width (or (get-buffer-window (current-buffer) t) (selected-window))))

(defun zydra-layer-fit (text width &optional right)
  "TEXT cut or padded to WIDTH columns (an ellipsis where it's cut),
on the right of the space when RIGHT."
  (let ((cut (truncate-string-to-width text width nil nil "…")))
    (if right
        (concat (make-string (max 0 (- width (string-width cut))) ?\s) cut)
      (truncate-string-to-width cut width nil ?\s))))

(defun zydra-layer-keycap (key)
  "KEY as a keycap: a rounded chip one column wider than KEY on each side."
  (concat (propertize "\ue0b6" 'face 'zydra-layer-key-edge)
          (propertize key 'face 'zydra-layer-key)
          (propertize "\ue0b4" 'face 'zydra-layer-key-edge)))

(defun zydra-layer-header (icon name keys &optional right width)
  "A header row: ICON and NAME in the bar's segment, then KEYS, each
\(KEY WHAT), as keycaps with their words, then RIGHT at the right edge.
When WIDTH (default the selected window's) is too narrow, RIGHT goes
first, then keys from the right, keeping the last."
  (let* ((width (or width (window-total-width)))
         (segment (concat (propertize (concat " " (if icon (concat icon " ") "") name " ")
                                      'face 'zydra-layer-segment)
                          (propertize "\ue0b0" 'face 'zydra-layer-segment-tip)))
         (hint (lambda (key)
                 (concat (propertize "  " 'face 'zydra-layer-bar)
                         (zydra-layer-keycap (car key))
                         (propertize (concat " " (cadr key)) 'face 'zydra-layer-hint))))
         (fits (lambda (keys right)
                 (<= (+ (string-width segment) (string-width (mapconcat hint keys ""))
                        (if right (+ 3 (string-width right)) 0))
                     width))))
    (unless (funcall fits keys right) (setq right nil))
    (while (and (cdr keys) (not (funcall fits keys right)))
      (setq keys (append (butlast keys 2) (last keys))))
    (let ((left (concat segment (mapconcat hint keys ""))))
      (if (or (null right) (string-empty-p right))
          left
        (concat left
                (propertize " " 'face 'zydra-layer-bar
                            'display `(space :align-to (- right ,(1+ (string-width right)))))
                (propertize right 'face '(:inherit (zydra-layer-muted zydra-layer-bar)))
                (propertize " " 'face 'zydra-layer-bar))))))

(defun zydra-layer-key-for (command &optional keymap)
  "The shortest key that runs COMMAND here (or in KEYMAP), as text, or nil."
  (when-let* ((keys (where-is-internal command (and keymap (list keymap))))
              (key (car (sort (mapcar #'key-description keys)
                              (lambda (a b) (< (length a) (length b)))))))
    (unless (string-match-p "\\`<\\(?:menu-bar\\|tool-bar\\|remap\\)>" key) key)))

(defvar-local zydra-layer--bar-cookie nil
  "The face remap that puts this buffer's header row on the bar.")

(defun zydra-layer-bar ()
  "Draw this buffer's header row on the bar's ground."
  (unless zydra-layer--bar-cookie
    (setq zydra-layer--bar-cookie (face-remap-add-relative 'header-line 'zydra-layer-bar))))

(defun zydra-layer-unbar ()
  "Undo `zydra-layer-bar' in this buffer."
  (when zydra-layer--bar-cookie
    (face-remap-remove-relative zydra-layer--bar-cookie)
    (setq zydra-layer--bar-cookie nil)))

(defvar-local zydra-layer-no-cursor nil
  "Non-nil in a view whose selection is its highlight, not the cursor.")

(defun zydra-layer-cursors (&optional frame)
  "Hide the cursor in FRAME's terminal windows that show a view with
`zydra-layer-no-cursor', show it in the others.  (Graphical frames use
the buffer's `cursor-type'.)"
  (let ((frame (or frame (selected-frame))))
    (when (and (frame-live-p frame) (not (display-graphic-p frame)))
      (dolist (window (window-list frame 'never))
        (internal-show-cursor window (not (buffer-local-value 'zydra-layer-no-cursor (window-buffer window))))))))

(defun zydra-layer-view-buffer (header)
  "Make this buffer one of the layer's views: HEADER (a header row the
view draws again when it refreshes), no cursor, the bar's ground."
  (setq-local header-line-format header
              truncate-lines t
              cursor-type nil
              cursor-in-non-selected-windows nil
              zydra-layer-no-cursor t)
  (zydra-layer-bar))

;;;; The mode

(declare-function zydra-layer-theme-enable "zydra-layer-theme")
(declare-function zydra-layer-theme-disable "zydra-layer-theme")
(declare-function zydra-layer-header-mode "zydra-layer-header")
(declare-function zydra-layer-week-setup "zydra-layer-week")
(declare-function zydra-layer-week-teardown "zydra-layer-week")
(defvar zydra-layer-header-mode)

(defun zydra-layer--parts-on ()
  "Turn on the parts in `zydra-layer-parts'."
  (zydra-layer-apply-faces)
  (when (memq 'theme zydra-layer-parts)
    (require 'zydra-layer-theme)
    (zydra-layer-theme-enable))
  (when (memq 'header zydra-layer-parts)
    (require 'zydra-layer-header)
    (zydra-layer-header-mode 1))
  (when (memq 'agenda zydra-layer-parts)
    (require 'zydra-layer-week)
    (zydra-layer-week-setup))
  (when (memq 'notes zydra-layer-parts)
    (require 'zydra-layer-notes))
  (add-hook 'window-buffer-change-functions #'zydra-layer-cursors)
  (add-hook 'window-selection-change-functions #'zydra-layer-cursors))

(defun zydra-layer--parts-off ()
  "Turn every part off, whatever `zydra-layer-parts' says now."
  (when (featurep 'zydra-layer-theme) (zydra-layer-theme-disable))
  (when (bound-and-true-p zydra-layer-header-mode) (zydra-layer-header-mode -1))
  (when (featurep 'zydra-layer-week) (zydra-layer-week-teardown))
  (remove-hook 'window-buffer-change-functions #'zydra-layer-cursors)
  (remove-hook 'window-selection-change-functions #'zydra-layer-cursors)
  (zydra-layer-reset-faces))

;;;###autoload
(define-minor-mode zydra-layer-mode
  "Zydra's look: the parts in `zydra-layer-parts'.
Off puts back the themes and header rows the layer replaced."
  :global t
  :group 'zydra-layer
  (if zydra-layer-mode
      (zydra-layer--parts-on)
    (zydra-layer--parts-off))
  (run-hooks 'zydra-layer-change-hook))

(defun zydra-layer-refresh ()
  "Apply the current settings again (after changing the palette, the
variant or the parts)."
  (interactive)
  (when zydra-layer-mode
    (zydra-layer--parts-off)
    (zydra-layer--parts-on)
    (run-hooks 'zydra-layer-change-hook)))

;;;###autoload
(defun zydra-layer-toggle-variant ()
  "Switch between Dark and Light."
  (interactive)
  (setq zydra-layer-variant (if (eq zydra-layer-variant 'light) 'dark 'light))
  (zydra-layer-refresh)
  (message "Zydra look: %s" zydra-layer-variant))

;;;###autoload
(defun zydra-layer-toggle-palette ()
  "Switch between your own palette and Zydra's."
  (interactive)
  (setq zydra-layer-palette (if (eq zydra-layer-palette 'zydra) 'own 'zydra))
  (zydra-layer-refresh)
  (message "Zydra look: %s palette" zydra-layer-palette))

;;;###autoload
(defun zydra-layer-toggle-part (part)
  "Turn PART (theme, header, agenda or notes) on or off."
  (interactive (list (intern (completing-read "Part: " '("theme" "header" "agenda" "notes") nil t))))
  (setq zydra-layer-parts (if (memq part zydra-layer-parts)
                              (remq part zydra-layer-parts)
                            (append zydra-layer-parts (list part))))
  (zydra-layer-refresh)
  (message "Zydra look: %s" (mapconcat #'symbol-name zydra-layer-parts " ")))

(provide 'zydra-layer)
;;; zydra-layer.el ends here
