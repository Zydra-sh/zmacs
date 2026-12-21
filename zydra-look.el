;;; zydra-look.el --- The views' colours and header row, from the desktop's theme  -*- lexical-binding: t; -*-

;; Zydra's terminals answer colour queries with the desktop's colours: the
;; local desktop with its terminal's (or its [theme]), the cloud desktop
;; with the client's.  Every new terminal frame asks for them (OSC 10, 11
;; and 4 for the 16 ANSI colours), and the answers become
;; `zydra-look-colors'.  The faces here are derived from those colours the
;; way the desktop derives its bar's: the bar's glass over the canvas, the
;; accent's tint for the view's segment, keycaps in the ink.  With no
;; answer (a terminal that doesn't say) the faces use the terminal's named
;; ANSI colours instead.
;;
;; The daemon runs with COLORTERM=truecolor (bin/zydra-emacs-daemon), so
;; the colours reach the terminal as they are.  The last answer is kept in
;; `zydra-look-file' for drawings made with no frame open (Brain).
;;
;; `zydra-look-header' draws a view's header row: a powerline segment with
;; the view's icon and name, then its keys as keycaps, then text on the
;; right, like the desktop's bar.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'color)
(require 'org)

(defgroup zydra-look nil
  "Zydra's colours in Emacs."
  :group 'zydra)

;;;; Colours

(defvar zydra-look-colors nil
  "The desktop's colours as the terminal reported them, or nil.
A plist: :foreground and :background (\"#rrggbb\") and :palette, a
vector of the 16 ANSI colours.")

(defvar zydra-look-change-hook nil
  "Run after `zydra-look-colors' changed and the faces followed.")

(defvar zydra-look-file
  (expand-file-name "zydra/emacs-colors.eld"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Where the last reported colours are kept.")

(defconst zydra-look-dark
  '(:foreground "#e1e5ef" :background "#161a24"
    :palette ["#161a24" "#da484b" "#78c882" "#d6ac5c" "#7aa2eb" "#9a6dcd" "#319dab" "#e1e5ef"
              "#2d3342" "#da484b" "#78c882" "#d6ac5c" "#7aa2eb" "#9a6dcd" "#319dab" "#ffffff"])
  "The desktop's dark look, for drawings when no terminal ever answered.")

(defconst zydra-look--danger "#c8625c"
  "The desktop's muted red of failures (a literal there too).")

(defconst zydra-look--green "#78c882"
  "The desktop's soft green (its ping), nudged towards the text.")

(defun zydra-look--rgb (hex)
  "HEX (\"#rrggbb\") as a list of three bytes."
  (list (string-to-number (substring hex 1 3) 16)
        (string-to-number (substring hex 3 5) 16)
        (string-to-number (substring hex 5 7) 16)))

(defun zydra-look--hex (rgb)
  "RGB (three bytes) as \"#rrggbb\"."
  (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (max 0 (min 255 (round c)))) rgb)))

(defun zydra-look-mix (base top amount)
  "AMOUNT (0 to 1) of TOP over BASE, both \"#rrggbb\"."
  (zydra-look--hex (seq-mapn (lambda (b c) (+ b (* (- c b) amount)))
                             (zydra-look--rgb base) (zydra-look--rgb top))))

(defun zydra-look--luminance (hex)
  "HEX's WCAG relative luminance."
  (pcase-let ((`(,r ,g ,b)
               (mapcar (lambda (c)
                         (let ((c (/ c 255.0)))
                           (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4))))
                       (zydra-look--rgb hex))))
    (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))

(defun zydra-look-contrast (a b)
  "The WCAG contrast ratio of A and B."
  (let ((a (zydra-look--luminance a)) (b (zydra-look--luminance b)))
    (/ (+ (max a b) 0.05) (+ (min a b) 0.05))))

(defun zydra-look-text-on (fill text)
  "TEXT as it reads on FILL (4.5:1): itself, else mixed in tenths toward
black or white, whichever reads better there (the desktop's `text_on')."
  (let ((toward (if (>= (zydra-look-contrast "#ffffff" fill) (zydra-look-contrast "#000000" fill))
                    "#ffffff" "#000000")))
    (or (seq-find (lambda (colour) (>= (zydra-look-contrast colour fill) 4.5))
                  (mapcar (lambda (step) (zydra-look-mix text toward (/ step 10.0))) (number-sequence 0 10)))
        toward)))

(defun zydra-look-dark-p (hex)
  "Non-nil if HEX is a dark colour, as the desktop decides it."
  (pcase-let ((`(,r ,g ,b) (zydra-look--rgb hex)))
    (< (+ (* 54 r) (* 183 g) (* 19 b)) (* 128 256))))

(defun zydra-look-roles (&optional colors)
  "The views' colours from COLORS (default `zydra-look-colors'), as a plist.
Nil when no colours are known."
  (when-let* ((colors (or colors zydra-look-colors))
              (fg (plist-get colors :foreground))
              (canvas (plist-get colors :background))
              (palette (plist-get colors :palette)))
    (let* ((dark (zydra-look-dark-p canvas))
           ;; The bar's glass over the canvas (`panel_base').
           (base (zydra-look-mix canvas (if dark "#ffffff" "#000000") (* (/ 32 255.0) (/ 224 255.0))))
           (accent (aref palette 4))
           (accent-text (zydra-look-text-on canvas accent))
           (segment (zydra-look-mix base accent (/ 56 255.0))))
      (list :fg fg :canvas canvas :dark dark :base base
            :muted (zydra-look-mix canvas fg (/ 150 255.0))
            :faint (zydra-look-mix canvas fg 0.38)
            :label (zydra-look-mix base fg (/ 200 255.0))
            :accent accent-text
            :accent-on-base (zydra-look-text-on base accent)
            :segment segment
            :segment-text (zydra-look-text-on segment accent)
            :cap (zydra-look-mix base fg (if dark 0.16 0.12))
            :cap-text (zydra-look-mix base fg (/ 235 255.0))
            :rule (zydra-look-mix canvas (if dark "#ffffff" "#000000") (if dark 0.2 0.18))
            :surface (zydra-look-mix canvas fg (if dark 0.07 0.05))
            :surface-strong (zydra-look-mix canvas fg (if dark 0.12 0.09))
            :select (zydra-look-mix canvas accent (if dark 0.24 0.16))
            :today (zydra-look-mix canvas accent (if dark 0.09 0.07))
            :job (zydra-look-mix canvas accent (if dark 0.22 0.15))
            :warning (zydra-look-text-on canvas (aref palette 3))
            :danger (zydra-look-text-on canvas zydra-look--danger)
            :ok (zydra-look-text-on canvas (zydra-look-mix zydra-look--green fg (/ 77 255.0)))
            :tags (vconcat (mapcar (lambda (index) (zydra-look-text-on canvas (aref palette index)))
                                   '(4 5 6 2 3 1)))))))

(defun zydra-look-role (role &optional fallback)
  "ROLE's colour from `zydra-look-roles', else FALLBACK."
  (or (plist-get (zydra-look-roles) role) fallback))

;;;; Faces

(defface zydra-bar '((t :inherit default))
  "The header row's ground, the desktop's bar glass."
  :group 'zydra-look)

(defface zydra-segment '((t :foreground "black" :background "blue" :weight bold))
  "The view's icon and name, the bar's workspace segment."
  :group 'zydra-look)

(defface zydra-segment-tip '((t :foreground "blue"))
  "The segment's arrow."
  :group 'zydra-look)

(defface zydra-key '((t :foreground "black" :background "white"))
  "A key in the header row, drawn as a keycap."
  :group 'zydra-look)

(defface zydra-key-edge '((t :foreground "white"))
  "A keycap's rounded ends."
  :group 'zydra-look)

(defface zydra-hint '((t :inherit default))
  "What a key does, after its keycap."
  :group 'zydra-look)

(defface zydra-muted '((t :weight light))
  "Secondary text: dates, counts, column names."
  :group 'zydra-look)

(defface zydra-faint '((t :weight light))
  "Text further back than `zydra-muted': hour lines, empty days."
  :group 'zydra-look)

(defface zydra-accent '((t :foreground "blue"))
  "The theme's accent as text."
  :group 'zydra-look)

(defface zydra-title '((t :weight bold))
  "A title: a note's, a card's, a day's."
  :group 'zydra-look)

(defface zydra-rule '((t :weight light))
  "Hairlines: dividers and the column names' line."
  :group 'zydra-look)

(defface zydra-select '((t :inverse-video t))
  "The selected row."
  :group 'zydra-look)

(defface zydra-surface '((t :inherit default))
  "A card's or chip's ground."
  :group 'zydra-look)

(defface zydra-today '((t :inherit default))
  "Today's column in the Calendar."
  :group 'zydra-look)

(defface zydra-now '((t :foreground "blue" :weight bold))
  "The Calendar's now line, in the accent."
  :group 'zydra-look)

(defface zydra-job '((t :foreground "blue"))
  "An agent job's chip in the Calendar."
  :group 'zydra-look)

(defface zydra-ok '((t :foreground "green"))
  "A run that ended well."
  :group 'zydra-look)

(defface zydra-bad '((t :foreground "red"))
  "A run that failed, a deadline."
  :group 'zydra-look)

(defface zydra-warn '((t :foreground "yellow"))
  "Something due soon."
  :group 'zydra-look)

(defun zydra-look--face (face &rest attributes)
  "Set FACE's ATTRIBUTES for every frame, defaults included."
  (apply #'set-face-attribute face nil attributes)
  (apply #'set-face-attribute face t attributes))

(defun zydra-look-apply ()
  "Give the views' faces the current colours, or the ANSI fallbacks."
  (let ((r (zydra-look-roles)))
    (if (not r)
        (dolist (spec '(zydra-bar zydra-segment zydra-segment-tip zydra-key zydra-key-edge
                                  zydra-hint zydra-muted zydra-faint zydra-accent zydra-title zydra-rule
                                  zydra-select zydra-surface zydra-today zydra-now zydra-job
                                  zydra-ok zydra-bad zydra-warn))
          (face-spec-set spec (get spec 'face-defface-spec) 'reset))
      (let ((p (lambda (role) (plist-get r role))))
        (zydra-look--face 'zydra-bar :foreground (funcall p :fg) :background (funcall p :base))
        (zydra-look--face 'zydra-segment :foreground (funcall p :segment-text)
                          :background (funcall p :segment) :weight 'bold)
        (zydra-look--face 'zydra-segment-tip :foreground (funcall p :segment) :background (funcall p :base))
        (zydra-look--face 'zydra-key :foreground (funcall p :cap-text) :background (funcall p :cap))
        (zydra-look--face 'zydra-key-edge :foreground (funcall p :cap) :background (funcall p :base))
        (zydra-look--face 'zydra-hint :foreground (funcall p :label) :background (funcall p :base))
        (zydra-look--face 'zydra-muted :foreground (funcall p :muted) :weight 'normal)
        (zydra-look--face 'zydra-faint :foreground (funcall p :faint) :weight 'normal)
        (zydra-look--face 'zydra-accent :foreground (funcall p :accent))
        (zydra-look--face 'zydra-title :foreground (funcall p :fg) :weight 'bold)
        (zydra-look--face 'zydra-rule :foreground (funcall p :rule) :weight 'normal)
        (zydra-look--face 'zydra-select :background (funcall p :select) :inverse-video nil :extend t)
        (zydra-look--face 'zydra-surface :background (funcall p :surface) :extend t)
        (zydra-look--face 'zydra-today :background (funcall p :today))
        (zydra-look--face 'zydra-now :foreground (funcall p :accent) :weight 'bold)
        (zydra-look--face 'zydra-job :foreground (funcall p :fg) :background (funcall p :job))
        (zydra-look--face 'zydra-ok :foreground (funcall p :ok))
        (zydra-look--face 'zydra-bad :foreground (funcall p :danger))
        (zydra-look--face 'zydra-warn :foreground (funcall p :warning)))))
  (run-hooks 'zydra-look-change-hook))

;;;; Asking the terminal

(defconst zydra-look-queries
  (concat "\e]10;?\e\\" "\e]11;?\e\\"
          (mapconcat (lambda (index) (format "\e]4;%d;?\e\\" index)) (number-sequence 0 15) ""))
  "OSC queries for the foreground, the background and the 16 ANSI colours.")

(defvar zydra-look--answers nil
  "Colours answered since the last apply: (KEY . \"#rrggbb\"), KEY being
`foreground', `background' or an ANSI index.")

(defvar zydra-look--timer nil)

(defun zydra-look-parse-color (text)
  "An X colour spec (\"rgb:RRRR/GGGG/BBBB\", 1 to 4 digits each, or
\"#rrggbb\") as \"#rrggbb\", or nil."
  (cond ((string-match "\\`rgba?:\\([[:xdigit:]]\\{1,4\\}\\)/\\([[:xdigit:]]\\{1,4\\}\\)/\\([[:xdigit:]]\\{1,4\\}\\)" text)
         (zydra-look--hex
          (mapcar (lambda (n)
                    (let ((digits (match-string n text)))
                      (* 255.0 (/ (string-to-number digits 16) (1- (expt 16.0 (length digits)))))))
                  '(1 2 3))))
        ((string-match "\\`#\\([[:xdigit:]]\\{6\\}\\)\\'" text) (downcase text))))

(defun zydra-look-take-answer (text)
  "Note one OSC answer's TEXT (after ESC ], before its terminator)."
  (let ((key-and-colour
         (cond ((string-match "\\`1\\([01]\\);\\(.*\\)\\'" text)
                (cons (if (equal (match-string 1 text) "0") 'foreground 'background) (match-string 2 text)))
               ((string-match "\\`4;\\([0-9]+\\);\\(.*\\)\\'" text)
                (cons (string-to-number (match-string 1 text)) (match-string 2 text))))))
    (when-let* ((key (car key-and-colour))
                (colour (zydra-look-parse-color (cdr key-and-colour))))
      (when (or (symbolp key) (< key 16))
        (setf (alist-get key zydra-look--answers) colour)
        (when zydra-look--timer (cancel-timer zydra-look--timer))
        (setq zydra-look--timer (run-with-timer 0.05 nil #'zydra-look--settle))))))

(defun zydra-look--settle ()
  "Make the answers so far the colours, when they changed."
  (setq zydra-look--timer nil)
  (let* ((old (or zydra-look-colors zydra-look-dark))
         (palette (copy-sequence (plist-get old :palette)))
         (answers zydra-look--answers))
    (setq zydra-look--answers nil)
    (dotimes (index 16)
      (when-let* ((colour (alist-get index answers)))
        (aset palette index colour)))
    (let ((new (list :foreground (or (alist-get 'foreground answers) (plist-get old :foreground))
                     :background (or (alist-get 'background answers) (plist-get old :background))
                     :palette palette)))
      ;; Only a foreground and a background make a theme: a terminal that
      ;; answers the palette alone keeps the named colours.
      (when (and (or zydra-look-colors (and (alist-get 'foreground answers) (alist-get 'background answers)))
                 (not (equal new zydra-look-colors)))
        (setq zydra-look-colors new)
        (zydra-look-save)
        (zydra-look-apply)))))

(defun zydra-look--osc-reply (start)
  "Read the rest of an OSC answer that began with ESC ] START up to BEL or
ST, take it, and leave nothing in the input."
  (let ((chars (reverse (string-to-list start))) event)
    (while (and (setq event (read-event nil nil 0.5))
                (integerp event)
                (not (eq event ?\a))
                (not (and (eq event ?\\) (eq (car chars) ?\e))))
      (push event chars))
    (when (eq (car chars) ?\e) (pop chars))
    (zydra-look-take-answer (apply #'string (nreverse chars))))
  [])

(defun zydra-look-listen ()
  "Take this terminal's colour answers out of its input (only the
answers to our queries: other OSC answers keep their handlers)."
  (dolist (start '("4;" "10;" "11;"))
    (define-key input-decode-map (concat "\e]" start)
                (lambda (&optional _prompt) (zydra-look--osc-reply start)))))

(defun zydra-look-ask (&optional terminal)
  "Ask TERMINAL (default the selected frame's) for its colours."
  (send-string-to-terminal zydra-look-queries terminal))

(defun zydra-look-save ()
  "Keep `zydra-look-colors' in `zydra-look-file'."
  (ignore-errors
    (make-directory (file-name-directory zydra-look-file) t)
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region (prin1-to-string zydra-look-colors) nil zydra-look-file nil 'silent))))

(defun zydra-look-load ()
  "The colours kept in `zydra-look-file', or nil."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents zydra-look-file)
      (let ((colors (read (current-buffer))))
        (and (plistp colors)
             (stringp (zydra-look-parse-color (or (plist-get colors :foreground) "")))
             (stringp (zydra-look-parse-color (or (plist-get colors :background) "")))
             (vectorp (plist-get colors :palette))
             (= (length (plist-get colors :palette)) 16)
             (seq-every-p (lambda (c) (and (stringp c) (zydra-look-parse-color c))) (plist-get colors :palette))
             colors)))))

(defvar zydra-look--asked 0
  "When a focus change last asked for the colours.")

(defun zydra-look--focus-changed ()
  "Ask the focused terminal frame for its colours again (a theme switch
while the view is open), at most once in two seconds."
  (let ((frame (selected-frame)))
    (when (and (frame-live-p frame) (tty-type (frame-terminal frame))
               (eq (frame-focus-state frame) t)
               (> (- (float-time) zydra-look--asked) 2))
      (setq zydra-look--asked (float-time))
      (zydra-look-ask (frame-terminal frame)))))

(defun zydra-look-setup ()
  "Start from the kept colours and follow focus changes."
  (unless zydra-look-colors
    (setq zydra-look-colors (zydra-look-load)))
  (zydra-look-apply)
  (add-function :after after-focus-change-function #'zydra-look--focus-changed))

;;;; What the views share

;; Icons are Symbols Nerd Font's, which Kitty and the desktop's renderer carry.

(defconst zydra-look-icons
  '((notes . "\U000F082E") (note . "\U000F0219") (feed . "\U000F06A9")
    (calendar . "\U000F00ED") (inbox . "\U000F0687") (gone . "\U000F0219"))
  "The views' icons: notebook, document, robot, calendar, inbox.")

(defun zydra-look-icon (name)
  "The icon called NAME."
  (alist-get name zydra-look-icons))

(defvar-local zydra-title nil
  "The window title for this buffer, or nil for its name.")

(defvar-local zydra-views-back nil
  "Non-nil in a buffer a view opened in its own window: Esc goes back.")

(defvar-local zydra-look-no-cursor nil
  "Non-nil in a view whose selection is its highlight, not the cursor.")

(defun zydra-look-cursors (&optional frame)
  "Hide FRAME's terminal cursor (DECTCEM) while its selected window shows
a view with `zydra-look-no-cursor', and show it again after."
  (let* ((frame (or frame (selected-frame)))
         (hide (and (frame-live-p frame) (tty-type (frame-terminal frame))
                    (buffer-local-value 'zydra-look-no-cursor (window-buffer (frame-selected-window frame))))))
    (when (and (frame-live-p frame) (tty-type (frame-terminal frame))
               (not (eq hide (frame-parameter frame 'zydra-cursor-hidden))))
      (set-frame-parameter frame 'zydra-cursor-hidden hide)
      (send-string-to-terminal (if hide "\e[?25l" "\e[?25h") (frame-terminal frame)))))

(defun zydra-look-view-buffer (title header)
  "Make this buffer a view's: TITLE, HEADER (a header-line format), no
mode line, the bar's ground under the header."
  (setq-local zydra-title title
              mode-line-format nil
              header-line-format header
              truncate-lines t)
  (zydra-look-bar))

(defvar zydra-look--now nil
  "The time the views take as now, or nil for the clock's (tests set it).")

(defun zydra-look-now ()
  "Now, as the views see it."
  (or zydra-look--now (current-time)))

(defun zydra-look-when (time)
  "TIME said briefly: Today 08:15, Yesterday, Tomorrow, Sat 19 Dec,\n19 Dec, 19 Dec 2025."
  (let* ((system-time-locale "C")
         (now (zydra-look-now))
         (days (- (time-to-days now) (time-to-days time))))
    (cond ((= days 0) (format-time-string "Today %H:%M" time))
          ((= days 1) "Yesterday")
          ((= days -1) "Tomorrow")
          ((< -7 days 7) (format-time-string "%a %-d %b" time))
          ((equal (format-time-string "%Y" time) (format-time-string "%Y" now))
           (format-time-string "%-d %b" time))
          (t (format-time-string "%-d %b %Y" time)))))

(defun zydra-look-fit (text width &optional right)
  "TEXT cut or padded to WIDTH columns (an ellipsis where it's cut),
on the right of the space when RIGHT."
  (let ((cut (truncate-string-to-width text width nil nil "…")))
    (if right
        (concat (make-string (max 0 (- width (string-width cut))) ?\s) cut)
      (truncate-string-to-width cut width nil ?\s))))

(defun zydra-look-wrap (text width)
  "TEXT's words in lines of at most WIDTH columns (properties kept)."
  (let ((lines nil) (line ""))
    (dolist (word (split-string text "[ \t\n]+" t))
      (cond ((string-empty-p line) (setq line word))
            ((<= (+ (string-width line) 1 (string-width word)) width)
             ;; A space inside a link belongs to the link.
             (let ((link (get-text-property 0 'zydra-link word)))
               (setq line (concat line (if (and link (equal link (get-text-property (1- (length line)) 'zydra-link line)))
                                           (propertize " " 'face 'link 'zydra-link link)
                                         " ")
                                  word))))
            (t (push line lines) (setq line word))))
    (unless (string-empty-p line) (push line lines))
    (mapcar (lambda (line) (truncate-string-to-width line width nil nil "…")) (nreverse lines))))

(defun zydra-look-open-org (file pos)
  "Open FILE at POS in this window; Esc comes back."
  (find-file file)
  (widen)
  (goto-char pos)
  (when (derived-mode-p 'org-mode) (org-fold-show-context) (org-fold-show-entry))
  (setq-local zydra-views-back t))

;;;; The header row

(defun zydra-look-keycap (key)
  "KEY as a keycap: a rounded chip one column wider than KEY on each side."
  (concat (propertize "\ue0b6" 'face 'zydra-key-edge)
          (propertize key 'face 'zydra-key)
          (propertize "\ue0b4" 'face 'zydra-key-edge)))

(defun zydra-look-header (icon name keys &optional right)
  "A header row: ICON and NAME in the bar's segment, then KEYS, each
\(KEY WHAT), as keycaps with their words, then RIGHT at the right edge.
Every character has its face, the rest of the row is the bar.  When
the window is too narrow, RIGHT goes first, then the keys before the
last, from the right, as the desktop's bar drops its hints."
  (let* ((width (window-total-width))
         (segment (concat (propertize (concat " " icon " " name " ") 'face 'zydra-segment)
                          (propertize "\ue0b0" 'face 'zydra-segment-tip)))
         (hint (lambda (key)
                 (concat (propertize "  " 'face 'zydra-bar)
                         (zydra-look-keycap (car key))
                         (propertize (concat " " (cadr key)) 'face 'zydra-hint))))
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
              (propertize " " 'face 'zydra-bar
                          'display `(space :align-to (- right ,(1+ (string-width right)))))
              (propertize right 'face '(:inherit (zydra-muted zydra-bar)))
              (propertize " " 'face 'zydra-bar))))))

(defun zydra-look-bar ()
  "Draw this buffer's header row on the bar's ground."
  (face-remap-add-relative 'header-line 'zydra-bar))

(provide 'zydra-look)
;;; zydra-look.el ends here
