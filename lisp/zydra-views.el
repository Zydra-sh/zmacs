;;; zydra-views.el --- Zydra's Emacs views: Notes, Calendar, Inbox and Brain  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Each view is its own Zydra window running
;;
;;   emacsclient -s zydra -t -e '(zydra-view "notes")'
;;
;; with "notes" (the notes, newest first, with a reading pane when the
;; window is wide), "calendar" (the week as days in columns, see
;; zydra-calendar.el; j there writes a new agent job, see zydra-jobs.el) or
;; "inbox" (~/notes/inbox.org as cards, one per entry).  A view shows a
;; header row in the desktop bar's style (zydra-look.el: its icon and name
;; in a powerline segment, its keys as keycaps) and sets the terminal's
;; title to its name, which Zydra shows as the window's title.  Notes are
;; shown by their titles: a Denote file name never shows.
;;
;; Enter on a note in Notes asks the desktop for a window of the note's
;; own, "note:ID" (the socket in $ZYDRA_DESKTOP_SOCKET, which lets the
;; daemon open that and nothing else).  Without the desktop, or when it
;; says no, the note opens in the Notes window as before.
;;
;; Brain is a picture, not a buffer: (zydra-brain-export "/abs/path.svg")
;; draws the notes and their denote: links with Graphviz, in the desktop
;; theme's colours, and returns the path, for Zydra's image window.
;;
;; This file stays loadable on its own: with ~/.config/zydra/emacs/own-config
;; the shipped config (zydra-init) is skipped, and the views still work.

;;; Code:

(defvar zydra-views-desktop-socket (getenv "ZYDRA_DESKTOP_SOCKET")
  "The desktop's socket for the daemon (Zydra's OS API), or nil.")

(require 'seq)
(require 'subr-x)
(require 'hl-line)
(require 'filenotify)
(require 'org)
(require 'denote)
(require 'zydra-notes)
(require 'zydra-jobs)
(require 'zydra-look)
(require 'zydra-calendar)

(defcustom zydra-brain-dot "@dot@"
  "Graphviz's dot program, which draws the Brain view."
  :type 'file
  :group 'zydra)

;;;; Headers and titles

(defun zydra-views-header (name &rest keys)
  "A header row for buffer NAME: its name in the segment, then KEYS, each
\(KEY WHAT), as keycaps and words."
  (zydra-look-header (zydra-look-icon 'note) name keys))

(defun zydra-views--title (buffer)
  "The window title for BUFFER."
  (with-current-buffer buffer
    (or zydra-title (buffer-name))))

(defun zydra-views-update-title (&optional frame)
  "Set FRAME's terminal title (OSC 2) to its selected buffer's title.
While the minibuffer is active that is the window it was called from.
Only for frames on a terminal, and only when the title changed."
  (let* ((frame (or frame (selected-frame)))
         (title (zydra-views--title (window-buffer (zydra-context--window frame)))))
    (when (and (frame-live-p frame) (tty-type (frame-terminal frame))
               (not (equal title (frame-parameter frame 'zydra-title))))
      (set-frame-parameter frame 'zydra-title title)
      (send-string-to-terminal
       (concat "\e]2;" (replace-regexp-in-string "[[:cntrl:]]" "" title) "\a")
       (frame-terminal frame)))))

;;;; Notes

(defcustom zydra-notes-pane-width 120
  "The narrowest Notes window that gets a reading pane beside the list."
  :type 'natnum
  :group 'zydra)

(defconst zydra-notes-buffer "*Notes*"
  "The Notes view's list buffer.")

(defconst zydra-notes-preview-buffer " *Note preview*"
  "The reading pane's buffer.")

(defvar-keymap zydra-notes-mode-map
  :parent special-mode-map
  "RET" #'zydra-notes-open-at-point
  "<down>" #'zydra-notes-next
  "<up>" #'zydra-notes-previous
  "n" #'zydra-notes-next
  "p" #'zydra-notes-previous
  "g" #'zydra-notes-refresh)

(define-derived-mode zydra-notes-mode special-mode "Notes"
  "The notes, newest first.  Enter opens the note on its line."
  (zydra-look-view-buffer "Notes" nil)
  (setq-local hl-line-face 'zydra-select
              zydra-look-no-cursor t)
  (hl-line-mode 1)
  (add-hook 'post-command-hook #'zydra-notes--follow nil t))

(defvar-local zydra-notes--count 0
  "How many notes the list shows.")

(defun zydra-notes--header ()
  "The Notes list's header row."
  (zydra-look-header (zydra-look-icon 'notes) "Notes"
                     '(("Enter" "open") ("Ctrl+N" "new") ("Ctrl+O" "find") ("Ctrl+W" "close"))
                     (format "%d %s" zydra-notes--count (if (= zydra-notes--count 1) "note" "notes"))
                     (zydra-look-width)))

(defun zydra-notes--tags-text (tags)
  "TAGS as #words, each in its colour."
  (mapconcat (lambda (tag) (propertize (concat "#" tag) 'face 'zydra-accent)) tags " "))

(defun zydra-notes--columns (width)
  "The list's column widths for a WIDTH-column window: (TITLE TAGS DATE)."
  (let* ((date 12)
         (tags (cond ((>= width 90) 22) ((>= width 60) 14) (t 0)))
         (title (max 10 (- width 2 2 2 (if (> tags 0) (+ tags 2) 0) date 1))))
    (list title tags date)))

(defun zydra-notes--row (note columns)
  "NOTE's line in the list, laid out in COLUMNS."
  (pcase-let* ((`(,title-width ,tags-width ,date-width) columns)
               (id (plist-get note :id))
               (tags (plist-get note :tags))
               (feed (member "feed" tags)))
    (propertize
     (concat "  "
             (propertize (zydra-look-icon (if feed 'feed 'note)) 'face 'zydra-muted)
             " "
             (zydra-look-fit (plist-get note :title) title-width)
             (if (> tags-width 0)
                 (concat "  " (zydra-look-fit (zydra-notes--tags-text (remove "feed" tags)) tags-width))
               "")
             "  "
             (propertize (zydra-look-fit (zydra-look-when (zydra-notes-id-time id)) date-width t)
                         'face 'zydra-muted)
             " ")
     'zydra-note id)))

(defun zydra-notes--names (columns)
  "The column names' line for COLUMNS."
  (pcase-let ((`(,title-width ,tags-width ,date-width) columns))
    (propertize (concat "    " (zydra-look-fit "Title" title-width)
                        (if (> tags-width 0) (concat "  " (zydra-look-fit "Tags" tags-width)) "")
                        "  " (zydra-look-fit "Date" date-width t) " ")
                'face 'zydra-muted)))

(defun zydra-notes--width ()
  "The columns the list is drawn for: its window's, else 80."
  (let ((window (get-buffer-window (current-buffer) t)))
    (if window (window-max-chars-per-line window) 80)))

(defun zydra-notes-at-point ()
  "The identifier of the note on this line, or nil."
  (get-text-property (line-beginning-position) 'zydra-note))

(defun zydra-notes-refresh ()
  "List the notes again, keeping the note at point."
  (interactive)
  (let* ((id (zydra-notes-at-point))
         (line (line-number-at-pos))
         (notes (zydra-notes-all))
         (columns (zydra-notes--columns (zydra-notes--width)))
         (inhibit-read-only t))
    (setq zydra-notes--count (length notes)
          header-line-format (zydra-notes--header))
    (erase-buffer)
    (insert (zydra-notes--names columns) "\n")
    (dolist (note notes)
      (insert (zydra-notes--row note columns) "\n"))
    (unless notes
      (insert "\n    " (propertize "No notes yet.  " 'face 'zydra-muted)
              (zydra-look-keycap "Ctrl+N") (propertize " makes one." 'face 'zydra-muted) "\n"))
    (goto-char (point-min))
    (if-let* ((at (and id (text-property-any (point-min) (point-max) 'zydra-note id))))
        (goto-char at)
      (forward-line (max 1 (1- line))))
    (unless (zydra-notes-at-point)
      (goto-char (point-min))
      (forward-line 1))
    (zydra-notes--follow t)))

(defun zydra-notes-next ()
  "The next note."
  (interactive)
  (forward-line 1)
  (unless (zydra-notes-at-point) (forward-line -1)))

(defun zydra-notes-previous ()
  "The previous note."
  (interactive)
  (forward-line -1)
  (unless (zydra-notes-at-point) (forward-line 1)))

(defun zydra-notes-view ()
  "Show the Notes list in the selected window."
  (let ((buffer (get-buffer-create zydra-notes-buffer)))
    (switch-to-buffer buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'zydra-notes-mode)
        (zydra-notes-mode))
      (zydra-notes-refresh))))

;;;;; The reading pane

(defvar-local zydra-notes--shown nil
  "The note the reading pane shows.")

(defun zydra-notes--pane (&optional list-window)
  "The reading pane beside LIST-WINDOW (default the list's), or nil."
  (when-let* ((list-window (or list-window (get-buffer-window zydra-notes-buffer))))
    (seq-find (lambda (window) (window-parameter window 'zydra-pane))
              (window-list (window-frame list-window) 'never))))

(defvar zydra-notes--laying-out nil)

(defun zydra-notes-layout (&optional frame)
  "Give the Notes list on FRAME a reading pane when the frame is wide
enough, and take it away when it isn't (or the list is gone)."
  (unless zydra-notes--laying-out
    (let ((zydra-notes--laying-out t)
          (frame (or frame (selected-frame))))
      (when (frame-live-p frame)
        (let* ((list-window (get-buffer-window zydra-notes-buffer frame))
               (pane (seq-find (lambda (window) (window-parameter window 'zydra-pane))
                               (window-list frame 'never)))
               (width (window-total-width (frame-root-window frame))))
          (cond ((and pane (or (not list-window) (< width zydra-notes-pane-width)))
                 (delete-window pane))
                ((and list-window (not pane) (>= width zydra-notes-pane-width)
                      (eq (frame-root-window frame) list-window))
                 (let ((pane (split-window list-window (- (max 44 (round (* width 0.42)))) 'right)))
                   (set-window-parameter pane 'zydra-pane t)
                   (set-window-parameter pane 'no-other-window t)
                   (set-window-buffer pane (zydra-notes--preview-buffer))
                   (set-window-dedicated-p pane t)
                   (with-current-buffer zydra-notes-buffer
                     (setq zydra-notes--shown nil)
                     (zydra-notes-refresh))))))))))

(defun zydra-notes--preview-buffer ()
  "The reading pane's buffer, made when missing."
  (or (get-buffer zydra-notes-preview-buffer)
      (with-current-buffer (get-buffer-create zydra-notes-preview-buffer)
        (let ((org-inhibit-startup t))
          (delay-mode-hooks (org-mode)))
        (setq buffer-read-only t)
        (zydra-look-view-buffer "Notes" (propertize " " 'face 'zydra-bar))
        (setq-local zydra-look-no-cursor t
                    line-prefix "  "
                    wrap-prefix "  "
                    truncate-lines nil)
        (visual-line-mode 1)
        (current-buffer))))

(defun zydra-notes--follow (&optional force)
  "Show the note at point in the reading pane, when it changed or FORCE."
  (let ((id (zydra-notes-at-point)))
    (when (and (or force (not (equal id zydra-notes--shown)))
               (zydra-notes--pane (get-buffer-window (current-buffer))))
      (setq zydra-notes--shown id)
      (zydra-notes--preview id))))

(defun zydra-notes--front-matter-end (text)
  "Where TEXT's Denote front matter ends (after the blank line after it)."
  (if (string-match "\\`\\(?:#\\+[a-z_]+:.*\n\\)+\n?" text) (match-end 0) 0))

(defun zydra-notes--drawer (text)
  "TEXT's first property drawer as an alist of (KEY . VALUE)."
  (when (string-match "^:PROPERTIES:\n\\(\\(?:.*\n\\)*?\\):END:" text)
    (let ((lines (split-string (match-string 1 text) "\n" t)) props)
      (dolist (line lines)
        (when (string-match "\\`:\\([A-Za-z_]+\\):[ \t]*\\(.*?\\)[ \t]*\\'" line)
          (push (cons (upcase (match-string 1 line)) (match-string 2 line)) props)))
      (nreverse props))))

(defun zydra-notes--status (status)
  "A run's STATUS (done, failed, limit, rejected) as a word in its colour."
  (pcase status
    ("done" (propertize "✓ done" 'face 'zydra-ok))
    ("running" (propertize "● running" 'face 'zydra-accent))
    ((pred stringp) (propertize (concat "✗ " status) 'face 'zydra-bad))))

(defun zydra-notes-banner (id title tags &optional drawer)
  "The lines a note shows above its text: TITLE, then the date of ID,
TAGS and its backlinks; for an agent run (DRAWER) its status."
  (let* ((from (mapcar (lambda (note) (plist-get note :title)) (zydra-notes-backlinks id)))
         (status (cdr (assoc "STATUS" drawer)))
         (agent (cdr (assoc "AGENT" drawer)))
         (system-time-locale "C"))
    (concat (propertize title 'face 'zydra-title) "\n"
            (propertize (format-time-string "%a %-d %b %Y, %H:%M" (zydra-notes-id-time id)) 'face 'zydra-muted)
            (if (remove "feed" tags) (concat (propertize "  ·  " 'face 'zydra-muted)
                                             (zydra-notes--tags-text (remove "feed" tags)))
              "")
            "\n"
            (if status (concat (zydra-notes--status status)
                               (if agent (propertize (concat " by " agent) 'face 'zydra-muted) "")
                               "\n")
              "")
            (if from (propertize (concat "Linked from: " (string-join from ", ") "\n") 'face 'zydra-muted) "")
            "\n")))

(defun zydra-notes--preview (id)
  "Show the note ID in the reading pane: its banner, then its text
without the front matter (an agent run's: without its drawer and blocks)."
  (with-current-buffer (zydra-notes--preview-buffer)
    (let ((inhibit-read-only t)
          (file (and id (zydra-notes-file id))))
      (erase-buffer)
      (if (not file)
          (insert "\n" (propertize "No note here." 'face 'zydra-muted) "\n")
        (let* ((text (with-temp-buffer (insert-file-contents file) (buffer-string)))
               (parts (zydra-notes-parse-name (file-name-nondirectory file)))
               (drawer (and (member "feed" (nth 2 parts)) (zydra-notes--drawer text)))
               (body (substring text (zydra-notes--front-matter-end text))))
          (when drawer
            (setq body (replace-regexp-in-string
                        "^:PROPERTIES:\n\\(?:.*\n\\)*?:END:\n\\|^#\\+\\(?:begin\\|end\\)_src.*\n" "" body)))
          (setq body (replace-regexp-in-string "\\`\n+" "" body))
          (insert "\n" (zydra-notes-banner id (zydra-notes-title file) (nth 2 parts) drawer))
          (insert body)
          (font-lock-ensure)))
      (goto-char (point-min))
      (when-let* ((window (get-buffer-window (current-buffer) t)))
        (set-window-start window (point-min))))))

;;;;; Opening a note

(defun zydra-views--desktop-call (method params)
  "Send METHOD with PARAMS (an alist) to the desktop and return its result.
Nil when there's no desktop, it refused, or it didn't answer in 3 seconds."
  (when (and zydra-views-desktop-socket (file-exists-p zydra-views-desktop-socket))
    (let* ((reply "")
           (process (condition-case nil
                        (make-network-process
                         :name "zydra-desktop" :family 'local :service zydra-views-desktop-socket
                         :coding 'utf-8-unix :noquery t
                         :filter (lambda (_process text) (setq reply (concat reply text))))
                      (file-error nil))))
      (when process
        (unwind-protect
            (progn
              (process-send-string
               process (concat (json-serialize `((id . 1) (method . ,method) (params . ,params))) "\n"))
              (let ((deadline (+ (float-time) 3)))
                (while (and (not (string-search "\n" reply)) (process-live-p process)
                            (< (float-time) deadline))
                  (accept-process-output process 0.05)))
              (alist-get 'result (ignore-errors
                                   (json-parse-string (car (split-string reply "\n"))
                                                      :object-type 'alist))))
          (delete-process process))))))

(defun zydra-views-open-note-window (id)
  "Ask the desktop for a window showing the note ID; non-nil if it opened one."
  (zydra-views--desktop-call "open_terminal" `((command . ["zydra-emacs-view" "note" ,id]))))

(defun zydra-notes-open-at-point ()
  "Open the note on this line, in a window of its own when the desktop can."
  (interactive)
  (let ((id (zydra-notes-at-point)))
    (when id
      (let ((file (or (zydra-notes-file id) (user-error "That note is gone"))))
        (unless (zydra-views-open-note-window id)
          (when-let* ((pane (zydra-notes--pane (selected-window))))
            (delete-window pane))
          (find-file file))))))

(defun zydra-note-view (id)
  "Show the note with identifier ID in the selected window (a note's own window)."
  (let ((file (zydra-notes-file id)))
    (if file
        (find-file file)
      (switch-to-buffer (get-buffer-create "*Note gone*"))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "\n  " (propertize "That note is gone.  " 'face 'zydra-muted)
                (zydra-look-keycap "Ctrl+W") (propertize " closes this window." 'face 'zydra-muted) "\n"))
      (setq buffer-read-only t)
      (zydra-look-view-buffer "Note gone" (zydra-look-header (zydra-look-icon 'gone) "Note gone"
                                                                '(("Ctrl+W" "close")))))))

(defun zydra-notes-note-buffer-p (&optional buffer)
  "Non-nil if BUFFER (default the current one) visits a note."
  (let ((file (buffer-file-name buffer)))
    (and file
         (equal (file-name-directory file) (zydra-notes--dir))
         (zydra-notes-parse-name (file-name-nondirectory file)))))

(defvar-local zydra-notes--banner nil
  "The overlay that shows a note's front matter as its banner.")

(defun zydra-notes--note-setup ()
  "A note's buffer: named and titled by the note's title, its Denote
front matter shown as a banner (title, date, tags, backlinks), and a
header row with its keys."
  (when-let* ((parts (zydra-notes-note-buffer-p))
              (file buffer-file-name))
    (let ((title (zydra-notes-title file)))
      (setq-local zydra-title title)
      (unless (equal (buffer-name) title)
        (rename-buffer (generate-new-buffer-name title (buffer-name))))
      (setq-local header-line-format
                  (zydra-look-header (zydra-look-icon 'note) title '(("Esc" "back") ("Ctrl+W" "close"))))
      (setq-local mode-line-format nil)
      (zydra-look-bar)
      (zydra-notes--show-banner (car parts) title (nth 2 parts))
      ;; A revert (the file changed on disk) replaces the text the banner covered.
      (add-hook 'after-revert-hook #'zydra-notes--note-setup nil t))))

(defun zydra-notes--show-banner (id title tags)
  "Cover the front matter with the banner for note ID, TITLE and TAGS."
  (when (overlayp zydra-notes--banner) (delete-overlay zydra-notes--banner))
  (save-excursion
    (save-restriction
      (widen)
      (let ((end (zydra-notes--front-matter-end
                  (buffer-substring-no-properties (point-min) (min (point-max) 4096)))))
        (when (> end 0)
          (setq zydra-notes--banner (make-overlay (point-min) (+ (point-min) end) nil t nil))
          (overlay-put zydra-notes--banner 'display (concat "\n" (zydra-notes-banner id title tags)))
          (overlay-put zydra-notes--banner 'evaporate t)))))
  (add-hook 'post-command-hook #'zydra-notes--below-banner nil t)
  (zydra-notes--below-banner))

(defun zydra-notes--below-banner ()
  "Keep point below the banner, so typing never lands in the front matter."
  (when (and (overlayp zydra-notes--banner) (overlay-buffer zydra-notes--banner)
             (< (point) (overlay-end zydra-notes--banner)))
    (goto-char (overlay-end zydra-notes--banner))))

(defun zydra-note-new (title tags)
  "Make a note called TITLE with TAGS, and open it."
  (interactive
   (list (read-string "New note's title: ")
         (split-string (read-string "Tags, spaces between (Enter for none): ") "[ ,]+" t)))
  (when-let* ((pane (zydra-notes--pane (selected-window))))
    (delete-window pane))
  (find-file (zydra-notes-create title tags ""))
  (goto-char (point-max)))

(defun zydra-note-open ()
  "Open a note, picked by its title."
  (interactive)
  (let* ((notes (mapcar (lambda (note)
                          (cons (concat (plist-get note :title)
                                        (when (plist-get note :tags)
                                          (concat "  #" (string-join (plist-get note :tags) " #"))))
                                (plist-get note :file)))
                        (zydra-notes-all)))
         (choice (completing-read "Open note: " notes nil t)))
    (when-let* ((pane (zydra-notes--pane (selected-window))))
      (delete-window pane))
    (find-file (cdr (assoc choice notes)))))

;;;; Inbox

(defconst zydra-inbox-buffer "*Inbox*"
  "The Inbox view's buffer.")

(defvar-keymap zydra-inbox-mode-map
  :parent special-mode-map
  "RET" #'zydra-inbox-open
  "<tab>" #'zydra-inbox-next
  "<backtab>" #'zydra-inbox-previous
  "<down>" #'zydra-inbox-next
  "<up>" #'zydra-inbox-previous
  "g" #'zydra-inbox-refresh)

(define-derived-mode zydra-inbox-mode special-mode "Inbox"
  "The Inbox: ~/notes/inbox.org, one card per entry.  Enter opens the
entry, or the link under the cursor."
  (zydra-look-view-buffer "Inbox" nil)
  (setq-local zydra-look-no-cursor t)
  (add-hook 'post-command-hook #'zydra-inbox--mark nil t))

(defvar-local zydra-inbox--count 0)

(defun zydra-inbox--header ()
  "The Inbox's header row."
  (zydra-look-header (zydra-look-icon 'inbox) "Inbox"
                     '(("Enter" "open") ("Tab" "next") ("Ctrl+W" "close"))
                     (format "%d %s" zydra-inbox--count (if (= zydra-inbox--count 1) "item" "items"))
                     (zydra-look-width)))

(defun zydra-inbox-items (file)
  "FILE's top-level entries as plists: :pos :heading :todo :when :body."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((org-inhibit-startup t))
      (delay-mode-hooks (org-mode)))
    (goto-char (point-min))
    (let (items)
      (while (re-search-forward "^\\* " nil t)
        (beginning-of-line)
        (let* ((pos (point))
               (heading (org-get-heading t t t t))
               (todo (org-get-todo-state))
               (scheduled (org-entry-get nil "SCHEDULED"))
               (deadline (org-entry-get nil "DEADLINE"))
               (body-start (save-excursion (org-end-of-meta-data t) (point)))
               (end (save-excursion (org-end-of-subtree t t) (point))))
          (push (list :pos pos :heading heading :todo todo
                      :when (cond (deadline (cons 'deadline deadline)) (scheduled (cons 'scheduled scheduled)))
                      :body (if (< body-start end) (buffer-substring-no-properties body-start end) ""))
                items)
          (goto-char (max end (1+ pos)))))
      (nreverse items))))

(defun zydra-views--links (text)
  "TEXT with its org links shown as their descriptions, each one
carrying its target in `zydra-link'."
  (replace-regexp-in-string
   "\\[\\[\\([^]]+\\)\\]\\(?:\\[\\([^]]+\\)\\]\\)?\\]"
   (lambda (link)
     (let ((target (match-string 1 link)) (description (match-string 2 link)))
       (propertize (or description target) 'face 'link 'zydra-link target)))
   text t t))

(defun zydra-inbox--when (when)
  "WHEN, (deadline . STAMP) or (scheduled . STAMP), as a short date."
  (when-let* ((stamp (cdr when))
              (time (ignore-errors (org-time-string-to-time stamp))))
    (let ((text (zydra-look-when time)))
      (if (eq (car when) 'deadline)
          (propertize (concat "due " text) 'face 'zydra-warn)
        (propertize text 'face 'zydra-muted)))))

(defun zydra-inbox--card (item width)
  "ITEM's card, WIDTH columns wide."
  (let* ((inner (- width 4))
         (label (and (plist-get item :todo) (propertize (concat (plist-get item :todo) " ") 'face 'zydra-accent)))
         (when-text (zydra-inbox--when (plist-get item :when)))
         (title-width (- inner (string-width (or label "")) (if when-text (+ 2 (string-width when-text)) 0)))
         (title (concat (or label "")
                        (zydra-look-fit (propertize (plist-get item :heading) 'face 'zydra-title) title-width)
                        (if when-text (concat "  " when-text) "")))
         (body (mapcan (lambda (line) (zydra-look-wrap (zydra-views--links line) inner))
                       (split-string (replace-regexp-in-string "^[ \t]*\\(?:SCHEDULED\\|DEADLINE\\):.*$" "" (plist-get item :body))
                                     "\n" t "[ \t]+")))
         (body (if (> (length body) 4)
                   (append (seq-take body 3) (list (propertize "…" 'face 'zydra-muted)))
                 body))
         (line (lambda (text)
                 (let ((card (concat (propertize "▎" 'face 'zydra-accent)
                                     " " text
                                     (make-string (max 0 (- inner (string-width text))) ?\s)
                                     " ")))
                   (add-face-text-property 0 (length card) 'zydra-surface t card)
                   (concat "  " card "\n")))))
    (propertize (concat (funcall line title) (mapconcat line body "") "\n")
                'zydra-inbox (plist-get item :pos))))

(defun zydra-inbox-refresh ()
  "Draw the Inbox's cards again, keeping the card at point."
  (interactive)
  (let* ((pos (get-text-property (point) 'zydra-inbox))
         (items (zydra-inbox-items (zydra-notes-ensure-org-file "inbox.org")))
         (window (get-buffer-window (current-buffer) t))
         (width (min 96 (- (if window (window-max-chars-per-line window) 80) 3)))
         (inhibit-read-only t))
    (setq zydra-inbox--count (length items)
          header-line-format (zydra-inbox--header))
    (erase-buffer)
    (insert "\n")
    (if items
        (dolist (item items) (insert (zydra-inbox--card item width)))
      (insert "  " (propertize "Nothing in the Inbox." 'face 'zydra-muted) "\n"))
    (goto-char (point-min))
    (goto-char (or (and pos (text-property-any (point-min) (point-max) 'zydra-inbox pos))
                   (next-single-property-change (point-min) 'zydra-inbox)
                   (point-min)))
    (zydra-inbox--mark)))

(defvar-local zydra-inbox--marks nil
  "The overlays that light up the card at point.")

(defun zydra-inbox--mark ()
  "Light up the card at point: its own columns, not the margin."
  (mapc #'delete-overlay zydra-inbox--marks)
  (setq zydra-inbox--marks nil)
  (when-let* ((pos (get-text-property (point) 'zydra-inbox)))
    (save-excursion
      (goto-char (or (text-property-any (point-min) (point-max) 'zydra-inbox pos) (point)))
      (while (and (not (eobp)) (eq (get-text-property (point) 'zydra-inbox) pos)
                  (> (- (line-end-position) (line-beginning-position)) 2))
        (let ((overlay (make-overlay (+ (line-beginning-position) 2) (line-end-position))))
          (overlay-put overlay 'face 'zydra-select)
          (push overlay zydra-inbox--marks))
        (forward-line 1)))))

(defun zydra-inbox--move (forward)
  "To the next card, or the previous when FORWARD is nil."
  (let* ((here (get-text-property (point) 'zydra-inbox))
         (start (if here
                    (if forward
                        (next-single-property-change (point) 'zydra-inbox)
                      (previous-single-property-change (1+ (point)) 'zydra-inbox))
                  (point)))
         (target (and start
                      (if forward
                          (if (get-text-property start 'zydra-inbox) start
                            (next-single-property-change start 'zydra-inbox))
                        (let ((before (and (> start (point-min)) (previous-single-property-change start 'zydra-inbox))))
                          (and before (get-text-property (max (point-min) (1- start)) 'zydra-inbox)
                               (or (previous-single-property-change (1- start) 'zydra-inbox) (point-min))))))))
    (when (and target (get-text-property target 'zydra-inbox))
      (goto-char target))))

(defun zydra-inbox-next ()
  "The next card."
  (interactive)
  (zydra-inbox--move t))

(defun zydra-inbox-previous ()
  "The previous card."
  (interactive)
  (zydra-inbox--move nil))

(defun zydra-inbox-open ()
  "Follow the link under the cursor, or open the card's entry in inbox.org."
  (interactive)
  (if-let* ((target (get-text-property (point) 'zydra-link)))
      (org-link-open-from-string (concat "[[" target "]]"))
    (when-let* ((pos (get-text-property (point) 'zydra-inbox)))
      (zydra-look-open-org (zydra-notes-ensure-org-file "inbox.org") pos))))

(defun zydra-inbox-view ()
  "Show ~/notes/inbox.org as cards."
  (let ((buffer (get-buffer-create zydra-inbox-buffer)))
    (switch-to-buffer buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'zydra-inbox-mode)
        (zydra-inbox-mode))
      (zydra-inbox-refresh))))

;;;; The views' entry point

;;;###autoload
(defun zydra-view (name)
  "Show the view NAME in this frame: \"notes\", \"calendar\", \"inbox\", or
\"note:ID\" for the note with Denote identifier ID."
  (pcase name
    ("notes" (zydra-notes-view))
    ("calendar" (zydra-calendar-view))
    ("inbox" (zydra-inbox-view))
    ((rx bos "note:" (let id (= 8 digit) "T" (= 6 digit)) eos) (zydra-note-view id))
    (_ (error "zydra-view: no view %S (notes, calendar, inbox, note:ID)" name)))
  (delete-other-windows)
  ;; Esc in a note opened from here comes back here, and no further.
  (set-window-prev-buffers nil nil)
  (zydra-notes-layout)
  (zydra-look-cursors)
  (zydra-views-update-title)
  nil)

;;;; Brain

(defun zydra-views--dot-string (text)
  "TEXT as a quoted Graphviz string."
  (concat "\"" (replace-regexp-in-string "[\"\\]" "\\\\\\&" (zydra-notes--clean-line text)) "\""))

(defun zydra-brain-dot-source ()
  "The note graph as Graphviz source: notes and their denote: links, in
the desktop theme's colours (the last a terminal reported, else its
dark look)."
  (let* ((notes (zydra-notes-all))
         (ids (mapcar (lambda (note) (plist-get note :id)) notes))
         (r (zydra-look-roles (or zydra-look-colors (zydra-look-load) zydra-look-dark)))
         (c (lambda (role) (concat "\"" (plist-get r role) "\""))))
    (concat
     "digraph notes {\n"
     "  graph [bgcolor=" (funcall c :canvas) " rankdir=LR pad=0.4 nodesep=0.35 ranksep=0.9];\n"
     "  node [shape=box style=\"rounded,filled\" fillcolor=" (funcall c :surface-strong)
     " color=" (funcall c :rule) " fontcolor=" (funcall c :fg)
     " fontname=\"monospace\" fontsize=12 penwidth=1.2 margin=\"0.25,0.12\"];\n"
     "  edge [color=" (funcall c :muted) " arrowsize=0.7 penwidth=1.1];\n"
     (mapconcat (lambda (note)
                  (format "  %s [label=%s%s];\n" (zydra-views--dot-string (plist-get note :id))
                          (zydra-views--dot-string (plist-get note :title))
                          (if (member "feed" (plist-get note :tags))
                              (concat " fillcolor=" (funcall c :job) " color=" (funcall c :accent))
                            "")))
                notes "")
     (mapconcat (lambda (note)
                  (mapconcat (lambda (target)
                               (if (and (member target ids) (not (equal target (plist-get note :id))))
                                   (format "  %s -> %s;\n" (zydra-views--dot-string (plist-get note :id))
                                           (zydra-views--dot-string target))
                                 ""))
                             (plist-get note :links) ""))
                notes "")
     "}\n")))

;;;###autoload
(defun zydra-brain-export (path)
  "Draw the notes and their links as SVG at PATH (absolute, .svg).
Returns PATH.  Writes a temporary file next to it and renames it, so
a viewer never reads half a picture."
  (unless (and (stringp path) (file-name-absolute-p path) (string-suffix-p ".svg" path))
    (error "zydra-brain-export: need an absolute .svg path, not %S" path))
  (let* ((path (expand-file-name path))
         (temp (progn (make-directory (file-name-directory path) t)
                      (make-temp-file (expand-file-name ".brain" (file-name-directory path)) nil ".svg")))
         (source (zydra-brain-dot-source)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (let ((coding-system-for-write 'utf-8-unix))
                          (call-process-region source nil zydra-brain-dot nil t nil
                                               "-Tsvg" "-o" temp))))
            (unless (eql status 0)
              (error "zydra-brain-export: dot failed (%s): %s" status (string-trim (buffer-string)))))
          (rename-file temp path t))
      (when (file-exists-p temp) (delete-file temp)))
    path))

;;;; Frames, titles and refresh

(defun zydra-views--da1-reply (&optional _prompt)
  "Swallow a terminal's CSI ? ... reply (to DA1) up to its final byte."
  (let (event)
    (while (and (setq event (read-event nil nil 0.5))
                (not (and (integerp event) (<= 64 event 126))))))
  [])

(defun zydra-views--claim-input ()
  "Ask a new terminal frame's terminal for its colours, then its
attributes (DA1).  Emacs bug#81894: a client frame that has had no
input yet takes the keys typed into the other client frames.  Every
terminal answers DA1, and that answer is the new frame's first input,
so keys go to the frame they're typed in.  The answers themselves are
swallowed; the colours become the views' (zydra-look.el)."
  (zydra-look-listen)
  (define-key input-decode-map "\e[?" #'zydra-views--da1-reply)
  (zydra-look-ask)
  (send-string-to-terminal "\e[c"))

(defvar zydra-views--watch nil
  "The file-notify watch on the notes folder.")

(defvar zydra-views--refresh-timer nil)

(defun zydra-views--refresh ()
  "Draw the views again where they're shown: the notes list, the
reading pane, the calendar and the inbox."
  (setq zydra-views--refresh-timer nil)
  (let ((inhibit-message t))
    (dolist (buffer (buffer-list))
      (when-let* ((window (get-buffer-window buffer t)))
        (with-current-buffer buffer
          (with-selected-window window
            (cond ((derived-mode-p 'zydra-notes-mode) (zydra-notes-refresh))
                  ((derived-mode-p 'zydra-calendar-mode) (zydra-calendar-refresh))
                  ((derived-mode-p 'zydra-inbox-mode) (zydra-inbox-refresh)))))))))

(defun zydra-views--changed (&optional _event)
  "Refresh the views half a second after the notes folder changes."
  (unless zydra-views--refresh-timer
    (setq zydra-views--refresh-timer (run-with-timer 0.5 nil #'zydra-views--refresh))))

(defun zydra-views--resized (frame)
  "FRAME's size changed: lay the Notes view out again and redraw what
depends on the width."
  (zydra-notes-layout frame)
  (dolist (window (window-list frame 'never))
    (with-current-buffer (window-buffer window)
      (when (derived-mode-p 'zydra-notes-mode 'zydra-calendar-mode 'zydra-inbox-mode)
        (unless zydra-views--refresh-timer
          (setq zydra-views--refresh-timer (run-with-timer 0.05 nil #'zydra-views--refresh)))))))

(defun zydra-views--buffer-changed (frame)
  "FRAME's windows show other buffers: its title, and the Notes view's pane."
  (zydra-views-update-title frame)
  (zydra-notes-layout frame)
  (zydra-look-cursors frame))

(defun zydra-views-setup ()
  "Hook the views into the daemon: colours, titles, note headers, the
queries for new terminal frames, Denote's folder and the folder watch."
  (setq denote-directory (zydra-notes--dir))
  (setf (alist-get 'title denote-file-name-slug-functions) #'zydra-notes-slug
        (alist-get 'keyword denote-file-name-slug-functions) #'zydra-notes-tag)
  (zydra-look-setup)
  ;; The first drawing comes before the terminal's colours do.
  (add-hook 'zydra-look-change-hook #'zydra-views--changed)
  (add-hook 'window-buffer-change-functions #'zydra-views--buffer-changed)
  (add-hook 'window-selection-change-functions #'zydra-look-cursors)
  (add-hook 'window-size-change-functions #'zydra-views--resized)
  (add-hook 'find-file-hook #'zydra-notes--note-setup)
  (add-hook 'tty-setup-hook #'zydra-views--claim-input)
  (unless zydra-views--watch
    (setq zydra-views--watch
          (ignore-errors
            (file-notify-add-watch (zydra-notes--dir) '(change) #'zydra-views--changed)))))

(provide 'zydra-views)
;;; zydra-views.el ends here
