;;; zydra-layer-notes.el --- The Denote notes as a list with a reading pane  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; The `notes' part of `zydra-layer-mode'.  `zydra-layer-notes' lists the
;; notes of `denote-directory' (with a prefix argument, of a silo from
;; `denote-silo-directories') the way Zydra's Notes view does: an icon, the
;; title, the keywords as #tags in the accent and a short date ("Today
;; 08:15", "Yesterday", "Sat 19 Dec"), newest first, in aligned columns,
;; with the selection as a lit row.  No Denote file name shows.
;;
;; When the list's window is `zydra-layer-notes-pane-width' columns or
;; wider, a reading pane on the right shows the note at point: a banner
;; (title, date, tags, the notes that link to it) and then its text
;; without the front matter.  The pane renders the note without running
;; your Org hooks, so it is quick and changes nothing.
;;
;; Keys: Enter opens the note, n and p (or the arrows) move, / filters by
;; title and tag, c makes a note (`denote'), s picks a silo, g lists again,
;; q quits.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'hl-line)
(require 'zydra-layer)

(defvar denote-directory)
(defvar denote-silo-directories)
(defvar org-inhibit-startup)
(declare-function denote "denote")
(declare-function denote-directory-files "denote")
(declare-function denote-get-backlinks "denote")
(declare-function org-mode "org")

(defcustom zydra-layer-notes-pane-width 120
  "The narrowest list window that gets a reading pane beside it."
  :type 'natnum
  :group 'zydra-layer)

(defconst zydra-layer-notes-buffer "*Notes*"
  "The note list's buffer.")

(defconst zydra-layer-notes-preview-buffer " *Note preview*"
  "The reading pane's buffer.")

(defconst zydra-layer-notes-id-regexp
  "\\`\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)"
  "A Denote identifier at the start of a file name.")

;;;; The notes

(defvar zydra-layer-notes--cache (make-hash-table :test #'equal)
  "File to (MTIME . NOTE), so a refresh reads only the changed notes.")

(defun zydra-layer-notes--directory-default ()
  "The notes folder: `denote-directory' as a folder name."
  (let ((dir (if (and (boundp 'denote-directory) denote-directory)
                 (if (consp denote-directory) (car denote-directory) denote-directory)
               "~/notes/")))
    (file-name-as-directory (expand-file-name dir))))

(defvar-local zydra-layer-notes-directory nil
  "The folder this list shows.")

(defvar-local zydra-layer-notes--filter nil
  "Text the titles and tags must contain, or nil.")

(defun zydra-layer-notes--files (dir)
  "DIR's Denote notes (text files), through Denote when it is loaded."
  (if (fboundp 'denote-directory-files)
      (let ((denote-directory dir))
        (denote-directory-files nil nil t))
    (directory-files-recursively dir "\\`[0-9]\\{8\\}T[0-9]\\{6\\}.*\\.\\(org\\|md\\|txt\\)\\'" nil
                                 (lambda (sub) (not (string-match-p "/\\." sub))))))

(defun zydra-layer-notes-parse-name (file)
  "FILE's Denote name as (ID TITLE-SLUG KEYWORDS), or nil."
  (let ((name (file-name-sans-extension (file-name-nondirectory file))))
    (when (string-match zydra-layer-notes-id-regexp name)
      (let ((id (match-string 1 name)))
        (list id
              (and (string-match "--\\([^_=]*\\)" name)
                   (replace-regexp-in-string "-" " " (match-string 1 name)))
              (and (string-match "__\\(.*\\)\\'" name)
                   (split-string (match-string 1 name) "_" t)))))))

(defun zydra-layer-notes-id-time (id)
  "The time of the Denote identifier ID."
  (encode-time (list (string-to-number (substring id 13 15)) (string-to-number (substring id 11 13))
                     (string-to-number (substring id 9 11)) (string-to-number (substring id 6 8))
                     (string-to-number (substring id 4 6)) (string-to-number (substring id 0 4))
                     nil -1 nil)))

(defun zydra-layer-notes--head (file &optional bytes)
  "The first BYTES (default 2048) of FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (ignore-errors (insert-file-contents file nil 0 (or bytes 2048))))
    (buffer-string)))

(defun zydra-layer-notes--front-title (head)
  "The title in HEAD's front matter (Org, YAML or TOML), or nil."
  (when (or (string-match "^#\\+title:[ \t]*\\(.+?\\)[ \t]*$" head)
            (string-match "^title[ \t]*[:=][ \t]*\"?\\(.+?\\)\"?[ \t]*$" head))
    (match-string 1 head)))

(defun zydra-layer-notes--read (file)
  "FILE as a note plist (:file :id :title :tags), or nil when it isn't one."
  (when-let* ((parts (zydra-layer-notes-parse-name file)))
    (let* ((mtime (file-attribute-modification-time (file-attributes file)))
           (cached (gethash file zydra-layer-notes--cache)))
      (if (and cached (equal (car cached) mtime))
          (cdr cached)
        (let ((note (list :file file :id (nth 0 parts)
                          :title (or (zydra-layer-notes--front-title (zydra-layer-notes--head file))
                                     (nth 1 parts) "Untitled")
                          :tags (nth 2 parts))))
          (puthash file (cons mtime note) zydra-layer-notes--cache)
          note)))))

(defun zydra-layer-notes-all (dir)
  "DIR's notes as plists, newest first."
  (sort (delq nil (mapcar #'zydra-layer-notes--read (zydra-layer-notes--files dir)))
        (lambda (a b) (string> (plist-get a :id) (plist-get b :id)))))

(defun zydra-layer-notes--match-p (note filter)
  "Non-nil if NOTE's title or tags contain FILTER (any case)."
  (or (null filter)
      (let ((case-fold-search t)
            (needle (regexp-quote filter)))
        (or (string-match-p needle (plist-get note :title))
            (seq-some (lambda (tag) (string-match-p needle tag)) (plist-get note :tags))))))

;;;; The list

(defvar-local zydra-layer-notes--count 0
  "How many notes the list shows.")

(defun zydra-layer-notes--header ()
  "The list's header row."
  (zydra-layer-header (zydra-layer-icon 'notes)
                      (concat "Notes"
                              (if zydra-layer-notes-directory
                                  (concat " · " (file-name-nondirectory (directory-file-name zydra-layer-notes-directory)))
                                ""))
                      '(("Enter" "open") ("c" "new") ("/" "filter") ("s" "silo") ("q" "quit"))
                      (concat (format "%d %s" zydra-layer-notes--count (if (= zydra-layer-notes--count 1) "note" "notes"))
                              (if zydra-layer-notes--filter (format " matching “%s”" zydra-layer-notes--filter) ""))
                      (zydra-layer-width)))

(defun zydra-layer-notes--tags-text (tags)
  "TAGS as #words in the accent."
  (mapconcat (lambda (tag) (propertize (concat "#" tag) 'face 'zydra-layer-accent)) tags " "))

(defun zydra-layer-notes--columns (width)
  "The column widths for a WIDTH-column window: (TITLE TAGS DATE)."
  (let* ((date 12)
         (tags (cond ((>= width 90) 22) ((>= width 60) 14) (t 0)))
         (title (max 10 (- width 2 2 2 (if (> tags 0) (+ tags 2) 0) date 1))))
    (list title tags date)))

(defun zydra-layer-notes--icon (note)
  "NOTE's icon: a calendar for a journal entry, else a document."
  (zydra-layer-icon (if (member "journal" (plist-get note :tags)) 'journal 'note)))

(defun zydra-layer-notes--row (note columns)
  "NOTE's line in the list, laid out in COLUMNS."
  (pcase-let ((`(,title-width ,tags-width ,date-width) columns))
    (propertize
     (concat "  "
             (propertize (zydra-layer-notes--icon note) 'face 'zydra-layer-muted)
             " "
             (zydra-layer-fit (plist-get note :title) title-width)
             (if (> tags-width 0)
                 (concat "  " (zydra-layer-fit (zydra-layer-notes--tags-text (plist-get note :tags)) tags-width))
               "")
             "  "
             (propertize (zydra-layer-fit (zydra-layer-when (zydra-layer-notes-id-time (plist-get note :id))) date-width t)
                         'face 'zydra-layer-muted)
             " ")
     'zydra-layer-note note)))

(defun zydra-layer-notes--names (columns)
  "The column names' line for COLUMNS."
  (pcase-let ((`(,title-width ,tags-width ,date-width) columns))
    (propertize (concat "    " (zydra-layer-fit "Title" title-width)
                        (if (> tags-width 0) (concat "  " (zydra-layer-fit "Tags" tags-width)) "")
                        "  " (zydra-layer-fit "Date" date-width t) " ")
                'face 'zydra-layer-muted)))

(defun zydra-layer-notes--width ()
  "The columns the list is drawn for: its window's, else 80."
  (let ((window (get-buffer-window (current-buffer) t)))
    (if window (window-max-chars-per-line window) 80)))

(defun zydra-layer-notes-at-point ()
  "The note on this line, as a plist, or nil."
  (get-text-property (line-beginning-position) 'zydra-layer-note))

(defun zydra-layer-notes-refresh ()
  "List the notes again, keeping the note at point."
  (interactive)
  (let* ((id (plist-get (zydra-layer-notes-at-point) :id))
         (line (line-number-at-pos))
         (notes (seq-filter (lambda (note) (zydra-layer-notes--match-p note zydra-layer-notes--filter))
                            (zydra-layer-notes-all zydra-layer-notes-directory)))
         (columns (zydra-layer-notes--columns (zydra-layer-notes--width)))
         (inhibit-read-only t))
    (setq zydra-layer-notes--count (length notes)
          header-line-format (zydra-layer-notes--header))
    (erase-buffer)
    (insert (zydra-layer-notes--names columns) "\n")
    (dolist (note notes)
      (insert (zydra-layer-notes--row note columns) "\n"))
    (unless notes
      (insert "\n    " (propertize (if zydra-layer-notes--filter "No note matches.  " "No notes here yet.  ")
                                   'face 'zydra-layer-muted)
              (zydra-layer-keycap "c") (propertize " makes one." 'face 'zydra-layer-muted) "\n"))
    (goto-char (point-min))
    (if-let* ((at (and id (seq-find (lambda (pos) (equal (plist-get (get-text-property pos 'zydra-layer-note) :id) id))
                                    (zydra-layer-notes--row-starts)))))
        (goto-char at)
      (forward-line (max 1 (1- line))))
    (unless (zydra-layer-notes-at-point)
      (goto-char (point-min))
      (forward-line 1))
    (zydra-layer-notes-layout)
    (when hl-line-mode (hl-line-highlight))
    (zydra-layer-notes--follow t)))

(defun zydra-layer-notes--row-starts ()
  "Where each note's row starts."
  (let ((pos (point-min)) starts)
    (while (< pos (point-max))
      (when (get-text-property pos 'zydra-layer-note) (push pos starts))
      (setq pos (or (next-single-property-change pos 'zydra-layer-note) (point-max))))
    (nreverse starts)))

(defun zydra-layer-notes-next ()
  "The next note."
  (interactive)
  (forward-line 1)
  (unless (zydra-layer-notes-at-point) (forward-line -1)))

(defun zydra-layer-notes-previous ()
  "The previous note."
  (interactive)
  (forward-line -1)
  (unless (zydra-layer-notes-at-point) (forward-line 1)))

(defun zydra-layer-notes-filter (text)
  "Show only the notes whose title or tags contain TEXT (empty for all)."
  (interactive (list (read-string "Filter notes (empty for all): " zydra-layer-notes--filter)))
  (setq zydra-layer-notes--filter (and (not (string-empty-p (string-trim text))) (string-trim text)))
  (zydra-layer-notes-refresh))

(defun zydra-layer-notes-silo (dir)
  "List the notes of DIR, one of `denote-silo-directories'."
  (interactive (list (zydra-layer-notes--read-silo)))
  (setq zydra-layer-notes-directory (file-name-as-directory (expand-file-name dir))
        zydra-layer-notes--filter nil)
  (zydra-layer-notes-refresh))

(defun zydra-layer-notes--read-silo ()
  "Ask for a silo among `denote-silo-directories' and the notes folder."
  (let ((choices (delete-dups (mapcar (lambda (dir) (abbreviate-file-name (file-name-as-directory (expand-file-name dir))))
                                      (append (and (boundp 'denote-silo-directories) denote-silo-directories)
                                              (list (zydra-layer-notes--directory-default)))))))
    (completing-read "Silo: " choices nil t)))

(defun zydra-layer-notes-new ()
  "Make a note with `denote' in the folder shown."
  (interactive)
  (unless (fboundp 'denote) (user-error "Denote isn't loaded"))
  (zydra-layer-notes--close-pane)
  (let ((denote-directory zydra-layer-notes-directory))
    (call-interactively #'denote)))

;;;; The reading pane

(defvar-local zydra-layer-notes--shown nil
  "The file the reading pane shows.")

(defun zydra-layer-notes--pane (&optional frame)
  "The reading pane on FRAME, or nil."
  (seq-find (lambda (window) (window-parameter window 'zydra-layer-pane))
            (window-list (or frame (selected-frame)) 'never)))

(defun zydra-layer-notes--close-pane (&optional frame)
  "Close the reading pane on FRAME."
  (when-let* ((pane (zydra-layer-notes--pane frame)))
    (delete-window pane)))

(defvar zydra-layer-notes--laying-out nil)

(defun zydra-layer-notes-layout ()
  "Give the list a reading pane when its window is wide enough, and take
it away when it isn't."
  (unless zydra-layer-notes--laying-out
    (let ((zydra-layer-notes--laying-out t))
      (when-let* ((list-window (get-buffer-window zydra-layer-notes-buffer)))
        (let* ((frame (window-frame list-window))
               (pane (zydra-layer-notes--pane frame))
               (width (+ (window-total-width list-window) (if pane (window-total-width pane) 0))))
          (cond ((and pane (< width zydra-layer-notes-pane-width))
                 (delete-window pane))
                ((and (not pane) (>= width zydra-layer-notes-pane-width))
                 (let ((pane (split-window list-window (- (max 44 (round (* width 0.42)))) 'right)))
                   (set-window-parameter pane 'zydra-layer-pane t)
                   (set-window-parameter pane 'no-other-window t)
                   (set-window-buffer pane (zydra-layer-notes--preview-buffer))
                   (set-window-dedicated-p pane t)
                   (with-current-buffer zydra-layer-notes-buffer
                     (setq zydra-layer-notes--shown nil))))))))))

(defun zydra-layer-notes--tidy (frame)
  "Close FRAME's reading pane when the list isn't beside it any more."
  (when-let* ((pane (zydra-layer-notes--pane frame)))
    (unless (get-buffer-window zydra-layer-notes-buffer frame)
      (delete-window pane))))

(defvar-local zydra-layer-notes--preview-type nil
  "The file type the preview buffer's mode is for.")
(put 'zydra-layer-notes--preview-type 'permanent-local t)

(defun zydra-layer-notes--preview-look ()
  "The preview buffer's view settings (again after a mode change)."
  (zydra-layer-view-buffer (propertize " " 'face 'zydra-layer-bar))
  (setq-local line-prefix "  "
              wrap-prefix "  "
              truncate-lines nil
              mode-line-format nil
              buffer-read-only t)
  (visual-line-mode 1))

(defun zydra-layer-notes--preview-buffer ()
  "The reading pane's buffer, made when missing."
  (or (get-buffer zydra-layer-notes-preview-buffer)
      (with-current-buffer (get-buffer-create zydra-layer-notes-preview-buffer)
        (zydra-layer-notes--preview-look)
        (current-buffer))))

(defun zydra-layer-notes--follow (&optional force)
  "Show the note at point in the reading pane, when it changed or FORCE."
  (let ((file (plist-get (zydra-layer-notes-at-point) :file)))
    (when (and (or force (not (equal file zydra-layer-notes--shown)))
               (zydra-layer-notes--pane))
      (setq zydra-layer-notes--shown file)
      (zydra-layer-notes--preview (zydra-layer-notes-at-point)))))

(defun zydra-layer-notes--front-matter-end (text)
  "Where TEXT's front matter ends (Org keywords, YAML or TOML)."
  (cond ((string-match "\\`\\(?:#\\+[A-Za-z_]+:.*\n\\)+\n?" text) (match-end 0))
        ((string-match "\\`---\n\\(?:.*\n\\)*?---\n\n?" text) (match-end 0))
        ((string-match "\\`\\+\\+\\+\n\\(?:.*\n\\)*?\\+\\+\\+\n\n?" text) (match-end 0))
        (t 0)))

(defun zydra-layer-notes--backlinks (file)
  "The titles of the notes that link to FILE, when Denote can say."
  (when (fboundp 'denote-get-backlinks)
    (condition-case nil
        (delq nil (mapcar (lambda (other) (plist-get (zydra-layer-notes--read other) :title))
                          (denote-get-backlinks file)))
      (error nil))))

(defun zydra-layer-notes-banner (note)
  "The lines NOTE shows above its text: its title, date, tags and the
notes that link to it."
  (let* ((from (zydra-layer-notes--backlinks (plist-get note :file)))
         (tags (plist-get note :tags))
         (system-time-locale "C"))
    (concat (propertize (plist-get note :title) 'face '(:inherit zydra-layer-title :height 1.2)) "\n"
            (propertize (format-time-string "%a %-d %b %Y, %H:%M" (zydra-layer-notes-id-time (plist-get note :id)))
                        'face 'zydra-layer-muted)
            (if tags (concat (propertize "  ·  " 'face 'zydra-layer-muted) (zydra-layer-notes--tags-text tags)) "")
            "\n"
            (if from (propertize (concat "Linked from: " (string-join from ", ") "\n") 'face 'zydra-layer-muted) "")
            (propertize (make-string 3 ?─) 'face 'zydra-layer-rule)
            "\n\n")))

(defun zydra-layer-notes--render-mode (file)
  "Put the preview buffer in FILE's mode, without running the mode's
hooks (valign, org-modern and the like stay out of the pane)."
  (let ((type (file-name-extension file)))
    (unless (equal type zydra-layer-notes--preview-type)
      (let ((org-inhibit-startup t))
        (delay-mode-hooks
          (pcase type
            ("org" (org-mode))
            ("md" (if (fboundp 'markdown-mode) (markdown-mode) (text-mode)))
            (_ (text-mode)))))
      (setq zydra-layer-notes--preview-type type)
      (zydra-layer-notes--preview-look))))

(defun zydra-layer-notes--preview (note)
  "Show NOTE in the reading pane: its banner, then its text without the
front matter."
  (with-current-buffer (zydra-layer-notes--preview-buffer)
    (let ((file (plist-get note :file)))
      (when (and file (file-readable-p file))
        (zydra-layer-notes--render-mode file))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (not (and file (file-readable-p file)))
            (insert "\n" (propertize "No note here." 'face 'zydra-layer-muted) "\n")
          (let* ((text (with-temp-buffer
                         (let ((coding-system-for-read 'utf-8)) (insert-file-contents file))
                         (buffer-string)))
                 (body (replace-regexp-in-string "\\`\n+" "" (substring text (zydra-layer-notes--front-matter-end text)))))
            (insert body)
            (ignore-errors (font-lock-ensure))
            (goto-char (point-min))
            (insert "\n" (zydra-layer-notes-banner note)))))
      (goto-char (point-min))
      (when-let* ((window (get-buffer-window (current-buffer) t)))
        (set-window-start window (point-min))))))

;;;; Opening

(defun zydra-layer-notes-open ()
  "Open the note on this line in this window."
  (interactive)
  (when-let* ((note (zydra-layer-notes-at-point)))
    (zydra-layer-notes--close-pane)
    (find-file (plist-get note :file))))

;;;; The mode

(defvar-keymap zydra-layer-notes-mode-map
  :parent special-mode-map
  "RET" #'zydra-layer-notes-open
  "<down>" #'zydra-layer-notes-next
  "<up>" #'zydra-layer-notes-previous
  "n" #'zydra-layer-notes-next
  "p" #'zydra-layer-notes-previous
  "/" #'zydra-layer-notes-filter
  "c" #'zydra-layer-notes-new
  "s" #'zydra-layer-notes-silo
  "g" #'zydra-layer-notes-refresh)

(define-derived-mode zydra-layer-notes-mode special-mode "Notes"
  "The Denote notes, newest first.  Enter opens the note on its line."
  (zydra-layer-view-buffer nil)
  (setq-local hl-line-face 'zydra-layer-select)
  (hl-line-mode 1)
  (add-hook 'post-command-hook #'zydra-layer-notes--follow nil t)
  (add-hook 'window-size-change-functions #'zydra-layer-notes--resized nil t)
  (add-hook 'window-buffer-change-functions #'zydra-layer-notes--tidy)
  (add-hook 'kill-buffer-hook #'zydra-layer-notes--killed nil t))

(defun zydra-layer-notes--resized (window)
  "Lay out again when the list's WINDOW changed size."
  (with-current-buffer (window-buffer window)
    (when (derived-mode-p 'zydra-layer-notes-mode)
      (zydra-layer-notes-layout)
      (zydra-layer-notes-refresh))))

(defun zydra-layer-notes--killed ()
  "The list is gone: its pane goes too."
  (dolist (frame (frame-list))
    (when-let* ((pane (zydra-layer-notes--pane frame)))
      (when (window-live-p pane) (delete-window pane))))
  (remove-hook 'window-buffer-change-functions #'zydra-layer-notes--tidy)
  (when-let* ((preview (get-buffer zydra-layer-notes-preview-buffer)))
    (kill-buffer preview)))

;;;###autoload
(defun zydra-layer-notes (&optional silo)
  "List the Denote notes, with a reading pane when the window is wide.
With a prefix argument SILO, ask which of `denote-silo-directories'."
  (interactive "P")
  (let ((dir (if silo (zydra-layer-notes--read-silo) (zydra-layer-notes--directory-default)))
        (buffer (get-buffer-create zydra-layer-notes-buffer)))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (unless (derived-mode-p 'zydra-layer-notes-mode)
        (zydra-layer-notes-mode))
      (setq zydra-layer-notes-directory (file-name-as-directory (expand-file-name dir))
            zydra-layer-notes--filter nil)
      (zydra-layer-notes-refresh))))

(provide 'zydra-layer-notes)
;;; zydra-layer-notes.el ends here
