;;; zydra-views.el --- Zydra's Emacs views: Notes, Calendar, Inbox and Brain  -*- lexical-binding: t; -*-

;; Each view is its own Zydra window running
;;
;;   emacsclient -s zydra -t -e '(zydra-view "notes")'
;;
;; with "notes" (the notes, newest first), "calendar" (org-agenda's week
;; over the notes folder; j there writes a new agent job, see zydra-jobs.el)
;; or "inbox" (~/notes/inbox.org).  A view shows one
;; buffer with a one-line header (its name and a few keys) and sets the
;; terminal's title to its name, which Zydra shows as the window's title.
;;
;; Enter on a note in Notes asks the desktop for a window of the note's
;; own, "note:ID" (the socket in $ZYDRA_DESKTOP_SOCKET, which lets the
;; daemon open that and nothing else).  Without the desktop, or when it
;; says no, the note opens in the Notes window as before.
;;
;; Brain is a picture, not a buffer: (zydra-brain-export "/abs/path.svg")
;; draws the notes and their denote: links with Graphviz and returns the
;; path, for Zydra's image window.
;;
;; This file stays loadable on its own: with ~/.config/zydra/emacs/own-config
;; the shipped config (zydra-init) is skipped, and the views still work.

;;; Code:

(defvar zydra-views-desktop-socket (getenv "ZYDRA_DESKTOP_SOCKET")
  "The desktop's socket for the daemon (Zydra's OS API), or nil.")

(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'filenotify)
(require 'org)
(require 'org-agenda)
(require 'denote)
(require 'zydra-notes)
(require 'zydra-jobs)

(defcustom zydra-brain-dot "@dot@"
  "Graphviz's dot program, which draws the Brain view."
  :type 'file
  :group 'zydra)

(defface zydra-header '((t :weight bold))
  "The view's name in its header."
  :group 'zydra)

(defface zydra-key '((t :inverse-video t))
  "A key in a header, drawn as a keycap."
  :group 'zydra)

;;;; Headers and titles

(defvar-local zydra-title nil
  "The window title for this buffer, or nil for its name.")

(defun zydra-views-header (name &rest keys)
  "A header line: NAME, then KEYS, each (KEY WHAT) as a keycap and a word."
  (concat " " (propertize name 'face 'zydra-header)
          (mapconcat (lambda (key)
                       (concat "  " (propertize (concat " " (car key) " ") 'face 'zydra-key)
                               " " (cadr key)))
                     keys "")))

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

(defvar-keymap zydra-notes-mode-map
  :parent tabulated-list-mode-map
  "RET" #'zydra-notes-open-at-point
  "g" #'zydra-notes-refresh)

(define-derived-mode zydra-notes-mode tabulated-list-mode "Notes"
  "The notes, newest first.  Enter opens the note on its line."
  (setq tabulated-list-format [("Date" 10 t) ("Title" 44 t) ("Tags" 20 t) ("Linked from" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-use-header-line nil
        zydra-title "Notes"
        mode-line-format nil)
  (add-hook 'tabulated-list-revert-hook #'zydra-notes--entries nil t)
  ;; The column names go in the buffer's first line, the header is ours.
  (tabulated-list-init-header)
  (setq header-line-format (zydra-views-header "Notes" '("Enter" "open") '("Ctrl+N" "new")
                                               '("Ctrl+O" "find") '("Ctrl+W" "close"))))

(defun zydra-notes--entries ()
  "Fill `tabulated-list-entries' from the notes folder."
  (let ((notes (zydra-notes-all)))
    (setq tabulated-list-entries
          (mapcar (lambda (note)
                    (let ((id (plist-get note :id)))
                      (list id
                            (vector (format "%s-%s-%s" (substring id 0 4) (substring id 4 6)
                                            (substring id 6 8))
                                    (plist-get note :title)
                                    (string-join (plist-get note :tags) " ")
                                    (string-join (mapcar (lambda (from) (plist-get from :title))
                                                         (zydra-notes-backlinks id notes))
                                                 ", ")))))
                  notes))))

(defun zydra-notes-refresh ()
  "List the notes again."
  (interactive)
  (let ((line (line-number-at-pos)))
    (revert-buffer)
    (when (null tabulated-list-entries)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert "\n No notes yet.  Ctrl+N makes one.\n")))
    ;; The same line as before, and never the column names' line.
    (goto-char (point-min))
    (forward-line (max 1 (1- line)))))

(defun zydra-notes-view ()
  "Show the Notes list in the selected window."
  (let ((buffer (get-buffer-create "*Notes*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'zydra-notes-mode)
        (zydra-notes-mode))
      (zydra-notes-refresh))
    (switch-to-buffer buffer)))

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
  (let ((id (tabulated-list-get-id)))
    (when id
      (let ((file (or (zydra-notes-file id) (user-error "That note is gone"))))
        (unless (zydra-views-open-note-window id)
          (find-file file))))))

(defun zydra-note-view (id)
  "Show the note with identifier ID in the selected window (a note's own window)."
  (let ((file (zydra-notes-file id)))
    (if file
        (find-file file)
      (switch-to-buffer (get-buffer-create "*Note gone*"))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "\n That note is gone.  Ctrl+W closes this window.\n"))
      (setq buffer-read-only t
            zydra-title "Note gone"
            header-line-format (zydra-views-header "Note gone" '("Ctrl+W" "close"))))))

(defun zydra-notes-note-buffer-p (&optional buffer)
  "Non-nil if BUFFER (default the current one) visits a note."
  (let ((file (buffer-file-name buffer)))
    (and file
         (equal (file-name-directory file) (zydra-notes--dir))
         (zydra-notes-parse-name (file-name-nondirectory file)))))

(defun zydra-notes--note-setup ()
  "Give a note's buffer its title and a header naming its backlinks."
  (when-let* ((parts (zydra-notes-note-buffer-p))
              (file buffer-file-name))
    (let ((from (mapcar (lambda (note) (plist-get note :title))
                        (zydra-notes-backlinks (car parts)))))
      (setq-local zydra-title (zydra-notes-title file))
      (setq-local header-line-format
                  (concat (zydra-views-header zydra-title '("Esc" "back") '("Ctrl+W" "close"))
                          (if from (concat "   Linked from: " (string-join from ", ")) ""))))))

(defun zydra-note-new (title tags)
  "Make a note called TITLE with TAGS, and open it."
  (interactive
   (list (read-string "New note's title: ")
         (split-string (read-string "Tags, spaces between (Enter for none): ") "[ ,]+" t)))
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
    (find-file (cdr (assoc choice notes)))))

;;;; Calendar

(defconst zydra-calendar-buffer "*Calendar*"
  "The Calendar view's agenda buffer.")

(defun zydra-calendar-new-job ()
  "Ask for a new job and write it to jobs.org; a bare hour means the
day at point."
  (interactive)
  (let ((day (org-get-at-bol 'day)))
    (zydra-jobs-new-job
     (and day (/= day (org-today))
          (let ((date (calendar-gregorian-from-absolute day)))
            (encode-time (list 0 0 0 (nth 1 date) (nth 0 date) (nth 2 date) nil -1 nil)))))))

(defvar-keymap zydra-calendar-mode-map
  :doc "Keys the Calendar adds to org-agenda's."
  "j" #'zydra-calendar-new-job)

(define-minor-mode zydra-calendar-mode
  "The Calendar view's own keys."
  :keymap zydra-calendar-mode-map)

(defun zydra-calendar--setup ()
  "Give the Calendar's agenda buffer its title, header and keys, after each redo."
  (when (equal (buffer-name) zydra-calendar-buffer)
    (setq-local zydra-title "Calendar")
    (setq-local mode-line-format nil)
    (setq-local header-line-format
                (zydra-views-header "Calendar" '("d" "day") '("w" "week") '("." "today")
                                    '("j" "new job") '("Enter" "open") '("Ctrl+W" "close")))
    (zydra-calendar-mode 1)))

(defun zydra-calendar-view ()
  "Show this week of the notes folder's org files with org-agenda."
  (add-hook 'org-agenda-finalize-hook #'zydra-calendar--setup)
  (let ((org-agenda-custom-commands
         `(("z" "Calendar" agenda ""
            ((org-agenda-files (list ,(zydra-notes--dir)))
             (org-agenda-span 'week)
             (org-agenda-start-on-weekday nil)
             (org-agenda-window-setup 'current-window)
             (org-agenda-buffer-tmp-name ,zydra-calendar-buffer)))))
        (org-agenda-window-setup 'current-window))
    (org-agenda nil "z")))

;;;; Inbox

(defun zydra-inbox-view ()
  "Show ~/notes/inbox.org."
  (find-file (zydra-notes-ensure-org-file "inbox.org"))
  (setq-local zydra-title "Inbox")
  (setq-local mode-line-format nil)
  (setq-local header-line-format
              (zydra-views-header "Inbox" '("Enter" "follow a link") '("Ctrl+W" "close"))))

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
  (zydra-views-update-title)
  nil)

;;;; Brain

(defun zydra-views--dot-string (text)
  "TEXT as a quoted Graphviz string."
  (concat "\"" (replace-regexp-in-string "[\"\\]" "\\\\\\&" (zydra-notes--clean-line text)) "\""))

(defun zydra-brain-dot-source ()
  "The note graph as Graphviz source: notes and their denote: links."
  (let* ((notes (zydra-notes-all))
         (ids (mapcar (lambda (note) (plist-get note :id)) notes)))
    (concat
     "digraph notes {\n"
     "  graph [bgcolor=\"#1a1310\" rankdir=LR pad=0.3];\n"
     "  node [shape=box style=\"rounded,filled\" fillcolor=\"#3d2c20\" color=\"#8a7262\""
     " fontcolor=\"#ecdbc4\" fontname=\"sans-serif\"];\n"
     "  edge [color=\"#8a7262\"];\n"
     (mapconcat (lambda (note)
                  (format "  %s [label=%s];\n" (zydra-views--dot-string (plist-get note :id))
                          (zydra-views--dot-string (plist-get note :title))))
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
  "Ask a new terminal frame's terminal for its attributes (DA1).
Emacs bug#81894: a client frame that has had no input yet takes the
keys typed into the other client frames.  Every terminal answers DA1,
and that answer is the new frame's first input, so keys go to the
frame they're typed in.  The answer itself is swallowed."
  (define-key input-decode-map "\e[?" #'zydra-views--da1-reply)
  (send-string-to-terminal "\e[c"))

(defvar zydra-views--watch nil
  "The file-notify watch on the notes folder.")

(defvar zydra-views--refresh-timer nil)

(defun zydra-views--refresh ()
  "List the notes and draw the calendar again where they're shown."
  (setq zydra-views--refresh-timer nil)
  (let ((inhibit-message t))
    (dolist (buffer (buffer-list))
      (when (get-buffer-window buffer t)
        (with-current-buffer buffer
          (cond ((derived-mode-p 'zydra-notes-mode) (zydra-notes-refresh))
                ((and (derived-mode-p 'org-agenda-mode) (equal (buffer-name) zydra-calendar-buffer))
                 (with-selected-window (get-buffer-window buffer t)
                   (org-agenda-redo)))))))))

(defun zydra-views--changed (_event)
  "Refresh the views half a second after the notes folder changes."
  (unless zydra-views--refresh-timer
    (setq zydra-views--refresh-timer (run-with-timer 0.5 nil #'zydra-views--refresh))))

(defun zydra-views-setup ()
  "Hook the views into the daemon: titles, note headers, the DA1 query
for new terminal frames, Denote's folder and the folder watch."
  (setq denote-directory (zydra-notes--dir))
  (setf (alist-get 'title denote-file-name-slug-functions) #'zydra-notes-slug
        (alist-get 'keyword denote-file-name-slug-functions) #'zydra-notes-tag)
  (add-hook 'window-buffer-change-functions #'zydra-views-update-title)
  (add-hook 'find-file-hook #'zydra-notes--note-setup)
  (add-hook 'tty-setup-hook #'zydra-views--claim-input)
  (unless zydra-views--watch
    (setq zydra-views--watch
          (ignore-errors
            (file-notify-add-watch (zydra-notes--dir) '(change) #'zydra-views--changed)))))

(provide 'zydra-views)
;;; zydra-views.el ends here
