;;; zydra-notes.el --- The notes folder and the single-writer functions  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Notes live flat in `zydra-notes-directory' (~/notes) as Denote files:
;;
;;   20261221T140301--plan-the-trip__travel_rome.org
;;
;; The identifier is the creation time (unique: one second later when it's
;; taken), the title slug is lower-case ASCII words joined by "-", the tags
;; are lower-case ASCII letters and digits joined by "_".  The front matter
;; is Denote's org front matter.  Links between notes are
;; [[denote:IDENTIFIER]] or [[denote:IDENTIFIER][text]].
;;
;; While the daemon runs it is the only writer of the notes folder (ZPKM spec
;; v1 5.6).  agentd edits through these functions, each taking one JSON
;; string and answering one JSON string:
;;
;;   (zydra-note-create "{\"title\": T, \"tags\": [..], \"body\": B}")
;;       -> {"file": PATH}, a new note; never overwrites a file
;;   (zydra-note-append "{\"id\": ID, \"text\": TEXT}")
;;       -> {"file": PATH}, TEXT added at the end of the note, through its
;;          buffer when one is open, then saved
;;   (zydra-org-add-entry "{\"file\": F, \"heading\": H, \"scheduled\": S, \"body\": B}")
;;       -> {"file": PATH}, an org entry at the end of F (an .org file
;;          directly in the notes folder, made when missing); S is
;;          "YYYY-MM-DD" or "YYYY-MM-DD HH:MM" and optional, as is B
;;   (zydra-notes-ping) -> t
;;
;; The answer is pure ASCII JSON (other characters as \uXXXX), so what
;; emacsclient --eval prints is also a JSON string literal; the caller
;; decodes it twice, as with `zydra-context'.  Bad arguments signal an
;; error, and emacsclient prints "*ERROR*: ..." and exits 1.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'ucs-normalize)
(require 'zydra-context)

(defgroup zydra nil
  "Zydra's Emacs."
  :group 'applications)

(defcustom zydra-notes-directory (expand-file-name "~/notes/")
  "The notes folder: Denote notes, the calendar's org files and inbox.org."
  :type 'directory)

(defconst zydra-notes-id-regexp "[0-9]\\{8\\}T[0-9]\\{6\\}"
  "A Denote identifier.")

(defconst zydra-notes-name-regexp
  (concat "\\`\\(" zydra-notes-id-regexp "\\)"
          "\\(?:--\\([a-z0-9]+\\(?:-[a-z0-9]+\\)*\\)\\)?"
          "\\(?:__\\([a-z0-9]+\\(?:_[a-z0-9]+\\)*\\)\\)?"
          "\\.\\(org\\|md\\|txt\\)\\'")
  "A Denote file name: identifier, title slug, tags, extension.")

(defconst zydra-notes-link-regexp
  (concat "\\[\\[denote:\\(" zydra-notes-id-regexp "\\)\\(?:\\]\\|::\\)")
  "A Denote link; group 1 is the identifier it points to.")

;;;; Names

(defconst zydra-notes--letters
  '((?ß . "ss") (?æ . "ae") (?Æ . "ae") (?œ . "oe") (?Œ . "oe") (?ø . "o")
    (?Ø . "o") (?ł . "l") (?Ł . "l") (?đ . "d") (?Đ . "d") (?ð . "d")
    (?Ð . "d") (?þ . "th") (?Þ . "th") (?ı . "i"))
  "Letters that have no decomposition but an ASCII spelling.")

(defun zydra-notes--fold (text)
  "TEXT in lower case with accents dropped and apostrophes removed.
Letters without an ASCII form stay as they are."
  (let* ((spelled (mapconcat (lambda (char)
                               (or (alist-get char zydra-notes--letters)
                                   (string char)))
                             text ""))
         (bare (seq-remove (lambda (char)
                             (memq (get-char-code-property char 'general-category)
                                   '(Mn Mc Me)))
                           (ucs-normalize-NFKD-string spelled))))
    (replace-regexp-in-string "['‘’]" "" (downcase (concat bare)))))

(defun zydra-notes-slug (title)
  "TITLE as a Denote title slug: ASCII words joined by \"-\"."
  (string-join (split-string (zydra-notes--fold title) "[^a-z0-9]+" t) "-"))

(defun zydra-notes-tag (text)
  "TEXT as a Denote tag: lower-case ASCII letters and digits only."
  (replace-regexp-in-string "[^a-z0-9]+" "" (zydra-notes--fold text)))

(defun zydra-notes--tags (tags)
  "TAGS (strings) as distinct non-empty Denote tags, in order."
  (seq-uniq (seq-remove #'string-empty-p (mapcar #'zydra-notes-tag tags))))

(defun zydra-notes-file-name (id title tags)
  "The org file name for a note with ID, TITLE and TAGS."
  (let ((slug (zydra-notes-slug title))
        (tags (zydra-notes--tags tags)))
    (concat id
            (if (string-empty-p slug) "" (concat "--" slug))
            (if tags (concat "__" (string-join tags "_")) "")
            ".org")))

(defun zydra-notes-parse-name (name)
  "NAME's parts as (ID SLUG TAGS EXTENSION), or nil if it's not a Denote name."
  (when (let ((case-fold-search nil)) (string-match zydra-notes-name-regexp name))
    (let ((id (match-string 1 name))
          (slug (match-string 2 name))
          (tags (match-string 3 name))
          (extension (match-string 4 name)))
      (list id slug (and tags (split-string tags "_")) extension))))

(defun zydra-notes--id (time)
  "TIME as a Denote identifier, in local time."
  (format-time-string "%Y%m%dT%H%M%S" time))

(defun zydra-notes-id-time (id)
  "The time a Denote identifier ID names (local time)."
  (encode-time (list (string-to-number (substring id 13 15)) (string-to-number (substring id 11 13))
                     (string-to-number (substring id 9 11)) (string-to-number (substring id 6 8))
                     (string-to-number (substring id 4 6)) (string-to-number (substring id 0 4))
                     nil -1 nil)))

(defun zydra-notes--front-matter (title date tags id)
  "Denote's org front matter for TITLE, DATE (a time), TAGS and ID."
  (let ((system-time-locale "C"))
    (format "#+title:      %s\n#+date:       %s\n#+filetags:   %s\n#+identifier: %s\n"
            title
            (format-time-string "[%Y-%m-%d %a %H:%M]" date)
            (if tags (concat ":" (string-join tags ":") ":") "")
            id)))

;;;; The folder

(defun zydra-notes--dir ()
  "The notes folder as a directory name, made if missing."
  (let ((dir (file-name-as-directory (expand-file-name zydra-notes-directory))))
    (make-directory dir t)
    dir))

(defun zydra-notes--plain-p (file)
  "Non-nil if FILE is a regular file and not a symbolic link."
  (and (not (file-symlink-p file)) (file-regular-p file)))

(defun zydra-notes-files ()
  "The notes' files, newest first: plain files directly in the folder
whose names are Denote names."
  (let ((dir (zydra-notes--dir)))
    (sort (seq-filter (lambda (file)
                        (and (zydra-notes-parse-name (file-name-nondirectory file))
                             (zydra-notes--plain-p file)))
                      (directory-files dir t "\\`[0-9]" t))
          (lambda (a b) (string> (file-name-nondirectory a) (file-name-nondirectory b))))))

(defun zydra-notes-file (id)
  "The file of the note with identifier ID, or nil."
  (unless (and (stringp id) (string-match-p (concat "\\`" zydra-notes-id-regexp "\\'") id))
    (error "Not a note identifier: %S" id))
  (seq-find (lambda (file) (string-prefix-p id (file-name-nondirectory file)))
            (zydra-notes-files)))

(defun zydra-notes--id-taken-p (id)
  "Non-nil if a file in the notes folder already has identifier ID."
  (directory-files (zydra-notes--dir) nil (concat "\\`" (regexp-quote id) "\\(?:[-_.@=]\\|\\'\\)") t))

(defun zydra-notes--head (file &optional bytes)
  "The first BYTES (default 4096) of FILE as text."
  (with-temp-buffer
    (insert-file-contents file nil 0 (or bytes 4096))
    (buffer-string)))

(defun zydra-notes-title (file)
  "FILE's title: its #+title: line, else its name's slug as words."
  (let ((head (zydra-notes--head file)))
    (if (string-match "^#\\+title:[ \t]*\\(.*?\\)[ \t]*$" head)
        (match-string 1 head)
      (let ((slug (nth 1 (zydra-notes-parse-name (file-name-nondirectory file)))))
        (if slug (string-replace "-" " " slug) (file-name-base file))))))

(defun zydra-notes-links (file)
  "The identifiers FILE links to, each once, in order."
  (with-temp-buffer
    (insert-file-contents file)
    (let (ids)
      (while (re-search-forward zydra-notes-link-regexp nil t)
        (push (match-string 1) ids))
      (seq-uniq (nreverse ids)))))

(defun zydra-notes-all ()
  "Every note as a plist (:id :file :title :tags :links), newest first."
  (mapcar (lambda (file)
            (let ((parts (zydra-notes-parse-name (file-name-nondirectory file))))
              (list :id (nth 0 parts) :file file :title (zydra-notes-title file)
                    :tags (nth 2 parts) :links (zydra-notes-links file))))
          (zydra-notes-files)))

(defun zydra-notes-backlinks (id &optional notes)
  "The notes (plists, from NOTES or the folder) that link to ID."
  (seq-filter (lambda (note) (and (member id (plist-get note :links))
                                  (not (equal id (plist-get note :id)))))
              (or notes (zydra-notes-all))))

;;;; Writing

(defun zydra-notes--clean-line (text)
  "TEXT on one line, trimmed."
  (string-trim (replace-regexp-in-string "[\n\r]+" " " text)))

(defun zydra-notes-create (title tags body &optional time)
  "Write a new note with TITLE, TAGS and BODY; return its file.
Its identifier is TIME (default now), one second later each time a
file already has it.  Never overwrites a file."
  (let ((title (zydra-notes--clean-line title))
        (tags (zydra-notes--tags tags))
        (time (or time (current-time)))
        (dir (zydra-notes--dir))
        (coding-system-for-write 'utf-8-unix)
        file)
    (when (string-empty-p title)
      (error "A note needs a title"))
    (while (not file)
      (let* ((id (zydra-notes--id time))
             (candidate (expand-file-name (zydra-notes-file-name id title tags) dir)))
        (unless (zydra-notes--id-taken-p id)
          (condition-case nil
              (progn
                (write-region (concat (zydra-notes--front-matter title time tags id)
                                      "\n" body
                                      (if (or (string-empty-p body) (string-suffix-p "\n" body))
                                          "" "\n"))
                              nil candidate nil 'silent nil 'excl)
                (setq file candidate))
            (file-already-exists nil)))
        (setq time (time-add time 1))))
    file))

(defun zydra-notes--edit (file function)
  "Call FUNCTION in FILE's buffer at its end, then save FILE.
Uses the buffer already visiting FILE when there is one, so the
change shows where it's open.  Refuses symbolic links and a buffer
whose unsaved edits would hide a change made on disk."
  (when (file-symlink-p file)
    (error "%s is a symbolic link" file))
  (let* ((open (get-file-buffer file))
         (buffer (or open (let ((find-file-hook nil)) (find-file-noselect file)))))
    (unwind-protect
        (with-current-buffer buffer
          (unless (verify-visited-file-modtime buffer)
            (if (buffer-modified-p)
                (error "%s changed on disk and has unsaved edits" file)
              (revert-buffer t t t)))
          (save-excursion
            (save-restriction
              (widen)
              (goto-char (point-max))
              (let ((inhibit-read-only t))
                (unless (bolp) (insert "\n"))
                (funcall function))))
          (let ((save-silently t)) (save-buffer)))
      (unless open (kill-buffer buffer)))
    file))

(defun zydra-notes-append (id text)
  "Add TEXT at the end of the note with identifier ID; return its file."
  (let ((file (or (zydra-notes-file id) (error "No note %s" id))))
    (zydra-notes--edit file (lambda ()
                              (insert text)
                              (unless (string-suffix-p "\n" text) (insert "\n"))))))

(defun zydra-notes--org-file (name)
  "The .org file NAME (a bare name or a path) directly in the notes folder.
Signals an error for anything else."
  (let* ((dir (zydra-notes--dir))
         (file (expand-file-name name dir)))
    (unless (and (string-suffix-p ".org" file)
                 (equal (file-name-directory file) dir)
                 (not (string-prefix-p "." (file-name-nondirectory file))))
      (error "Not an org file in %s: %s" dir name))
    (when (file-symlink-p file)
      (error "%s is a symbolic link" file))
    (when (and (file-exists-p file) (not (file-regular-p file)))
      (error "%s is not a file" file))
    file))

(defun zydra-notes--org-time (text)
  "TEXT (\"YYYY-MM-DD\" or \"YYYY-MM-DD HH:MM\") as an org timestamp."
  (unless (and (stringp text)
               (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\(?:[T ]\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)\\(?::[0-9]\\{2\\}\\)?\\)?\\'" text))
    (error "Not a date: %S (YYYY-MM-DD or YYYY-MM-DD HH:MM)" text))
  (let* ((part (lambda (n) (and (match-string n text) (string-to-number (match-string n text)))))
         (year (funcall part 1)) (month (funcall part 2)) (day (funcall part 3))
         (hour (funcall part 4)) (minute (funcall part 5))
         (time (encode-time (list 0 (or minute 0) (or hour 0) day month year nil -1 nil)))
         (back (decode-time time))
         (system-time-locale "C"))
    (unless (and (equal (list (decoded-time-day back) (decoded-time-month back)
                              (decoded-time-year back))
                        (list day month year))
                 (or (not hour) (and (< hour 24) (< minute 60))))
      (error "Not a date: %S" text))
    (format-time-string (if hour "<%Y-%m-%d %a %H:%M>" "<%Y-%m-%d %a>") time)))

(defun zydra-notes-ensure-org-file (name)
  "The org file NAME in the notes folder, made with a #+title: if missing."
  (let ((file (zydra-notes--org-file name)))
    (unless (file-exists-p file)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (format "#+title: %s\n\n" (capitalize (file-name-base file)))
                      nil file nil 'silent nil 'excl)))
    file))

(defun zydra-notes-add-entry (name heading &optional scheduled body)
  "Add an org entry HEADING to NAME in the notes folder; return its file.
SCHEDULED is \"YYYY-MM-DD\" or \"YYYY-MM-DD HH:MM\".  BODY's lines go
under the heading; a line starting with \"*\" gets a space before it
so it can't start a heading of its own."
  (let ((heading (zydra-notes--clean-line heading))
        (stamp (and scheduled (zydra-notes--org-time scheduled))))
    (when (string-empty-p heading)
      (error "An entry needs a heading"))
    (zydra-notes--edit
     (zydra-notes-ensure-org-file name)
     (lambda ()
       (insert "* " heading "\n")
       (when stamp (insert "SCHEDULED: " stamp "\n"))
       (when (and body (not (string-empty-p body)))
         (insert (replace-regexp-in-string "^\\*" " *" body))
         (unless (string-suffix-p "\n" body) (insert "\n")))))))

;;;; The JSON functions

(defun zydra-notes--args (json caller &rest keys)
  "JSON (an object) as an alist, after checking it.
KEYS are (NAME TYPE REQUIRED) with TYPE `string' or `strings'.
CALLER names the function in errors."
  (let ((object (condition-case nil
                    (json-parse-string json :object-type 'alist :array-type 'list
                                       :null-object nil :false-object nil)
                  (error (error "%s: not JSON: %S" caller json)))))
    (unless (and (listp object) (seq-every-p #'consp object))
      (error "%s: expected a JSON object" caller))
    (dolist (key keys)
      (pcase-let* ((`(,name ,type ,required) key)
                   (value (alist-get name object)))
        (cond ((null value)
               (when required (error "%s: %s is missing" caller name)))
              ((eq type 'string)
               (unless (stringp value) (error "%s: %s must be a string" caller name)))
              ((eq type 'strings)
               (unless (and (listp value) (seq-every-p #'stringp value))
                 (error "%s: %s must be a list of strings" caller name))))))
    object))

(defun zydra-notes--answer (file)
  "The JSON answer {\"file\": FILE}, pure ASCII."
  (zydra-context--ascii (json-serialize (list :file file))))

;;;###autoload
(defun zydra-note-create (json)
  "Make a note from JSON {title, tags?, body}; answer {\"file\": PATH}."
  (let-alist (zydra-notes--args json "zydra-note-create"
                                '(title string t) '(tags strings nil) '(body string nil))
    (zydra-notes--answer (zydra-notes-create .title .tags (or .body "")))))

;;;###autoload
(defun zydra-note-append (json)
  "Add JSON's text to the note with JSON's id; answer {\"file\": PATH}."
  (let-alist (zydra-notes--args json "zydra-note-append" '(id string t) '(text string t))
    (zydra-notes--answer (zydra-notes-append .id .text))))

;;;###autoload
(defun zydra-org-add-entry (json)
  "Add an org entry from JSON {file, heading, scheduled?, body?}.
Answers {\"file\": PATH}."
  (let-alist (zydra-notes--args json "zydra-org-add-entry"
                                '(file string t) '(heading string t)
                                '(scheduled string nil) '(body string nil))
    (zydra-notes--answer (zydra-notes-add-entry .file .heading .scheduled .body))))

;;;###autoload
(defun zydra-notes-ping ()
  "Answer t: the daemon is up and writes the notes folder."
  t)

(provide 'zydra-notes)
;;; zydra-notes.el ends here
