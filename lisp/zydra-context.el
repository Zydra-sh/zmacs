;;; zydra-context.el --- What an Emacs view shows, for Zydra's prompt box  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; When you press Enter in the prompt box of an Emacs view window, the desktop
;; asks the daemon what that window shows (ZPKM spec v2, sections 4.6 and 6):
;;
;;   emacsclient -s zydra --eval '(zydra-context "/dev/pts/3")'
;;
;; The argument is the terminal that the window's `emacsclient -t' draws in
;; (the window's pty).  The answer is one JSON object as a string:
;;
;;   {"file": PATH|null, "mode": "org-mode", "line": N, "region": TEXT|null}
;;
;; for the selected Emacs window of the frame shown on that terminal: the
;; buffer's file, its major mode, point's line (1-based, ignoring narrowing)
;; and the active region's text, at most `zydra-context-region-limit'
;; characters.
;;
;; emacsclient prints the string as Lisp does: in double quotes, with \" and
;; \\ escaped.  The JSON is pure ASCII (other characters as \uXXXX) and has no
;; raw newlines, so those are the only escapes: a reader drops the quotes and
;; turns \" into " and \\ into \.  The printed form is also a JSON string
;; literal, so a JSON parser can read it twice instead.  With no frame on
;; the terminal the call fails, and emacsclient prints "*ERROR*: ..." and
;; exits 1.

;;; Code:

(require 'seq)

(defconst zydra-context-region-limit 16384
  "Most characters of the region that `zydra-context' sends.
The same cap as a terminal window's context, 16 KB.")

(defun zydra-context--frame (tty)
  "The frame shown on the terminal whose file is TTY, or nil."
  (let ((terminal (seq-find (lambda (term)
                              (and (eq (terminal-live-p term) t)
                                   (equal (terminal-name term) tty)))
                            (terminal-list))))
    (and terminal (tty-top-frame terminal))))

(defun zydra-context--window (frame)
  "FRAME's selected window, or its last used one while in the minibuffer."
  (let ((window (frame-selected-window frame)))
    (if (window-minibuffer-p window)
        (or (get-mru-window frame) (frame-first-window frame))
      window)))

(defun zydra-context--unicode (text)
  "TEXT with raw bytes and lone surrogates as U+FFFD, which JSON can carry."
  (apply #'string
         (mapcar (lambda (char)
                   (if (or (> char #x10FFFF) (<= #xD800 char #xDFFF)) #xFFFD char))
                 text)))

(defun zydra-context--ascii (json)
  "JSON (UTF-8 bytes) with every non-ASCII character as a \\u escape."
  (replace-regexp-in-string
   "[^[:ascii:]]"
   (lambda (match)
     (let ((char (aref match 0)))
       (if (< char #x10000)
           (format "\\u%04x" char)
         (let ((high (+ #xD800 (ash (- char #x10000) -10)))
               (low (+ #xDC00 (logand (- char #x10000) #x3FF))))
           (format "\\u%04x\\u%04x" high low)))))
   (decode-coding-string json 'utf-8)
   t t))

(defun zydra-context--json (window)
  "The context JSON for WINDOW."
  (let ((point (window-point window)))
    (with-current-buffer (window-buffer window)
      (let* ((mark (and transient-mark-mode mark-active (mark t)))
             (region (and mark (/= mark point)
                          (buffer-substring-no-properties
                           (min mark point)
                           (min (max mark point)
                                (+ (min mark point) zydra-context-region-limit))))))
        (zydra-context--ascii
         (json-serialize
          (list :file (or buffer-file-name :null)
                :mode (symbol-name major-mode)
                :line (line-number-at-pos point t)
                :region (if region (zydra-context--unicode region) :null))))))))

;;;###autoload
(defun zydra-context (&optional where)
  "What an Emacs window shows, as a JSON string for Zydra's prompt box.
WHERE is the file name of the terminal an `emacsclient -t' frame
draws in (\"/dev/pts/3\"), a frame or a window; nil means the
selected frame.  For a terminal or frame, the frame's selected
window counts.  Signals an error when no frame is on that terminal."
  (zydra-context--json
   (cond ((windowp where) where)
         ((framep where) (zydra-context--window where))
         ((stringp where)
          (zydra-context--window
           (or (zydra-context--frame where)
               (error "zydra-context: no Emacs frame on %s" where))))
         (t (zydra-context--window (selected-frame))))))

(provide 'zydra-context)
;;; zydra-context.el ends here
