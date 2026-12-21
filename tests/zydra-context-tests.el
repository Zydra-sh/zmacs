;;; zydra-context-tests.el --- Tests for zydra-context  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; emacs -Q --batch -L nix/zpkm-emacs -l zydra-context-tests -f ert-run-tests-batch-and-exit
;;
;; The first tests call `zydra-context' in this Emacs.  The daemon test does
;; what the desktop does: a daemon, `emacsclient -t' frames in ptys, keys
;; typed into them, and `emacsclient --eval' reading the context back, parsed
;; the way the desktop parses it.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'zydra-context)

(defun zydra-context-tests--unquote (printed)
  "PRINTED (a string as Lisp prints it) undone the way the desktop does it.
Drop the quotes, then \\\" becomes \" and \\\\ becomes \\; any other
backslash or a raw newline inside fails the test."
  (should (string-match-p "\\`\"\\(?:[^\"\\\\\n]\\|\\\\[\"\\\\]\\)*\"\\'" printed))
  (replace-regexp-in-string "\\\\\\([\"\\\\]\\)" "\\1"
                            (substring printed 1 -1) t))

(defun zydra-context-tests--parse (json)
  "JSON (a `zydra-context' answer) as an alist, after checking its form."
  (should (stringp json))
  (should (string-match-p "\\`[[:ascii:]]*\\'" json))
  (should-not (string-search "\n" json))
  ;; What emacsclient --eval prints is what the desktop reads back, either by
  ;; undoing the two escapes or as a JSON string literal.
  (let ((printed (string-trim-right (with-output-to-string (pp json)))))
    (should (equal (zydra-context-tests--unquote printed) json))
    (should (equal (json-parse-string (concat "[" printed "]")) (vector json))))
  (let ((object (json-parse-string json :object-type 'alist :null-object nil)))
    (should (equal (mapcar #'car object) '(file mode line region)))
    object))

(defmacro zydra-context-tests--with-file (name text &rest body)
  "Visit a new file NAME holding TEXT in the selected window, then BODY."
  (declare (indent 2))
  `(let* ((dir (make-temp-file "zydra-context" t))
          (file (expand-file-name ,name dir)))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,text))
           (switch-to-buffer (find-file-noselect file))
           (goto-char (point-min))
           (deactivate-mark)
           ,@body)
       (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
       (delete-directory dir t))))

(ert-deftest zydra-context-file-mode-line ()
  (zydra-context-tests--with-file "note.org" "#+title: Note\n\n* Plans\nbook a table\n"
    (forward-line 3)
    (forward-char 4)
    (should (equal (zydra-context-tests--parse (zydra-context))
                   `((file . ,file) (mode . "org-mode") (line . 4) (region))))))

(ert-deftest zydra-context-region ()
  (zydra-context-tests--with-file "a.txt" "one\ntwo three\nfour\n"
    (let ((transient-mark-mode t))
      (forward-line 1)
      (push-mark (point) t t)
      (forward-char 7)
      (should (equal (alist-get 'region (zydra-context-tests--parse (zydra-context)))
                     "two thr"))
      (should (equal (alist-get 'line (zydra-context-tests--parse (zydra-context))) 2))
      ;; Mark after point.
      (exchange-point-and-mark)
      (should (equal (alist-get 'region (zydra-context-tests--parse (zydra-context)))
                     "two thr"))
      ;; An empty or inactive region is none.
      (set-mark (point))
      (should-not (alist-get 'region (zydra-context-tests--parse (zydra-context))))
      (forward-char 2)
      (deactivate-mark)
      (should-not (alist-get 'region (zydra-context-tests--parse (zydra-context)))))))

(ert-deftest zydra-context-no-file ()
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "x\ny\n")
    (should (equal (zydra-context-tests--parse (zydra-context))
                   '((file) (mode . "fundamental-mode") (line . 3) (region))))))

(ert-deftest zydra-context-escapes ()
  ;; Quotes, backslashes, control characters and non-ASCII (one outside the
  ;; BMP) come back exactly, through a pure-ASCII string.
  (let ((text "say \"hi\" \\ C:\\path\ttab\nnew é 日本 😀"))
    (zydra-context-tests--with-file "ü \"odd\".txt" text
      (let ((transient-mark-mode t))
        (push-mark (point) t t)
        (goto-char (point-max))
        (let ((context (zydra-context-tests--parse (zydra-context))))
          (should (equal (alist-get 'region context) text))
          (should (equal (alist-get 'file context) file)))))))

(ert-deftest zydra-context-raw-bytes ()
  ;; A buffer holding bytes that are not UTF-8 still answers.
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert "a" (decode-coding-string "\377\376" 'utf-8) "b")
    (let ((transient-mark-mode t))
      (push-mark (point-min) t t)
      (should (equal (alist-get 'region (zydra-context-tests--parse (zydra-context)))
                     "a\uFFFD\uFFFDb")))))

(ert-deftest zydra-context-region-capped ()
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (insert (make-string 20000 ?x))
    (let ((transient-mark-mode t))
      (push-mark (point-min) t t)
      (should (equal (length (alist-get 'region (zydra-context-tests--parse (zydra-context))))
                     16384)))))

(ert-deftest zydra-context-line-ignores-narrowing ()
  (zydra-context-tests--with-file "n.org" "a\nb\nc\nd\ne\n"
    (forward-line 2)
    (narrow-to-region (point) (point-max))
    (forward-line 1)
    (should (equal (alist-get 'line (zydra-context-tests--parse (zydra-context))) 4))))

(ert-deftest zydra-context-window-and-frame ()
  (zydra-context-tests--with-file "w.txt" "1\n2\n3\n"
    (forward-line 2)
    (let ((here (zydra-context)))
      (should (equal (zydra-context (selected-window)) here))
      (should (equal (zydra-context (selected-frame)) here)))))

(ert-deftest zydra-context-unknown-terminal ()
  (should (equal (should-error (zydra-context "/dev/pts/99999"))
                 '(error "zydra-context: no Emacs frame on /dev/pts/99999"))))

;;; The daemon, as the desktop meets it.

(defconst zydra-context-tests--dir
  (expand-file-name (file-name-directory (or load-file-name buffer-file-name))))

(defun zydra-context-tests--run (program &rest args)
  "Run PROGRAM with ARGS to its end; (EXIT-CODE . OUTPUT).
Keeps reading every other process meanwhile, so the ptys never fill up."
  (let* ((buffer (generate-new-buffer " *zydra-context-run*"))
         (process (make-process :name "zydra-context-run" :buffer buffer
                                :command (cons program args)
                                :connection-type 'pipe :noquery t :sentinel #'ignore))
         (deadline (+ (float-time) 30)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (when (process-live-p process)
      (delete-process process)
      (error "%s %S did not finish" program args))
    (prog1 (cons (process-exit-status process)
                 (with-current-buffer buffer (buffer-string)))
      (kill-buffer buffer))))

(defun zydra-context-tests--pump (seconds)
  "Read every process's output for SECONDS."
  (let ((deadline (+ (float-time) seconds)))
    (while (< (float-time) deadline)
      (accept-process-output nil 0.05))))

(ert-deftest zydra-context-daemon-frames ()
  (let* ((dir (make-temp-file "zydra-context-daemon" t))
         (default-directory (file-name-as-directory dir))
         (socket (expand-file-name "s" dir))
         (emacs (expand-file-name invocation-name invocation-directory))
         (client (expand-file-name "emacsclient" invocation-directory))
         (note (expand-file-name "note.org" dir))
         (plain (expand-file-name "plain.txt" dir))
         (process-environment (append (list (concat "HOME=" dir) "TERM=xterm-256color")
                                      process-environment))
         frames)
    (with-temp-file note
      (insert "#+title: Note\nline two\nline three\nline four é \"quoted\"\nline five\n"))
    (with-temp-file plain (insert "plain\n"))
    (unwind-protect
        (progn
          (should (equal (car (zydra-context-tests--run
                               emacs "-Q" (concat "--daemon=" socket)
                               "-L" zydra-context-tests--dir "-l" "zydra-context"))
                         0))
          (cl-flet*
              ((open (file &rest args)
                 (let ((frame (make-process
                               :name "zydra-context-frame" :buffer nil :noquery t
                               :connection-type 'pty
                               :command `(,client "-s" ,socket "-t" ,@args ,file))))
                   (set-process-window-size frame 24 80)
                   (push frame frames)
                   frame))
               (ask (tty)
                 (zydra-context-tests--run
                  client "-s" socket "--eval" (format "(zydra-context %S)" tty)))
               (context (tty)
                 (let ((answer (ask tty)))
                   (should (equal (car answer) 0))
                   (zydra-context-tests--parse
                    (zydra-context-tests--unquote (string-trim-right (cdr answer))))))
               (wait-for (probe want)
                 ;; Frames show up, and keys land, a moment after they're sent.
                 (let ((deadline (+ (float-time) 20)) seen)
                   (while (and (not (equal (setq seen (funcall probe)) want))
                               (< (float-time) deadline))
                     (zydra-context-tests--pump 0.2))
                   (should (equal seen want))))
               (settled (tty)
                 (and (equal (car (ask tty)) 0) (context tty))))
            ;; The plain file first: keys go to the frame opened last (in a
            ;; daemon from emacs -Q, keys typed on an older frame's pty ran in
            ;; the newest frame; that is Emacs, not zydra-context).
            (let* ((other-tty (process-tty-name (open plain)))
                   (_ (wait-for (lambda () (settled other-tty))
                                `((file . ,plain) (mode . "text-mode") (line . 1) (region))))
                   (typed (open note "+3"))
                   (typed-tty (process-tty-name typed)))
              (wait-for (lambda () (settled typed-tty))
                        `((file . ,note) (mode . "org-mode") (line . 3) (region)))
              ;; Down a line, then select to its end: C-n, C-SPC (a NUL), C-e.
              (process-send-string typed "\C-n\0\C-e")
              (wait-for (lambda () (settled typed-tty))
                        `((file . ,note) (mode . "org-mode") (line . 4)
                          (region . "line four é \"quoted\"")))
              ;; The other terminal's frame is untouched.
              (should (equal (context other-tty)
                             `((file . ,plain) (mode . "text-mode") (line . 1) (region))))
              ;; No frame on a terminal: emacsclient fails, with the reason.
              (let ((answer (ask "/dev/pts/99999")))
                (should-not (equal (car answer) 0))
                (should (string-search "no Emacs frame on /dev/pts/99999" (cdr answer)))))))
      (ignore-errors (zydra-context-tests--run client "-s" socket "--eval" "(kill-emacs)"))
      (mapc #'delete-process frames)
      (delete-directory dir t))))

(provide 'zydra-context-tests)
;;; zydra-context-tests.el ends here
