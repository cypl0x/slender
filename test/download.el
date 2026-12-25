;;; download.el --- a new user meets the archive of a release  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;; Arguments: a Lean file, and the directory holding the archive with its sum, or the word
;; "released" to get both from GitHub.  Nothing is set up but Lean on the PATH.  The offer
;; has to be made, the archive checked and unpacked, and its server has to take over from
;; Lean's own and answer.

(add-to-list 'load-path (expand-file-name "lisp"))
(require 'slender)

(defvar download-dir nil)

(defun download-wait (what seconds test)
  "Wait up to SECONDS for TEST, and end with an error naming WHAT when it fails."
  (let ((end (+ (float-time) seconds)) (start (float-time)))
    (while (not (funcall test))
      (when (> (float-time) end)
        (message "✗ %s: not within %d s" what seconds)
        (message "%s" (with-current-buffer "*Messages*" (buffer-string)))
        (kill-emacs 1))
      (accept-process-output nil 0.05)
      (when (get-buffer "one.lean") (with-current-buffer "one.lean" (font-lock-ensure))))
    (message "✓ %s (%.1f s)" what (- (float-time) start))))

(defun download-local (url then)
  "Stand in for GitHub: call THEN with the file that URL names."
  (message "asked for %s" url)
  (funcall then (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally
                   (expand-file-name (file-name-nondirectory url) download-dir))
                  (buffer-string))))

(let ((file (pop command-line-args-left))
      (from (pop command-line-args-left)))
  (unless (equal from "released")
    (setq download-dir (expand-file-name from))
    (advice-add 'slender-download--fetch :override #'download-local))
  (when (executable-find slender-program)
    (message "✗ there is a slender on the PATH already")
    (kill-emacs 1))
  ;; A batch Emacs is never asked, so this one says that it is none.
  (setq noninteractive nil slender-download-server t)
  (with-current-buffer (find-file-noselect file)
    (setq noninteractive t)
    (message "meanwhile: %S" (slender--server-command (slender--root)))
    (download-wait "the server is downloaded, checked and unpacked" 300
                   (lambda () (and (not slender-download--running) (slender-download-program))))
    (download-wait "it runs" 60
                   (lambda ()
                     (and slender--conn slender--attached
                          (equal (process-command (slender-conn-process slender--conn))
                                 (list (slender-download-program) "serve")))))
    (download-wait "it evaluates the file" 90
                   (lambda ()
                     (cl-some (lambda (d) (equal (string-trim (plist-get d :message)) "42"))
                              slender-diag--items)))
    (download-wait "it has what only slender has" 30 #'slender-server-p)
    (when slender-rpc-errors
      (message "✗ handler errors: %S" slender-rpc-errors)
      (kill-emacs 1))))
