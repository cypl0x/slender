;;; tok-time.el --- cost of a token request on a checked file  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;; emacs --batch -l test/tok-time.el BINARY FILE
(setq load-prefer-newer t)
(add-to-list 'load-path (expand-file-name "lisp"))
(setq slender-server-command (list (pop command-line-args-left) "serve"))
(require 'slender)

(defvar tok-file (pop command-line-args-left))

(defun tok-wait (seconds)
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end) (accept-process-output nil 0.02))))

(defun tok-checked ()
  (let ((end (+ (float-time) 200)))
    (while (and (not slender-progress) (< (float-time) (- end 190)))
      (accept-process-output nil 0.05))
    (while (and slender-progress (< (float-time) end))
      (accept-process-output nil 0.05))
    (tok-wait 0.5)))

(defun tok-full ()
  "Return milliseconds of one full token request and its token count."
  (let* ((t0 (float-time))
         (r (slender-rpc-request-sync
             slender--conn "textDocument/semanticTokens/full"
             (list :textDocument (list :uri slender--uri)) 30)))
    (cons (* 1000 (- (float-time) t0)) (/ (length (plist-get r :data)) 5))))

(with-current-buffer (find-file-noselect tok-file)
  (tok-checked)
  (princ (format "mode %s attached %s uri %s size %d diags %S\n" major-mode slender--attached slender--uri (buffer-size)
                 (mapcar (lambda (d) (truncate-string-to-width (plist-get d :message) 90)) (seq-take slender-diag--items 2))))
  (let ((runs (mapcar (lambda (_) (tok-full)) (number-sequence 1 8))))
    (princ (format "tokens %d, ms: %s\n" (cdar runs)
                   (mapconcat (lambda (r) (format "%.0f" (car r))) runs " "))))
  ;; An edit near the end leaves almost all commands unchanged.
  (goto-char (point-max))
  (forward-line -3)
  (insert " ")
  (tok-checked)
  (let ((runs (mapcar (lambda (_) (tok-full)) (number-sequence 1 4))))
    (princ (format "after edit: tokens %d, ms: %s\n" (cdar runs)
                   (mapconcat (lambda (r) (format "%.0f" (car r))) runs " "))))
  (set-buffer-modified-p nil))
(kill-emacs 0)
