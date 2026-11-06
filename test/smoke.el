;;; smoke.el --- headless end-to-end check against a real server  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

(setq load-prefer-newer t)
(add-to-list 'load-path (expand-file-name "lisp" (file-name-directory
                                                 (directory-file-name
                                                  (file-name-directory load-file-name)))))
(require 'slender)

(defun smoke-wait (pred timeout)
  (let ((end (+ (float-time) timeout)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(add-hook 'slender-notification-functions
          (lambda (_conn method params)
            (when (equal method "textDocument/publishDiagnostics")
              (cl-loop for d across (plist-get params :diagnostics)
                       do (princ (format "  diag: %s\n" (truncate-string-to-width
                                                         (plist-get d :message) 400)))))))

(defun smoke-run (file command)
  (let ((slender-server-command command) (t0 (float-time)))
    (with-current-buffer (find-file-noselect file)
      (font-lock-mode 1)
      (smoke-wait (lambda () (and slender-tok-stats (not slender-tok--stale)
                                  (> (plist-get slender-tok-stats :tokens) 3)))
                  8)
      (princ (format "%s: first tokens %.0f ms %S\n" (car command)
                     (* 1000 (- (float-time) t0)) slender-tok-stats))
      (smoke-wait (lambda () nil) 4)
      (princ (format "  settled %S\n" slender-tok-stats))
      (dolist (e (seq-take (reverse (slender-conn-log slender--conn)) 30))
        (princ (format "  %.3f %s %s %s\n" (- (nth 0 e) t0) (nth 1 e) (nth 2 e) (or (nth 3 e) ""))))
      (let ((n 0) (types nil))
        (cl-loop for line across slender-tok--lines
                 do (dolist (tok line) (cl-incf n)
                            (cl-pushnew (cddr tok) types :test #'equal)))
        (princ (format "  tokens %d distinct %S\n" n types)))
      (let ((i 0))
        (cl-loop for line across slender-tok--lines
                 do (when line
                      (princ (format "  L%d %S\n" (cl-incf i)
                                     (mapcar (lambda (tok) (cons (car tok) (cddr tok))) line))))
                 ))
      (with-current-buffer (buffer-name (get-buffer " *slender-stderr*"))
        (princ (buffer-substring-no-properties (point-min) (min (point-max) 1500))))
      (let ((proc (slender-conn-process slender--conn)))
        (kill-buffer)
        (delete-process proc)
        (clrhash slender--connections)))))

(dolist (arg command-line-args-left)
  (smoke-run (expand-file-name "test/sample.lean") (split-string arg " ")))
(setq command-line-args-left nil)
