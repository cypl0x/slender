;;; standalone.el --- a lone Lean file must work, with no Lake and no Lake variables  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

(add-to-list 'load-path (expand-file-name "lisp"))
(setq slender-server-command (list (expand-file-name ".lake/build/bin/slender") "serve"))
(require 'slender)

(with-current-buffer (find-file-noselect (pop command-line-args-left))
  (let ((end (+ (float-time) 30)))
    (while (and (< (float-time) end)
                (not (cl-find-if (lambda (d) (equal (string-trim (plist-get d :message)) "1"))
                                 slender-diag--items)))
      (accept-process-output nil 0.05)))
  (dolist (d slender-diag--items)
    (princ (format "%s: %s\n" (plist-get d :severity)
                   (truncate-string-to-width (plist-get d :message) 120))))
  (kill-emacs (if (cl-find-if (lambda (d) (equal (string-trim (plist-get d :message)) "1"))
                              slender-diag--items)
                  0 1)))
