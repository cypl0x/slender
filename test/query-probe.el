;;; query-probe.el --- headless check of the Slender.query RPC  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later
(setq load-prefer-newer t)
(add-to-list 'load-path (expand-file-name "lisp"))
(setq slender-server-command (list (expand-file-name ".lake/build/bin/slender") "serve"))
(require 'slender)
(require 'slender-consult)
(with-current-buffer (find-file-noselect "test/sample.lean")
  (let ((end (+ (float-time) 15)))
    (while (and (< (float-time) end) (or (not slender-tok-stats) slender-progress))
      (accept-process-output nil 0.05)))
  (goto-char (point-max))
  (let ((t0 (float-time)) (hits (slender-query--hits "Nat.add, comm")))
    (princ (format "%d hits in %.0f ms\n" (length hits) (* 1000 (- (float-time) t0))))
    (dolist (h (seq-take hits 5))
      (princ (format "  %s%s\n" h (slender-query--annotate h)))))
  (dolist (e (seq-take (slender-conn-log slender--conn) 3))
    (princ (format "%S\n" (cdr e)))))
