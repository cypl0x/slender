;;; load-probe.el --- what does loading slender cost?  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later
(add-to-list 'load-path (expand-file-name "lisp"))
(dolist (f '(slender-rpc slender-doc slender-tokens))
  (let ((t0 (float-time))) (require f)
       (princ (format "%-18s %6.1f ms\n" f (* 1000 (- (float-time) t0))))))
(dolist (f '(flymake eldoc xref imenu slender-diag slender-nav slender-panel slender-input))
  (let ((t0 (float-time))) (require f)
       (princ (format "%-18s %6.1f ms\n" f (* 1000 (- (float-time) t0))))))
