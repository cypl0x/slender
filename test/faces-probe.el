;;; faces-probe.el --- resolved colours of token faces under a theme  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later
(add-to-list 'load-path (expand-file-name "lisp"))
(require 'slender)
(load-theme 'modus-vivendi t)
(dolist (f '(font-lock-type-face slender-type slender-struct slender-theorem slender-function
             slender-number slender-operator slender-tactic slender-enum-member slender-class
             slender-mod-declaration slender-parameter slender-variable))
  (princ (format "%-26s fg=%s weight=%s\n" f (face-attribute f :foreground nil t)
                 (face-attribute f :weight nil t))))
