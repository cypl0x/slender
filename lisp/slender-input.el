;;; slender-input.el --- Unicode input for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A Quail input method built from the abbreviation table shipped with vscode-lean4.  `\'
;; is the leader.  Entries with `$CURSOR' place point inside the expansion.

;;; Code:

(require 'cl-lib)
(require 'quail)

(defconst slender-input--table
  (let ((file (expand-file-name "abbreviations.json"
                                (file-name-directory (or load-file-name buffer-file-name)))))
    (with-temp-buffer
      (insert-file-contents file)
      (json-parse-buffer :object-type 'alist)))
  "Abbreviation to expansion alist.")

(quail-define-package "Lean" "UTF-8" "∀" t
                      "Lean input method: type \\ then an abbreviation."
                      nil t nil nil nil nil nil nil nil nil t)

(dolist (entry slender-input--table)
  (let ((key (symbol-name (car entry)))
        (val (string-replace "$CURSOR" "" (cdr entry))))
    (quail-defrule (concat "\\" key) (vector val))))

(defun slender-input-show (string)
  "Show how to type STRING, default the character at point."
  (interactive (list (char-to-string (char-after))))
  (let ((keys (cl-loop for (k . v) in slender-input--table
                       when (equal v string) collect (concat "\\" (symbol-name k)))))
    (message "%s" (if keys (string-join keys "  ") "no abbreviation"))))

(provide 'slender-input)
;;; slender-input.el ends here
