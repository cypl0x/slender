;;; lang/lean/autoload.el -*- lexical-binding: t; -*-
;; Copyright (c) 2014-2026 Henrik Lissner, 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT
;;;###if (modulep! +slender)

;;;###autoload
(defun +lean/definition (&rest _)
  "Lookup handler: jump to the definition at point through the server."
  (interactive)
  (if (bound-and-true-p slender--attached)
      (call-interactively #'xref-find-definitions)
    'deferred))

;;;###autoload
(defun +lean/references (&rest _)
  "Lookup handler: list uses of the symbol at point."
  (interactive)
  (if (bound-and-true-p slender--attached)
      (call-interactively #'xref-find-references)
    'deferred))

;;;###autoload
(defun +lean/documentation (&rest _)
  "Lookup handler: hover for the symbol at point, in a popup."
  (interactive)
  (if (bound-and-true-p slender--attached)
      (progn (eldoc-print-current-symbol-info t) (eldoc-doc-buffer t) t)
    'deferred))

;;;###autoload
(defun +lean/eval-region (beg end)
  "Evaluate BEG..END in the environment at point, for the evil `gr' operator."
  (interactive "r")
  (slender-eval (buffer-substring-no-properties beg end)))

;;;###autoload
(defun +lean/fix-or-return ()
  "On a line with an error, fix it.  Elsewhere, RET as usual."
  (interactive)
  (if (and (bound-and-true-p slender--attached) (slender-error-on-line-p))
      (call-interactively #'slender-fix)
    (call-interactively #'evil-ret)))

;;;###autoload
(defun +lean/search ()
  "Search theorems, live with Consult when it is available."
  (interactive)
  (require 'slender-consult)
  (if (modulep! :completion vertico)
      (slender-consult-query)
    (call-interactively #'slender-query)))

;;;###autoload
(defun +lean/insert-header ()
  "File template: the namespace of a new Lean file, from its path in the project."
  (let* ((root (or (doom-project-root) default-directory))
         (module (string-replace
                  "/" "."
                  (file-name-sans-extension
                   (file-relative-name buffer-file-name root)))))
    (insert "namespace " module "\n\n\n\nend " module "\n")
    (goto-char (point-min))
    (forward-line 2)))

;;;###autoload
(defun +lean--declaration-bounds (inner)
  "Return (BEG END) of the declaration at point, its body when INNER."
  (save-excursion
    (end-of-line)
    (slender-beginning-of-defun)
    (let ((beg (point)))
      (unless inner
        ;; A docstring belongs to the declaration below it.
        (save-excursion
          (forward-line -1)
          (when (looking-at-p ".*-/[ \t]*$")
            (when (re-search-backward "^/--" nil t)
              (setq beg (point))))))
      (let ((body (and inner (save-excursion
                               (when (re-search-forward ":=\\|\\_<where\\_>" nil t)
                                 (skip-chars-forward " \t\n")
                                 (point))))))
        (slender-end-of-defun)
        (skip-chars-backward " \t\n")
        (list (or body beg) (point))))))
