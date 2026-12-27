;;; slender-consult.el --- theorem search with Consult, Embark, Marginalia  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Everything else in slender goes through standard Emacs interfaces and needs no glue:
;; Vertico through `completing-read', Corfu through `completion-at-point-functions',
;; consult-flymake, consult-imenu and consult-xref through their backends.  This file
;; adds what has no standard interface.  It works without Consult too: `slender-query'
;; uses plain `completing-read'.

;;; Code:

(require 'cl-lib)
(require 'slender-panel)

(declare-function consult--read "consult")
(declare-function consult--dynamic-collection "consult")
(defvar embark-keymap-alist)
(defvar embark-general-map)
(defvar marginalia-annotators)

(defcustom slender-query-timeout 15
  "Seconds to wait for the answer to a theorem search.  Any key ends the wait."
  :type 'number :group 'slender)

(defvar slender-query--error nil "Why the last search gave no answer, or nil.")

(defun slender-query--say (why)
  "Show WHY there is no answer, and keep it for the command."
  (setq slender-query--error why)
  (message "slender-query: %s" why))

(defun slender-query--hits (query)
  "Return candidates for QUERY, tagged with their data."
  (slender-require-server)
  (setq slender-query--error nil)
  (let* ((done nil) (hits nil) (pos (slender-doc-position)))
    (slender-rpc-call "Slender.query" (list :query query :position pos) pos
                      (lambda (r) (setq hits r done t))
                      (lambda (e)
                        (setq done t)
                        (slender-query--say (plist-get e :message))))
    (let ((deadline (+ (float-time) slender-query-timeout)))
      (while (and (not done) (not (input-pending-p)) (< (float-time) deadline))
        (accept-process-output nil 0.01))
      (when (and (not done) (>= (float-time) deadline))
        (slender-query--say (format "no answer in %s s, see `slender-query-timeout'"
                                    slender-query-timeout))))
    (cl-map 'list
            (lambda (h)
              (propertize (plist-get h :name) 'slender-hit h))
            hits)))

(defun slender-query--annotate (cand)
  "Return the type of CAND for display."
  (when-let* ((h (get-text-property 0 'slender-hit cand)))
    (concat " : " (replace-regexp-in-string "[ \n]+" " " (plist-get h :type)))))

(defun slender-query--insert (cand)
  "Insert CAND at point in the source."
  (insert cand))

;;;###autoload
(defun slender-query (query)
  "Search the environment for QUERY and insert the chosen constant.
Terms are comma separated and must all hold; `-' before one excludes.
 Nat.add, comm      constants and parts of names
 _ * (_ + _)        a pattern found in the type, ?a being a named hole
 ⊢ _ < _            a pattern for the conclusion
 : Nat → Nat → Bool the whole type, implicit arguments aside
 :simp              simp lemmas
 :intro :solves     what applies to the goal at point, or finishes it
 :elim :dest        what takes a hypothesis apart, or follows from one"
  (interactive "sFind theorem: ")
  (let* ((hits (slender-query--hits query))
         (completion-extra-properties
          (list :annotation-function #'slender-query--annotate)))
    (unless hits (user-error "%s" (or slender-query--error "Nothing found")))
    (slender-query--insert
     (completing-read "Constant: "
                      (lambda (s p a)
                        (if (eq a 'metadata)
                            '(metadata (category . lean-symbol)
                                       (display-sort-function . identity))
                          (complete-with-action a hits s p)))
                      nil t))))

;;;###autoload
(defun slender-consult-query ()
  "Search the environment as you type, with Consult."
  (interactive)
  (require 'consult)
  (slender-require-server)
  (let ((source (current-buffer)))
    (insert
     (consult--read
      (consult--dynamic-collection
       (lambda (input)
         (when (> (length input) 2)
           (with-current-buffer source (slender-query--hits input)))))
      :prompt "Lean constant: "
      :category 'lean-symbol
      :annotate #'slender-query--annotate
      :require-match t
      :sort nil))))

(with-eval-after-load 'marginalia
  (add-to-list 'marginalia-annotators
               '(lean-symbol slender-query--annotate builtin none)))

(with-eval-after-load 'embark
  (defvar-keymap slender-embark-symbol-map
    :doc "Embark actions on a Lean constant."
    :parent embark-general-map
    "i" #'insert
    "d" #'xref-find-definitions)
  (add-to-list 'embark-keymap-alist '(lean-symbol . slender-embark-symbol-map)))

(provide 'slender-consult)
;;; slender-consult.el ends here
