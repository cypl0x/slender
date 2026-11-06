;;; slender-proof.el --- proof tree, lemma extraction, mismatch diffs  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Three aids known from the Coq world, built on data Lean already has:
;; `slender-proof-tree' shows the tactics of a declaration and how each moves the goal
;; count, `slender-extract-lemma' turns the goal at point into a lemma, and type
;; mismatches in the panel get their differing parts marked.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'slender-panel)

(defvar slender--top-level)

;;; Proof tree

(defface slender-tree-closed '((t :inherit success)) "Tactic closing a goal." :group 'slender-faces)
(defface slender-tree-opened '((t :inherit warning)) "Tactic adding goals." :group 'slender-faces)

(defun slender-proof-tree--insert (steps source)
  "Insert STEPS of the proof in buffer SOURCE."
  (cl-loop
   for s across steps do
   (let* ((before (plist-get s :goalsBefore))
          (after (plist-get s :goalsAfter))
          (pos (with-current-buffer source
                 (slender-doc-pos (list :line (plist-get s :line)
                                        :character (plist-get s :character)))))
          (mark (cond ((< after before) (propertize "✓" 'face 'slender-tree-closed))
                      ((> after before) (propertize "+" 'face 'slender-tree-opened))
                      (t "·"))))
     (insert (make-string (* 2 (plist-get s :depth)) ?\s) mark " ")
     (insert-text-button (plist-get s :text)
                         'action (lambda (_)
                                   (pop-to-buffer source)
                                   (goto-char pos))
                         'follow-link t)
     (insert (format "  [%d → %d]\n" before after)))))

(defun slender-proof-tree ()
  "Show the tactics of the declaration at point and their effect on the goals."
  (interactive)
  (let ((source (current-buffer)) (pos (slender-doc-position)))
    (slender-doc-flush)
    (slender-rpc-call
     "Slender.proofTree" (list :position pos) pos
     (lambda (steps)
       (with-current-buffer (get-buffer-create "*slender-tree*")
         (let ((inhibit-read-only t))
           (erase-buffer)
           (slender-proof-tree--insert steps source)
           (goto-char (point-min)))
         (special-mode)
         (display-buffer (current-buffer)))))))

;;; Lemma from goal

(defun slender-proof--parse-goal (rendered)
  "Split the goal text RENDERED into (BINDERS . TARGET).
Continuation lines belong to the hypothesis above them."
  (let* ((text (replace-regexp-in-string "^```.*\n?" "" rendered))
         (lines (cl-remove-if (lambda (l) (or (string-prefix-p "case " l) (string-empty-p l)))
                              (split-string text "\n")))
         (entries nil))
    (dolist (l lines)
      (if (and entries (string-prefix-p " " l))
          (setcar entries (concat (car entries) " " (string-trim l)))
        (push l entries)))
    (setq entries (nreverse entries))
    (let* ((target (cl-find-if (lambda (e) (string-prefix-p "⊢" e)) entries))
           (hyps (remq target entries)))
      (cons (mapconcat
             (lambda (h)
               (let ((h (replace-regexp-in-string "✝\\(?:[¹²³⁴⁵⁶⁷⁸⁹⁰]*\\)" "_x" h)))
                 (if (string-prefix-p "inst_x" h)
                     (format "[%s]" (string-trim (cadr (split-string h " : "))))
                   (format "(%s)" h))))
             hyps " ")
            (string-trim (string-remove-prefix "⊢" target))))))

(defun slender-proof--declaration-start ()
  "Return the start of the top-level command around point."
  (save-excursion
    (end-of-line)
    (or (and (re-search-backward (concat "^" slender--top-level) nil t) (pos-bol))
        (point-min))))

(defun slender-extract-lemma (name)
  "Turn the goal at point into a lemma called NAME above this declaration."
  (interactive "sLemma name: ")
  (slender-doc-flush)
  (let* ((goal (slender-rpc-request-sync slender--conn "$/lean/plainGoal"
                                         (slender-doc-position-params) 5))
         (goals (plist-get goal :goals)))
    (unless (and goals (> (length goals) 0)) (user-error "No goal here"))
    (pcase-let* ((`(,binders . ,target) (slender-proof--parse-goal (aref goals 0)))
                 (head (string-join (delq nil (list "theorem" name
                                                    (unless (string-empty-p binders) binders)))
                                    " "))
                 (text (format "%s :\n    %s := by\n  sorry\n\n" head target)))
      (save-excursion
        (goto-char (slender-proof--declaration-start))
        (insert text)))))

;;; Mismatch diffs

(defun slender-proof--diff-bounds (a b)
  "Return (PRE . SUF), the words word lists A and B share at their ends."
  (let ((pre 0) (suf 0)
        (la (length a)) (lb (length b)))
    (while (and (< pre (min la lb)) (equal (nth pre a) (nth pre b)))
      (setq pre (1+ pre)))
    (while (and (< suf (- (min la lb) pre))
                (equal (nth (- la suf 1) a) (nth (- lb suf 1) b)))
      (setq suf (1+ suf)))
    (cons pre suf)))

(defun slender-proof--mark-words (beg end pre suf face)
  "Mark words of BEG..END, except PRE first and SUF last, with FACE."
  (save-excursion
    (goto-char beg)
    (let ((words nil))
      (while (re-search-forward "[^ \t\n]+" end t)
        (push (cons (match-beginning 0) (match-end 0)) words))
      (setq words (nreverse words))
      (cl-loop for w in words for i from 0
               when (and (>= i pre) (< i (- (length words) suf)))
               do (add-face-text-property (car w) (cdr w) face)))))

(defun slender-proof-mark-mismatches ()
  "Mark what differs in each type mismatch in the current panel."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "has type\n\\s-+\\(.*\\)\nbut is expected to have type\n\\s-+\\(.*\\)" nil t)
        (let* ((b1 (match-beginning 1)) (e1 (match-end 1))
               (b2 (match-beginning 2)) (e2 (match-end 2))
               (w1 (split-string (buffer-substring-no-properties b1 e1)))
               (w2 (split-string (buffer-substring-no-properties b2 e2)))
               (d (slender-proof--diff-bounds w1 w2)))
          (slender-proof--mark-words b1 e1 (car d) (cdr d) 'slender-goal-removed)
          (slender-proof--mark-words b2 e2 (car d) (cdr d) 'slender-goal-inserted))))))

(add-hook 'slender-panel-render-hook #'slender-proof-mark-mismatches)

(provide 'slender-proof)
;;; slender-proof.el ends here
