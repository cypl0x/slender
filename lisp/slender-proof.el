;;; slender-proof.el --- proof tree, lemma extraction, mismatch diffs  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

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

(defconst slender-proof--diff-limit 600
  "Words in a type above which a mismatch is not marked.
The comparison takes time and memory in the product of the two lengths.")

(defun slender-proof--words (beg end)
  "Return a vector of (START END . TEXT), the words between BEG and END."
  (save-excursion
    (goto-char beg)
    (let (words)
      (while (re-search-forward "[^ \t\n]+" end t)
        (push (cons (match-beginning 0) (cons (match-end 0) (match-string-no-properties 0)))
              words))
      (vconcat (nreverse words)))))

(defun slender-proof--diff-words (a b)
  "Return (CHANGED-A . CHANGED-B), the indices of changed words.
Changed are the words of the vectors A and B outside a longest common
subsequence of both, so that only what differs is marked."
  (let* ((la (length a)) (lb (length b))
         (table (make-vector (1+ la) nil)))
    (dotimes (i (1+ la)) (aset table i (make-vector (1+ lb) 0)))
    (cl-loop for i from (1- la) downto 0 do
             (cl-loop for j from (1- lb) downto 0 do
                      (aset (aref table i) j
                            (if (equal (aref a i) (aref b j))
                                (1+ (aref (aref table (1+ i)) (1+ j)))
                              (max (aref (aref table (1+ i)) j)
                                   (aref (aref table i) (1+ j)))))))
    (let ((i 0) (j 0) changed-a changed-b)
      (while (or (< i la) (< j lb))
        (cond ((and (< i la) (< j lb) (equal (aref a i) (aref b j)))
               (setq i (1+ i) j (1+ j)))
              ((and (< i la)
                    (or (>= j lb)
                        (>= (aref (aref table (1+ i)) j) (aref (aref table i) (1+ j)))))
               (push i changed-a) (setq i (1+ i)))
              (t (push j changed-b) (setq j (1+ j)))))
      (cons (nreverse changed-a) (nreverse changed-b)))))

(defun slender-proof--mark-changed (words indices face)
  "Give the words of WORDS at INDICES the face FACE."
  (dolist (i indices)
    (let ((w (aref words i)))
      (add-face-text-property (car w) (cadr w) face))))

(defun slender-proof-mark-mismatches ()
  "Mark what differs in each type mismatch in the current panel.
A type Lean wraps onto several indented lines is compared whole."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              (concat "has type\n\\(\\(?:[ \t]+.*\n\\)+\\)"
                      "but is expected to have type\n\\(\\(?:[ \t]+.*\\(?:\n\\|\\'\\)\\)+\\)")
              nil t)
        (let* ((b1 (match-beginning 1)) (e1 (match-end 1))
               (b2 (match-beginning 2)) (e2 (match-end 2))
               (w1 (slender-proof--words b1 e1))
               (w2 (slender-proof--words b2 e2)))
          (when (<= (max (length w1) (length w2)) slender-proof--diff-limit)
            (let ((d (slender-proof--diff-words (cl-map 'vector #'cddr w1)
                                                (cl-map 'vector #'cddr w2))))
              (slender-proof--mark-changed w1 (car d) 'slender-goal-removed)
              (slender-proof--mark-changed w2 (cdr d) 'slender-goal-inserted))))))))

(add-hook 'slender-panel-render-hook #'slender-proof-mark-mismatches)

(provide 'slender-proof)
;;; slender-proof.el ends here
