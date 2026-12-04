;;; slender-snippet.el --- templates with fields  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Templates for tactics and declarations, with fields to fill in one after the other, as
;; company-coq has them for Rocq.  The templates are written as yasnippet writes them:
;; `${1:text}' is field 1 with a text to start from, `$1' repeats what field 1 holds, and
;; `$0' is where point ends.  With yasnippet on, it expands them; without it the small
;; expander below does, so stock Emacs needs nothing else.

;;; Code:

(require 'cl-lib)

(defface slender-snippet-field '((t :inherit highlight))
  "A field of a template that waits for its text." :group 'slender-faces)

(defconst slender-snippets
  '(;; Tactics
    ("hv" "have" "have ${1:h} : ${2:statement} := by ${0:simp}")
    ("obt" "obtain" "obtain ⟨${1:x}, ${2:h}⟩ := ${0:proof}")
    ("suf" "suffices" "suffices ${1:h} : ${2:statement} by\n  ${3:exact h}\n${0:sorry}")
    ("show" "show" "show ${0:goal}")
    ("cs" "cases with arms" "cases ${1:x} with\n| ${2:inl h} => ${3:sorry}\n| ${4:inr h} => ${0:sorry}")
    ("ind" "induction with arms"
     "induction ${1:n} with\n| ${2:zero} => ${3:sorry}\n| ${4:succ n ih} => ${0:sorry}")
    ("rc" "rcases" "rcases ${1:h} with ⟨${2:x}, ${3:hx}⟩ | ${0:h}")
    ("mt" "match" "match ${1:x} with\n| ${2:pattern} => ${0:sorry}")
    ("bc" "by_cases" "by_cases ${1:h} : ${2:p}\n· ${3:sorry}\n· ${0:sorry}")
    ("con" "constructor with bullets" "constructor\n· ${1:sorry}\n· ${0:sorry}")
    ("ref" "refine" "refine ⟨${1:?_}, ${0:?_}⟩")
    ("ex" "exists" "exists ${0:witness}")
    ("rw" "rw at" "rw [${1:lemma}] at ${0:h}")
    ("so" "simp only at" "simp only [${1:lemma}] at ${0:h}")
    ("conv" "conv" "conv => ${1:lhs}; ${0:rw [lemma]}")
    ("calc" "calc" "calc ${1:a} = ${2:b} := by ${3:simp}\n  _ = ${4:c} := by ${0:simp}")
    ;; Terms
    ("fun" "fun" "fun ${1:x} => ${0:x}")
    ("ite" "if then else" "if ${1:c} then ${2:a} else ${0:b}")
    ("do" "do with a binding" "do\n  let ${1:x} ← ${2:action}\n  ${0:pure x}")
    ;; Declarations
    ("def" "def" "def ${1:name} ${2:(x : Nat)} : ${3:Nat} :=\n  ${0:sorry}")
    ("thm" "theorem" "theorem ${1:name} ${2:(x : Nat)} : ${3:goal} := by\n  ${0:sorry}")
    ("eg" "example" "example : ${1:goal} := by\n  ${0:sorry}")
    ("ii" "inductive" "inductive ${1:Name} where\n  | ${2:ctor} : ${0:$1}")
    ("struct" "structure" "structure ${1:Name} where\n  ${2:field} : ${0:Nat}")
    ("inst" "instance" "instance : ${1:Class} ${2:Type} where\n  ${3:method} := ${0:sorry}")
    ("ns" "namespace" "namespace ${1:Name}\n\n$0\n\nend $1")
    ("sec" "section" "section ${1:Name}\n\n$0\n\nend $1")
    ("opt" "set_option in" "set_option ${1:maxHeartbeats} ${2:400000} in\n$0")
    ("term" "termination_by" "termination_by ${1:n}\ndecreasing_by ${0:simp_wf}"))
  "The templates, each as (KEY NAME TEMPLATE).
KEY is what yasnippet expands on, NAME what `slender-snippet' lists.")

;;; The expander

(defvar-local slender-snippet--fields nil "The overlays of the fields of the live template, in order.")
(defvar-local slender-snippet--mirrors nil "The overlays repeating a field of the live template.")
(defvar-local slender-snippet--span nil "The overlay around the live template.")

(defun slender-snippet--parse (template)
  "Return (TEXT . PARTS) for TEMPLATE.
TEXT is what to insert.  Each of PARTS is (N BEG END FIELD) in offsets
of TEXT: the place of field N when FIELD is non-nil, else of a copy."
  (let ((pos 0) (text "") parts defaults)
    (while (string-match "\\${\\([0-9]+\\):\\(\\(?:[^{}]\\|\\$[0-9]\\)*\\)}\\|\\$\\([0-9]+\\)"
                         template pos)
      (setq text (concat text (substring template pos (match-beginning 0))))
      (let* ((field (match-string 1 template))
             (n (string-to-number (or field (match-string 3 template))))
             (raw (and field (match-string 2 template)))
             (end (match-end 0))
             ;; A start text may itself repeat an earlier field: `${0:$1}'.
             (start (cond ((not field) (or (alist-get n defaults) ""))
                          ((string-match "\\`\\$\\([0-9]+\\)\\'" raw)
                           (or (alist-get (string-to-number (match-string 1 raw)) defaults) ""))
                          (t raw))))
        (when (and field (not (assq n defaults))) (push (cons n start) defaults))
        (push (list n (length text) (+ (length text) (length start))
                    ;; `$0' is a place of its own even without a start text.
                    (and (or field (= n 0))
                         (not (cl-find-if (lambda (p) (and (= (car p) n) (nth 3 p))) parts))))
              parts)
        (setq text (concat text start) pos end)))
    (cons (concat text (substring template pos)) (nreverse parts))))

(defun slender-snippet--field-at-point ()
  "Return the field point is in."
  (cl-find-if (lambda (o) (and (overlay-buffer o) (<= (overlay-start o) (point) (overlay-end o))))
              slender-snippet--fields))

(defun slender-snippet--done ()
  "Leave the live template as text."
  (mapc #'delete-overlay slender-snippet--fields)
  (mapc #'delete-overlay slender-snippet--mirrors)
  (when slender-snippet--span (delete-overlay slender-snippet--span))
  (setq slender-snippet--fields nil slender-snippet--mirrors nil slender-snippet--span nil)
  (remove-hook 'pre-command-hook #'slender-snippet--before t)
  (remove-hook 'post-command-hook #'slender-snippet--after t))

(defun slender-snippet--before ()
  "Typing into a field that still holds its start text replaces that text."
  (when-let* ((o (and (memq this-command '(self-insert-command yank org-self-insert-command))
                      (slender-snippet--field-at-point))))
    (when (overlay-get o 'pristine)
      (delete-region (overlay-start o) (overlay-end o))))
  (when-let* ((o (slender-snippet--field-at-point)))
    (unless (memq this-command '(slender-snippet-next slender-snippet-previous))
      (overlay-put o 'pristine nil)
      (overlay-put o 'face nil))))

(defun slender-snippet--after ()
  "Copy each field to its copies, and end the template once point is outside it."
  (if (not (and slender-snippet--span (overlay-buffer slender-snippet--span)
                (<= (overlay-start slender-snippet--span) (point)
                    (overlay-end slender-snippet--span))))
      (slender-snippet--done)
    (dolist (m slender-snippet--mirrors)
      (when-let* ((f (cl-find (overlay-get m 'n) slender-snippet--fields
                              :key (lambda (o) (overlay-get o 'n))))
                  (text (buffer-substring-no-properties (overlay-start f) (overlay-end f))))
        (unless (equal text (buffer-substring-no-properties (overlay-start m) (overlay-end m)))
          (save-excursion
            (let ((beg (overlay-start m)))
              (goto-char beg)
              (delete-region beg (overlay-end m))
              (insert text)
              (move-overlay m beg (point)))))))))

(defun slender-snippet--go (overlay)
  "Put point in the field OVERLAY; the last one ends the template."
  (goto-char (overlay-end overlay))
  (when (and (eq overlay (car (last slender-snippet--fields)))
             (= (overlay-start overlay) (overlay-end overlay)))
    (slender-snippet--done)))

(defun slender-snippet-next ()
  "Go to the next field of the template; after the last one the template is done."
  (interactive)
  (let* ((here (slender-snippet--field-at-point))
         (rest (cdr (memq here slender-snippet--fields))))
    (cond ((and here (null rest)) (slender-snippet--done))
          (rest (slender-snippet--go (car rest)))
          (t (slender-snippet--go
              (or (cl-find-if (lambda (o) (> (overlay-start o) (point))) slender-snippet--fields)
                  (car (last slender-snippet--fields))))))))

(defun slender-snippet-previous ()
  "Go to the previous field of the template."
  (interactive)
  (let* ((here (slender-snippet--field-at-point))
         (before (cl-loop for (a b) on slender-snippet--fields when (eq b here) return a)))
    (when before (slender-snippet--go before))))

(defvar slender-snippet-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'slender-snippet-next)
    (define-key map (kbd "<tab>") #'slender-snippet-next)
    (define-key map (kbd "<backtab>") #'slender-snippet-previous)
    map)
  "Keys inside a live template.")

(defun slender-snippet-quit ()
  "Leave the template as it is."
  (interactive)
  (slender-snippet--done))

(defun slender-snippet--expand (template)
  "Insert TEMPLATE at point and put point in its first field."
  (slender-snippet--done)
  (let* ((indent (make-string (current-column) ?\s))
         (parsed (slender-snippet--parse
                  (replace-regexp-in-string "\n\\(.\\)" (concat "\n" indent "\\1") template)))
         (origin (point))
         fields)
    (insert (car parsed))
    (setq slender-snippet--span (make-overlay origin (point) nil nil t))
    (overlay-put slender-snippet--span 'keymap slender-snippet-map)
    (pcase-dolist (`(,n ,beg ,end ,field) (cdr parsed))
      (let ((o (make-overlay (+ origin beg) (+ origin end) nil nil t)))
        (overlay-put o 'n n)
        (if (not field)
            (push o slender-snippet--mirrors)
          (overlay-put o 'pristine t)
          (overlay-put o 'face 'slender-snippet-field)
          (push o fields))))
    ;; Field 0 is where the template ends, so it comes last.
    (setq slender-snippet--fields
          (sort fields (lambda (a b)
                         (let ((x (overlay-get a 'n)) (y (overlay-get b 'n)))
                           (and (/= x 0) (or (= y 0) (< x y)))))))
    (add-hook 'pre-command-hook #'slender-snippet--before nil t)
    (add-hook 'post-command-hook #'slender-snippet--after nil t)
    (if slender-snippet--fields
        (slender-snippet--go (car slender-snippet--fields))
      (slender-snippet--done))))

(declare-function yas-expand-snippet "ext:yasnippet")
(declare-function evil-insert-state "ext:evil-states")

;;;###autoload
(defun slender-snippet ()
  "Insert a template for a tactic, a term or a declaration, and fill in its fields.
TAB goes to the next field and S-TAB to the previous one; typing into a
field replaces the text it starts with, and what repeats a field
follows it.  After the last field, or with point outside, the template
is plain text.  With `yas-minor-mode' on, yasnippet does the expanding,
and each template also expands from its key."
  (interactive "*")
  (let* ((names (mapcar (lambda (s) (format "%-26s %s" (nth 1 s) (nth 0 s))) slender-snippets))
         (choice (completing-read
                  "Template: "
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action names string pred)))
                  nil t))
         (template (nth 2 (nth (cl-position choice names :test #'equal) slender-snippets))))
    ;; A field is typed into: with evil that needs insert state.
    (when (and (bound-and-true-p evil-local-mode) (fboundp 'evil-insert-state))
      (evil-insert-state))
    (if (bound-and-true-p yas-minor-mode)
        (yas-expand-snippet template)
      (slender-snippet--expand template))))

(defun slender-snippet-yas-definitions ()
  "Return `slender-snippets' as `yas-define-snippets' takes them."
  (mapcar (lambda (s) (list (nth 0 s) (nth 2 s) (nth 1 s))) slender-snippets))

(provide 'slender-snippet)
;;; slender-snippet.el ends here
