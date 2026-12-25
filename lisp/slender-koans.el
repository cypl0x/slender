;;; slender-koans.el --- learn Lean by finishing small files  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; `slender-koans' opens the first exercise that is not solved yet.  An exercise is a Lean
;; file with blanks, each a `sorry'.  Lean checks it as one types, the header line says what is
;; left, and there are hints.
;;
;; The source of a koan is the solved file, `koans/NN-name.lean' of the repository, with
;; `/-(-/' and `/-)-/' around what becomes a blank and `/-? ... -/' for a hint.  So Lean can
;; check that every koan has a solution, and `lake exe tasks check' does.
;;
;; A koan counts as solved when Lean has finished with the very text in the buffer and found no
;; error, nothing is left out, and what stood around the blanks is still there.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'slender-rpc)
(require 'slender-doc)
(require 'slender-diag)

(declare-function slender--source-root "slender")
(declare-function slender--code "slender-craft")

(defcustom slender-koans-directory "~/slender-koans/"
  "Where your copies of the exercises are."
  :type 'directory :group 'slender)

(defvar-local slender-koans--name nil "The koan of this buffer, a file name.")
(defvar-local slender-koans--state nil "What the header line says about this koan.")
(defvar-local slender-koans--hint 0 "How many hints were shown.")
(defvar-local slender-koans--timer nil "Timer of the next check.")

;;; Sources

(defun slender-koans--source ()
  "Return the directory of the solved koans."
  (let ((dir (expand-file-name "koans/" (or (slender--source-root) "/"))))
    (unless (file-directory-p dir)
      (user-error "The koans are in the repository of slender, which is not here"))
    dir))

(defun slender-koans--names ()
  "Return the file names of all koans, in order."
  (directory-files (slender-koans--source) nil "\\`[0-9].*\\.lean\\'"))

(defun slender-koans--read (file)
  "Return the text of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defconst slender-koans--blank
  (rx "/-(-/" (* (any " \n")) (group (*? anychar)) (* (any " \n")) "/-)-/")
  "A blank in a source, with its solution.")

(defconst slender-koans--hint-regexp
  (rx "/-?" (+ (any " \n")) (group (*? anychar)) (* (any " \n")) "-/" (* "\n"))
  "A hint in a source.")

(defun slender-koans--without-hints (source)
  "Return SOURCE without its hints."
  (concat (string-trim-right (replace-regexp-in-string slender-koans--hint-regexp "" source))
          "\n"))

(defun slender-koans--exercise (source)
  "Return what the learner gets of SOURCE."
  (replace-regexp-in-string slender-koans--blank "sorry"
                            (slender-koans--without-hints source) t t))

(defun slender-koans--solution (source)
  "Return SOURCE solved."
  (replace-regexp-in-string slender-koans--blank "\\1"
                            (slender-koans--without-hints source) t))

(defun slender-koans--hints (source)
  "Return the hints of SOURCE."
  (let ((start 0) hints)
    (while (string-match slender-koans--hint-regexp source start)
      (setq start (match-end 0))
      (push (string-join (split-string (match-string 1 source)) " ") hints))
    (nreverse hints)))

(defun slender-koans--title (source)
  "Return the title of SOURCE."
  (if (string-match "^# \\(.*\\)" source) (match-string 1 source) "Koan"))

;;; Judging an answer

(defun slender-koans--code (text)
  "Return TEXT after its introduction, without comments and with single spaces."
  (string-join (split-string (replace-regexp-in-string
                              "--.*$" "" (replace-regexp-in-string "/-\\(?:.\\|\n\\)*?-/" "" text)))
               " "))

(defun slender-koans--open (text)
  "Return how many blanks of TEXT are left."
  (cl-count-if (lambda (word) (equal word "sorry"))
               (split-string (slender-koans--code text) "[^[:alnum:]_']+" t)))

(defconst slender-koans--forbidden
  (rx symbol-start
      (or "axiom" "macro" "macro_rules" "syntax" "notation" "infix" "infixl" "infixr" "prefix"
          "postfix" "unsafe" "elab" "elab_rules" "set_option" "native_decide" "admit")
      symbol-end)
  "What an answer may not use.
It takes something for granted or changes what the rest means.")

(defun slender-koans--intact-p (text source)
  "Return non-nil when TEXT has all that SOURCE has around its blanks."
  (let* ((code (slender-koans--code text))
         (exercise (slender-koans--code (slender-koans--exercise source)))
         (pieces (mapcar #'string-trim (split-string exercise "\\_<sorry\\_>")))
         (end (car (last pieces)))
         (at (length (car pieces))))
    (and (or (not (string-match-p slender-koans--forbidden code))
             (string-match-p slender-koans--forbidden exercise))
         (string-prefix-p (car pieces) code)
         ;; What a blank holds is free, so each piece is where it is found first.
         (cl-every (lambda (piece)
                     (when-let* ((found (string-search piece code at)))
                       (setq at (+ found (length piece)))))
                   (butlast (cdr pieces)))
         (string-suffix-p end code)
         (<= at (- (length code) (length end))))))

(defun slender-koans--judge (text source errors)
  "Return the state of TEXT, an answer to SOURCE in which Lean found ERRORS."
  (let ((open (slender-koans--open text)))
    (cond ((> open 0) (cons 'open open))
          ((> errors 0) (cons 'wrong errors))
          ((slender-koans--intact-p text source) '(solved))
          (t '(changed)))))

;;; Progress

(defun slender-koans--record ()
  "Return the file that remembers which koans are solved."
  (expand-file-name ".solved" slender-koans-directory))

(defun slender-koans--solved ()
  "Return the names of the solved koans."
  (let ((file (slender-koans--record)))
    (and (file-exists-p file) (split-string (slender-koans--read file) "\n" t))))

(defun slender-koans--remember (name)
  "Note that the koan NAME is solved."
  (let ((solved (slender-koans--solved)))
    (unless (member name solved)
      (write-region (concat name "\n") nil (slender-koans--record) t 'silent))))

(defun slender-koans--header ()
  "Return the header line of a koan."
  (let* ((names (slender-koans--names))
         (key (lambda (command) (substitute-command-keys (format "\\[%s]" command)))))
    (concat
     (format " Koan %d of %d  " (1+ (or (cl-position slender-koans--name names :test #'equal) 0))
             (length names))
     (pcase slender-koans--state
       (`(solved) (propertize (format "solved  %s: next" (funcall key 'slender-koans-next))
                              'face 'success))
       (`(open . ,n) (format "%d to fill in  %s: hint" n (funcall key 'slender-koans-hint)))
       (`(wrong . ,n) (propertize (format "%d error%s  %s: hint" n (if (= n 1) "" "s")
                                          (funcall key 'slender-koans-hint))
                                  'face 'error))
       (`(changed) (propertize (format "only the blanks may change  %s: start over"
                                       (funcall key 'slender-koans-reset))
                               'face 'warning))
       (_ "Lean is reading")))))

(defun slender-koans--verdict (buffer version)
  "Judge BUFFER, whose document VERSION Lean has finished with."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and slender-koans--name (equal version slender--version) (not slender-doc--changes))
        (slender-diag--flush-pending)
        (let ((state (slender-koans--judge
                      (save-restriction (widen) (buffer-substring-no-properties
                                                 (point-min) (point-max)))
                      (slender-koans--read (expand-file-name slender-koans--name
                                                             (slender-koans--source)))
                      (cl-count 1 slender-diag--items
                                :key (lambda (d) (plist-get d :severity))))))
          (when (and (equal state '(solved)) (not (equal slender-koans--state state)))
            (slender-koans--remember slender-koans--name)
            (save-buffer)
            (message "Solved.  %s goes on"
                     (substitute-command-keys "\\[slender-koans-next]")))
          (setq slender-koans--state state)
          (force-mode-line-update))))))

(defun slender-koans--check (buffer)
  "Ask Lean to finish with BUFFER, then judge it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when slender--attached
        (slender-doc-flush)
        (let ((version slender--version))
          ;; The answer comes after the diagnostics of this version, so none is an old one.
          (slender-rpc-request
           slender--conn "textDocument/waitForDiagnostics"
           (list :uri slender--uri :version version)
           (lambda (_) (slender-koans--verdict buffer version))))))))

(defun slender-koans--schedule (&rest _)
  "Check this koan once typing rests."
  (setq slender-koans--state nil)
  (when slender-koans--timer (cancel-timer slender-koans--timer))
  (setq slender-koans--timer
        (run-with-timer 0.4 nil #'slender-koans--check (current-buffer))))

;;; Commands

(defvar-keymap slender-koans-mode-map
  "C-c M-n" #'slender-koans-next
  "C-c M-h" #'slender-koans-hint
  "C-c M-r" #'slender-koans-reset)

(define-minor-mode slender-koans-mode
  "Say in the header line how far this koan is."
  :lighter " Koan"
  (cond (slender-koans-mode
         (setq slender-koans--name (file-name-nondirectory buffer-file-name))
         (setq-local header-line-format '((:eval (slender-koans--header))))
         (add-hook 'after-change-functions #'slender-koans--schedule nil t)
         (add-hook 'slender-attach-hook #'slender-koans--schedule nil t)
         (slender-koans--schedule))
        (t (setq slender-koans--name nil header-line-format nil)
           (remove-hook 'after-change-functions #'slender-koans--schedule t)
           (remove-hook 'slender-attach-hook #'slender-koans--schedule t))))

(defun slender-koans--visit (name)
  "Open the learner's copy of the koan NAME, made when there is none."
  (let ((file (expand-file-name name slender-koans-directory)))
    (unless (file-exists-p file)
      (make-directory slender-koans-directory t)
      (write-region (slender-koans--exercise
                     (slender-koans--read (expand-file-name name (slender-koans--source))))
                    nil file nil 'silent))
    (find-file file)
    (unless slender-koans-mode (slender-koans-mode))
    (goto-char (point-min))
    (when (re-search-forward "^-/" nil t)
      (when (re-search-forward "\\_<sorry\\_>" nil t) (goto-char (match-beginning 0))))))

;;;###autoload
(defun slender-koans (&optional choose)
  "Learn Lean by finishing small files, and go on where you stopped.
With a prefix argument, CHOOSE the koan.  Your copies are kept in
`slender-koans-directory'."
  (interactive "P")
  (let* ((names (slender-koans--names)) (solved (slender-koans--solved))
         (next (cl-find-if-not (lambda (n) (member n solved)) names)))
    (slender-koans--visit
     (if (not choose) (or next (car names))
       (let ((completion-extra-properties
              (list :annotation-function
                    (lambda (n) (concat (if (member n solved) "  ✓ " "    ")
                                        (slender-koans--title
                                         (slender-koans--read
                                          (expand-file-name n (slender-koans--source)))))))))
         (completing-read "Koan: " names nil t nil nil next))))))

(defun slender-koans-next ()
  "Go to the next koan that is not solved."
  (interactive)
  (let* ((names (slender-koans--names)) (solved (slender-koans--solved))
         (after (cdr (member slender-koans--name names)))
         (next (cl-find-if-not (lambda (n) (member n solved)) (append after names))))
    (cond ((null next) (message "All %d koans are solved" (length names)))
          ((equal next slender-koans--name) (message "This is the one that is left"))
          (t (slender-koans--visit next)))))

(defun slender-koans-hint ()
  "Show the next hint for this koan, and after the last one a solution."
  (interactive)
  (unless slender-koans--name (user-error "This is no koan"))
  (let* ((source (slender-koans--read (expand-file-name slender-koans--name
                                                        (slender-koans--source))))
         (hints (slender-koans--hints source)) (n slender-koans--hint))
    (cond ((< n (length hints))
           (setq slender-koans--hint (1+ n))
           (message "Hint %d of %d: %s" (1+ n) (length hints) (nth n hints)))
          ((y-or-n-p "There are no more hints.  Show a solution? ")
           (require 'slender-craft)
           (let ((text (slender-koans--solution source)))
             (with-current-buffer (get-buffer-create "*slender-koan-solution*")
               (let ((inhibit-read-only t)) (erase-buffer) (insert (slender--code text)))
               (goto-char (point-min))
               (special-mode)
               (display-buffer (current-buffer)))))
          (t (setq slender-koans--hint 0)))))

(defun slender-koans-reset ()
  "Start this koan over."
  (interactive)
  (unless slender-koans--name (user-error "This is no koan"))
  (when (y-or-n-p "Drop your answer and start this koan over? ")
    (let ((text (slender-koans--exercise
                 (slender-koans--read (expand-file-name slender-koans--name
                                                        (slender-koans--source))))))
      (erase-buffer)
      (insert text)
      (save-buffer)
      (goto-char (point-min)))))

(provide 'slender-koans)
;;; slender-koans.el ends here
