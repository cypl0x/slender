;;; slender-help.el --- doctor, error explanations, command menu  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; `slender-doctor' says what this buffer is really running and how to fix what is
;; wrong.  `slender-explain' shows Lean's own explanation of the error at point, which
;; ships with the toolchain and needs no network.  `slender-menu' lists every command.

;;; Code:

(require 'cl-lib)
(require 'transient)
(require 'slender-panel)

(defvar slender-program)
(defvar slender-start-server)
(defvar slender-diagnostics-ui)
(defvar slender-diag--items)
(declare-function slender--root "slender")
(declare-function slender--pinned-command "slender")
(declare-function slender--server-command "slender")
(declare-function slender-doc-range "slender-doc")
(declare-function slender-lake-build "slender-craft")

;;; Doctor

(defun slender-doctor--version ()
  "Return the Lean version of the configured binary, or nil."
  (when (executable-find slender-program)
    (with-temp-buffer
      (and (eql 0 (call-process slender-program nil t nil "lean-version"))
           (string-trim (buffer-string))))))

(defun slender-doctor--pin (root)
  "Return the toolchain pinned in ROOT, or nil."
  (let ((file (expand-file-name "lean-toolchain" root)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (string-trim (buffer-string))))))

(defun slender-doctor--findings ()
  "Return findings of this buffer as (OK TEXT . REMEDY)."
  (let* ((root (slender--root))
         (version (slender-doctor--version))
         (pin (slender-doctor--pin root))
         (expected (slender--server-command root))
         (running (and slender--conn
                       (process-live-p (slender-conn-process slender--conn))
                       (process-command (slender-conn-process slender--conn)))))
    (list
     (cl-list* (and slender-start-server t)
            (format "server enabled: %s" slender-start-server)
            "set `slender-start-server'; in Doom add +lsp to :lang lean")
     (cl-list* (and version t)
            (format "binary %s: %s" (abbreviate-file-name slender-program) (or version "not found"))
            "M-x slender-download gets the released one; the manual says how to build it")
     (cl-list* (or (not pin) (not version) (string-suffix-p version pin)
                   (slender--pinned-command root))
            (format "toolchain of %s: %s" (abbreviate-file-name root) (or pin "none pinned"))
            (format "the binary is Lean %s: reopen this file to build slender for this version, see *slender-build*"
                    version))
     (cl-list* (and running (equal running expected))
            (format "running %s" (if running
                                        (string-join (mapcar #'abbreviate-file-name running) " ")
                                      "nothing"))
            (format "expected %s; M-x slender-restart-server. %s"
                    (if expected (string-join expected " ") "no Lean anywhere")
                    (let ((b (get-buffer " *slender-stderr*")))
                      (if b (with-current-buffer b
                              (string-trim (buffer-substring-no-properties
                                            (max (point-min) (- (point-max) 300)) (point-max))))
                        ""))))
     (cl-list* (slender-server-p)
            (format "rich features: %s" (if (slender-server-p) "yes" "no"))
            "this project runs the stock Lean server, see the two lines above")
     (cl-list* slender--attached
            (format "document open on the server: %s" (if slender--attached "yes" "no"))
            "the server has not answered yet, or failed to start")
     (cl-list* (null slender-rpc-errors)
            (format "handler errors: %d" (length slender-rpc-errors))
            (format "first: %S" (car slender-rpc-errors)))
     (cl-list* t (format "diagnostics through %s" slender-diagnostics-ui) ""))))

(defun slender-doctor ()
  "Show what this buffer is running, and the remedy for what is wrong."
  (interactive)
  (let ((findings (slender-doctor--findings)))
    (with-current-buffer (get-buffer-create "*slender-doctor*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (pcase-dolist (`(,ok ,text . ,remedy) findings)
          (insert (propertize (if ok "✓ " "✗ ") 'face (if ok 'success 'error)) text "\n")
          (unless ok (insert "    " remedy "\n"))))
      (special-mode)
      (display-buffer (current-buffer)))))

;;; Explanations

(defun slender-explain--diagnostic ()
  "Return the diagnostic on this line that has an error code."
  (cl-find-if (lambda (d) (stringp (plist-get d :code)))
           (let ((line (1- (line-number-at-pos))))
             (cl-remove-if-not
              (lambda (d)
                (<= (plist-get (plist-get (plist-get d :range) :start) :line) line
                    (plist-get (plist-get (plist-get d :range) :end) :line)))
              slender-diag--items))))

(defun slender-explain (code)
  "Explain the Lean error CODE, by default the one on this line."
  (interactive (list (plist-get (or (slender-explain--diagnostic)
                                    (user-error "No named error on this line"))
                                :code)))
  (slender-require-server)
  (let ((pos (slender-doc-position))
        (href (plist-get (plist-get (slender-explain--diagnostic) :codeDescription) :href)))
    (slender-rpc-call
     "Slender.explain" (list :position pos :code code) pos
     (lambda (r)
       (with-current-buffer (get-buffer-create "*slender-explain*")
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert (propertize code 'face 'bold) "\n\n"
                   (plist-get r :summary) "\n\n")
           (when href
             (insert-text-button "Read the explanation in the manual"
                                 'action (lambda (_) (browse-url href)) 'follow-link t)
             (insert "\n"))
           (goto-char (point-min)))
         (special-mode)
         (setq-local word-wrap t truncate-lines nil)
         (display-buffer (current-buffer))))
     (lambda (e) (message "slender-explain: %s" (plist-get e :message))))))

;;; Menu

;;;###autoload (autoload 'slender-menu "slender-help" nil t)
(transient-define-prefix slender-menu ()
  "Everything slender does."
  [["Proof"
    ("i" "Goal panel" slender-panel-toggle)
    ("n" "Next step" slender-next-step)
    ("s" "Case split" slender-case-split)
    ("u" "Steps from a lemma" slender-lemma-steps)
    ("X" "Expand macro" slender-macro-expand)
    ("j" "Tests of the file" slender-tests)
    ("K" "Describe constant" slender-describe)
    ("P" "Peek at definition" slender-peek)
    ("]" "Next hole" slender-next-hole)
    ("[" "Previous hole" slender-previous-hole)
    ("L" "Holes of the file" slender-holes)
    ("I" "Give for the hole" slender-give)
    ("B" "Browse a namespace" slender-browse)
    ("y" "Why is this in scope" slender-why-in-scope)
    ("O" "Imports and their use" slender-imports)
    ("<up>" "Move up in its row" slender-move-up)
    ("<down>" "Move down in its row" slender-move-down)
    ("^" "Raise the term at point" slender-raise)
    ("l" "Lemma from goal" slender-extract-lemma)
    ("m" "Minimize" slender-minimize)
    ("v" "Lens" slender-lens-mode)
    ("G" "Goals of the file" slender-document-goals)
    ("t" "Proof tree" slender-proof-tree)]
   ["Code"
    ("x" "Fix this line" slender-fix)
    ("a" "Code action" slender-code-action)
    ("f" "Fix all" slender-fix-all)
    ("r" "Rename" slender-rename)
    ("e" "Evaluate" slender-eval)
    ("b" "Logpoint" slender-logpoint-toggle)
    ("w" "REPL" slender-repl)
    ("/" "Find theorem" slender-query)]
   ["Project"
    ("c" "Lake build" slender-lake-build)
    ("N" "Template with fields" slender-snippet)
    ("J" "Inspect a value" slender-inspect)
    ("#" "Lint the declarations" slender-lint)
    ("+" "Add a clause" slender-add-clause)
    ("z" "Normal forms" slender-normalize)
    ("q" "Replace by syntax" slender-replace-structurally)
    ("Q" "Search by syntax" slender-search-structurally)
    ("p" "Search the project by syntax" slender-search-project)
    ("@" "Replace in the project by syntax" slender-replace-project)
    ("!" "Run main or a Lake target" slender-run)
    ("&" "Run the same again" slender-rerun)
    ("A" "Audit axioms" slender-audit)
    ("D" "Trust diff" slender-trust-diff)
    ("g" "Dependency graph" slender-graph)
    ("T" "Timing" slender-timing)
    ("h" "Call hierarchy" slender-call-hierarchy)
    ("o" "Preview" slender-preview)]
   ["Help"
    ("?" "Explain error" slender-explain)
    ("d" "Doctor" slender-doctor)
    ("R" "Recheck file" slender-restart-file)
    ("S" "Restart server" slender-restart-server)
    ("C" "Stop or resume checking" slender-abort)
    ("U" "Record a run and step it" slender-trace)
    ("V" "Test the statements" slender-spec-check)
    ("H" "Pin simp and grind" slender-harden)
    ("M" "Read the manual" slender-manual)
    ("F" "First steps: koans" slender-koans)
    ("=" "Semantic diff" slender-semantic-diff)
    ("%" "Time each tactic" slender-profile)
    ("E" "Watch an expression" slender-watch-add)
    ("W" "Clear watches" slender-watch-clear)
    ("k" "How to type this" slender-input-show)]])

(provide 'slender-help)
;;; slender-help.el ends here
