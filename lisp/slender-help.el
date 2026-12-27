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
(require 'flymake)
(require 'slender-panel)
(require 'slender-diag)
(require 'slender-download)

(defvar slender-program)
(defvar slender-start-server)
(defvar slender-diagnostics-ui)
(defvar slender-diag--items)
(declare-function slender--root "slender")
(declare-function slender-restart-server "slender")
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

(defun slender-doctor--build ()
  "Return what the configured binary says it is, such as its version and commit."
  (or (when (executable-find slender-program)
        (with-temp-buffer
          (and (eql 0 (call-process slender-program nil t nil "version"))
               (progn (goto-char (point-min))
                      (buffer-substring (point) (line-end-position))))))
      "slender 0.2.1 or older"))

(defun slender-doctor--pin (root)
  "Return the toolchain pinned in ROOT, or nil."
  (let ((file (expand-file-name "lean-toolchain" root)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (string-trim (buffer-string))))))

(defun slender-doctor--start ()
  "Let slender start servers, and start the one of this buffer."
  (setq slender-start-server t)
  (slender-restart-server))

(defun slender-doctor--show ()
  "Turn the display of diagnostics in this buffer on again."
  (slender-diag-enable)
  (when (bound-and-true-p flymake-mode)
    ;; Only turning the mode on anew forgets that a backend was disabled.
    (flymake-mode -1)
    (flymake-mode 1)
    (flymake-start)))

(defun slender-doctor--diagnostics-shown-p ()
  "Return non-nil when what the server reports can be seen in this buffer."
  (pcase slender-diagnostics-ui
    ('flymake (and (bound-and-true-p flymake-mode)
                   (memq 'slender-diag-backend (flymake-running-backends))
                   (not (memq 'slender-diag-backend (flymake-disabled-backends)))))
    ('flycheck (bound-and-true-p flycheck-mode))
    (_ t)))

(defun slender-doctor--findings ()
  "Return findings of this buffer as (OK TEXT REMEDY LABEL FIX).
LABEL names the button that calls FIX in this buffer."
  (let* ((root (slender--root))
         (version (slender-doctor--version))
         (pin (slender-doctor--pin root))
         (expected (slender--server-command root))
         (running (and slender--conn
                       (process-live-p (slender-conn-process slender--conn))
                       (process-command (slender-conn-process slender--conn)))))
    (list
     (list (and slender-start-server t)
           (format "server enabled: %s" slender-start-server)
           "set `slender-start-server'; in Doom add +lsp to :lang lean"
           "Start it in this session" #'slender-doctor--start)
     (list (and version t)
           (format "binary %s: %s" (abbreviate-file-name slender-program) (if version (format "%s, Lean %s" (slender-doctor--build) version)
                                                                      "not found"))
           "the released one can be downloaded; the manual says how to build it"
           "Download it" #'slender-download)
     (list (or (not pin) (not version) (string-suffix-p version pin)
               (slender--pinned-command root))
           (format "toolchain of %s: %s" (abbreviate-file-name root) (or pin "none pinned"))
           (format "the binary is Lean %s: reopen this file to build slender for this version, see *slender-build*"
                   version))
     (list (and running (equal running expected))
           (format "running %s" (if running
                                    (string-join (mapcar #'abbreviate-file-name running) " ")
                                  "nothing"))
           (format "expected %s. %s"
                   (if expected (string-join (mapcar #'abbreviate-file-name expected) " ")
                     "no Lean anywhere")
                   (let ((b (get-buffer " *slender-stderr*")))
                     (if b (with-current-buffer b
                             (string-trim (buffer-substring-no-properties
                                           (max (point-min) (- (point-max) 300)) (point-max))))
                       "")))
           (and expected "Restart the server") #'slender-restart-server)
     (list (slender-server-p)
           (format "rich features: %s" (if (slender-server-p) "yes" "no"))
           (if running "this project runs the stock Lean server, see the lines above"
             "no server is running, see the line above"))
     (list slender--attached
           (format "document open on the server: %s" (if slender--attached "yes" "no"))
           "the server has not answered yet, or failed to start")
     (list (null slender-rpc-errors)
           (format "handler errors: %d" (length slender-rpc-errors))
           (format "first: %S" (car slender-rpc-errors)))
     (let ((shown (slender-doctor--diagnostics-shown-p)))
       (list shown
             (format "diagnostics through %s: %s" slender-diagnostics-ui
                     (if shown "shown" "not shown in the text"))
             "the goal panel has them, but nothing is underlined"
             "Show them" #'slender-doctor--show)))))

(defvar-local slender-doctor--buffer nil "The buffer this report is about.")

(defvar-keymap slender-doctor-mode-map
  :parent (make-composed-keymap button-buffer-map special-mode-map)
  "w" #'slender-doctor-copy)

(define-derived-mode slender-doctor-mode special-mode "Doctor"
  "What `slender-doctor' found."
  (setq-local revert-buffer-function
              (lambda (&rest _)
                (unless (buffer-live-p slender-doctor--buffer)
                  (user-error "The buffer of this report is gone"))
                (with-current-buffer slender-doctor--buffer (slender-doctor))))
  (setq-local word-wrap t truncate-lines nil))

(defun slender-doctor ()
  "Show what this buffer is running, and the remedy for what is wrong.
Where slender can put it right, a button does."
  (interactive)
  (let ((findings (slender-doctor--findings)) (origin (current-buffer)))
    (with-current-buffer (get-buffer-create "*slender-doctor*")
      (slender-doctor-mode)
      (setq slender-doctor--buffer origin)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (pcase-dolist (`(,ok ,text ,remedy ,label ,fix) findings)
          (insert (propertize (if ok "✓ " "✗ ") 'face (if ok 'success 'error)) text "\n")
          (unless ok
            (insert "    " remedy "\n")
            (when label
              (insert "    ")
              (insert-text-button label 'follow-link t
                                  'action (lambda (_)
                                            (with-current-buffer origin (funcall fix))
                                            (message "%s: done or under way.  g checks again" label)))
              (insert "\n"))))
        (insert "\n" (propertize "g checks again, w copies this for a bug report, q closes"
                                'face 'shadow)
                "\n"))
      (goto-char (point-min))
      (display-buffer (current-buffer)))))

(defun slender-doctor-copy ()
  "Copy the report with the versions of slender and Emacs, for a bug report."
  (interactive)
  (kill-new (format "slender %s, Emacs %s, %s\n\n%s" slender-version emacs-version
                    system-configuration
                    (buffer-substring-no-properties
                     (point-min) (save-excursion (goto-char (point-max)) (forward-line -2) (point)))))
  (message "Copied.  It names directories: read it before you post it"))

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
    ("Z" "Map of the file" slender-map-mode)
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
    ("*" "Every file of the project" slender-overview)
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
    ("M" "Read the manual" slender-info)
    ("F" "First steps: koans" slender-koans)
    ("=" "Semantic diff" slender-semantic-diff)
    ("%" "Time each tactic" slender-profile)
    ("E" "Watch an expression" slender-watch-add)
    ("W" "Clear watches" slender-watch-clear)
    ("k" "How to type this" slender-input-show)]])

(provide 'slender-help)
;;; slender-help.el ends here
