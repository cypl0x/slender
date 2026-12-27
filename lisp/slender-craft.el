;;; slender-craft.el --- editing that understands Lean  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Motion by declaration, outline, selection by syntax, a lens showing the goal beside each
;; tactic, stepping through a proof, and refactorings that only return what elaborated:
;; case split, proof minimization, fixing a whole file.  Also a trust audit: which axioms
;; each declaration rests on, and whether a `sorry' is hiding in what it depends on.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'grep)
(require 'outline)
(require 'tabulated-list)
(require 'slender-panel)
(require 'slender-nav)

(defvar slender--top-level)
(defvar slender-diag--items)
(defvar slender-progress)
(defvar slender-program)
(defvar slender-lens-mode)
(declare-function slender-doc-range "slender-doc")
(declare-function slender--root "slender")
(declare-function slender-timing-entries "slender-diag")

;;; Declarations

(defun slender-beginning-of-defun (&optional arg)
  "Move to the start of the ARGth previous command.  Return non-nil on success."
  (let ((case-fold-search nil))
    (re-search-backward (concat "^" slender--top-level) nil 'move (or arg 1))))

(defun slender-end-of-defun ()
  "Move to the end of this command."
  (let ((case-fold-search nil))
    (end-of-line)
    (if (re-search-forward (concat "^" slender--top-level) nil 'move)
        (progn (beginning-of-line) (skip-chars-backward " \t\n"))
      (skip-chars-backward " \t\n"))
    (forward-line 1)))

(defun slender-current-defun ()
  "Return the name of the declaration at point."
  (save-excursion
    (end-of-line)
    (when (and (slender-beginning-of-defun)
               (re-search-forward
                "\\_<\\(?:theorem\\|def\\|abbrev\\|structure\\|class\\|inductive\\|instance\\|lemma\\)\\_>[ \t]+\\([^ \t\n(:{[]+\\)"
                (pos-eol) t))
      (match-string-no-properties 1))))

(defconst slender--outline-regexp
  (concat "\\(?:namespace\\|section\\|/-!\\|"
          "\\(?:@\\[.*\\]\\s-*\\)?\\(?:private \\|protected \\|noncomputable \\|partial \\|unsafe \\)*"
          "\\(?:theorem\\|def\\|abbrev\\|structure\\|class\\|inductive\\|instance\\|example\\)\\)\\_>")
  "Commands shown by `outline-minor-mode'.")

(defun slender--outline-level ()
  "Return 1 for scopes, 2 for declarations."
  (if (looking-at-p "namespace\\|section\\|/-!") 1 2))

;;; Lake

(defconst slender--compile-regexp
  '(lean "^\\(?:\\(error\\)\\|\\(warning\\)\\|\\(info\\)\\): \\([^ \n:]+\\.lean\\):\\([0-9]+\\):\\([0-9]+\\):"
         4 5 6 (2 . 3))
  "Lake output for `compilation-mode'.")

(with-eval-after-load 'compile
  (add-to-list 'compilation-error-regexp-alist-alist slender--compile-regexp)
  (add-to-list 'compilation-error-regexp-alist 'lean))

(defun slender-lake-command ()
  "Return the command starting Lake, as a list."
  (if (executable-find slender-program)
      (list slender-program "lake")
    (list "lake")))

(defun slender-lake-build ()
  "Run `lake build' in this project, with errors as `next-error' targets."
  (interactive)
  (let ((default-directory (slender--root)))
    (compile (mapconcat #'shell-quote-argument
                        (append (slender-lake-command) '("--no-ansi" "build")) " "))))

;;; Runnables

(defvar slender-run--last (make-hash-table :test #'equal)
  "The last command run in each project, as (COMMAND . INTERACTIVE), by root.")

(defun slender-run--targets (text toml)
  "Return what the lakefile TEXT declares, as a list of (KIND . NAME).
KIND is `exe', `lib', `script' or `test'.  TOML says that TEXT is a
lakefile.toml and not a lakefile.lean."
  (let (out)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (if toml
          (while (re-search-forward "^\\[\\[lean_\\(exe\\|lib\\)\\]\\]" nil t)
            (let ((kind (intern (match-string 1)))
                  (end (save-excursion (if (re-search-forward "^\\[" nil t) (point) (point-max)))))
              (when (re-search-forward "^name\\s-*=\\s-*\"\\([^\"]+\\)\"" end t)
                (push (cons kind (match-string 1)) out))))
        (while (re-search-forward
                "^\\(lean_exe\\|lean_lib\\|script\\)\\s-+«?\\([^ \t\n»]+\\)" nil t)
          (push (cons (pcase (match-string 1)
                        ("lean_exe" 'exe) ("lean_lib" 'lib) (_ 'script))
                      (match-string 2))
                out)))
      (goto-char (point-min))
      (when (re-search-forward "^\\(?:@\\[test_driver\\]\\|testDriver\\s-*=\\)" nil t)
        (push (cons 'test "test") out)))
    (nreverse out)))

(defun slender-run--candidates ()
  "Return the runnables here, as a list of (LABEL COMMAND INTERACTIVE).
The program of this file comes first, then what the lakefile declares."
  (let* ((root (slender--root))
         (lake (slender-lake-command))
         (lean (if (executable-find slender-program) (list slender-program "lean") '("lean")))
         (file (seq-find #'file-exists-p
                         (list (expand-file-name "lakefile.lean" root)
                               (expand-file-name "lakefile.toml" root))))
         (targets (and file (slender-run--targets
                             (with-temp-buffer (insert-file-contents file) (buffer-string))
                             (string-suffix-p ".toml" file)))))
    (append
     (and buffer-file-name
          (save-excursion
            (goto-char (point-min))
            (re-search-forward "^\\(?:unsafe \\|partial \\)*def main\\_>" nil t))
          (list (list (format "main of %s" (file-name-nondirectory buffer-file-name))
                      (append lake '("env") lean
                              (list "--run" (file-relative-name buffer-file-name root)))
                      t)))
     (mapcar (pcase-lambda (`(,kind . ,name))
               (pcase kind
                 ('exe (list (format "exe %s" name) (append lake (list "exe" name)) t))
                 ('script (list (format "script %s" name) (append lake (list "run" name)) t))
                 ('lib (list (format "build %s" name) (append lake (list "--no-ansi" "build" name)) nil))
                 (_ (list "test" (append lake '("--no-ansi" "test")) nil))))
             targets)
     (list (list "build" (append lake '("--no-ansi" "build")) nil)))))

(defun slender-run--start (root command interactive)
  "Run COMMAND, a string, in ROOT; INTERACTIVE gives the program a terminal."
  (puthash root (cons command interactive) slender-run--last)
  (let ((default-directory root))
    (compile command interactive)))

(defun slender-run (&optional ask)
  "Run a program of this project: the `main' of this file, or a Lake target.
The choices are the `main' of the file, when it has one, each
executable, script and library of the lakefile, the test driver, and
the whole build.  With a prefix argument ASK for arguments to pass.
Output goes to a compilation buffer: errors are `next-error' targets,
and a program that reads its input can be typed to.
`slender-rerun' runs the same again."
  (interactive "P")
  (let* ((root (slender--root))
         (all (slender-run--candidates))
         (labels (mapcar #'car all))
         (choice (completing-read
                  (format "Run (default %s): " (car labels))
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action labels string pred)))
                  nil t nil nil (car labels)))
         (entry (assoc choice all))
         (args (if ask (read-string (format "Arguments for %s: " choice)) ""))
         (command (concat (mapconcat #'shell-quote-argument (nth 1 entry) " ")
                          (if (string-empty-p args) "" (concat " " args)))))
    (slender-run--start root command (nth 2 entry))))

(defun slender-rerun ()
  "Run again what `slender-run' ran last in this project."
  (interactive)
  (let* ((root (slender--root))
         (last (or (gethash root slender-run--last)
                   (user-error "Nothing was run here yet: M-x slender-run"))))
    (slender-run--start root (car last) (cdr last))))

;;; Selection by syntax

(defvar-local slender--selection nil "Ranges (BEG . END) of the current walk, innermost first.")
(defvar-local slender--selection-index 0 "Position in `slender--selection'.")

(defun slender--selection-chain (node)
  "Flatten the SelectionRange NODE, innermost first."
  (let (out)
    (while node
      (push (slender-doc-range (plist-get node :range)) out)
      (setq node (plist-get node :parent)))
    (nreverse out)))

(defcustom slender-selection-show-type t
  "Whether growing the selection shows the type of what is selected."
  :type 'boolean :group 'slender)

(defun slender--select (index)
  "Show range INDEX of the walk."
  (setq slender--selection-index index)
  (pcase-let ((`(,beg . ,end) (nth index slender--selection)))
    (goto-char end)
    (push-mark beg t t)
    (setq deactivate-mark nil)
    (when slender-selection-show-type (slender--selection-type beg end))))

(defun slender--selection-type (beg end)
  "Show the type of the term from BEG to END in the echo area, if it is one.
As merlin does while the selection grows, so that each step says what it took."
  (let ((range (list :start (slender-doc-position beg) :end (slender-doc-position end)))
        (buffer (current-buffer)))
    (slender-rpc-call
     "Slender.rangeType" (list :range range) (plist-get range :start)
     (lambda (ty)
       (when (and (stringp ty) (not (string-empty-p ty)) (buffer-live-p buffer)
                  (eq buffer (window-buffer (selected-window))))
         (message "%s" (concat (propertize ": " 'face 'shadow) ty)))))))

(defun slender--syntax-chain ()
  "Return the ranges (BEG . END) of the syntax around point, innermost first."
  (slender-doc-flush)
  (let ((r (slender-rpc-request-sync
            slender--conn "textDocument/selectionRange"
            (list :textDocument (slender-doc-identifier)
                  :positions (vector (slender-doc-position)))
            5)))
    (cl-remove-duplicates
     (cl-remove-if (lambda (c) (= (car c) (cdr c))) (slender--selection-chain (aref r 0)))
     :test #'equal :from-end t)))

(defun slender-expand-selection ()
  "Select the syntax around point, then what encloses it."
  (interactive)
  (if (and (eq last-command 'slender-expand-selection) slender--selection)
      (slender--select (min (1+ slender--selection-index) (1- (length slender--selection))))
    (setq slender--selection (or (slender--syntax-chain) (user-error "No syntax here")))
    (slender--select 0)))

(defun slender-contract-selection ()
  "Undo one step of `slender-expand-selection'."
  (interactive)
  (when (and slender--selection (> slender--selection-index 0))
    (slender--select (1- slender--selection-index))
    (setq this-command 'slender-expand-selection)))

;;; Synchronous RPC

(defun slender--call (method params &optional timeout)
  "Call RPC METHOD with PARAMS at point and wait up to TIMEOUT seconds."
  (slender-require-server)
  (slender-doc-flush)
  (let* ((done nil) (value nil) (failure nil) (pos (slender-doc-position))
         (deadline (+ (float-time) (or timeout 20))))
    (slender-rpc-call method params pos
                      (lambda (r) (setq value r done t))
                      (lambda (e) (setq failure (plist-get e :message) done t)))
    (while (and (not done) (< (float-time) deadline))
      (when (input-pending-p)
        (user-error "%s: cancelled by input" method))
      (accept-process-output nil 0.01))
    (when failure (user-error "%s" failure))
    (unless done (user-error "%s timed out" method))
    value))

;;; Proof lens

(defface slender-lens '((t :inherit shadow :slant italic)) "Goals beside tactics."
  :group 'slender-faces)
(defface slender-lens-done '((t :inherit success)) "Goal closed." :group 'slender-faces)

(defcustom slender-lens-width 70
  "Longest goal shown beside a tactic."
  :type 'natnum :group 'slender)

(defvar-local slender-lens--overlays nil "Overlays of the lens.")
(defvar-local slender-lens--timer nil "Timer coalescing refreshes.")

(defun slender-lens--clear ()
  "Remove the lens."
  (mapc #'delete-overlay slender-lens--overlays)
  (setq slender-lens--overlays nil))

(defun slender-lens--show (items)
  "Show ITEMS beside their lines."
  (slender-lens--clear)
  (save-excursion
    (cl-loop
     for it across items do
     (goto-char (point-min))
     (forward-line (plist-get it :line))
     (let* ((goals (plist-get it :goals))
            (text (if (= goals 0)
                      (propertize "  ✓" 'face 'slender-lens-done)
                    (propertize
                     (concat "  ⊢ "
                             (truncate-string-to-width
                              (replace-regexp-in-string "[ \n]+" " " (plist-get it :target))
                              slender-lens-width nil nil "…")
                             (if (> goals 1) (format "  (+%d)" (1- goals)) ""))
                     'face 'slender-lens)))
            (o (make-overlay (pos-eol) (pos-eol))))
       (overlay-put o 'after-string text)
       (push o slender-lens--overlays)))))

(defun slender-lens--refresh ()
  "Fetch the lens for the declaration at point."
  (when (and slender-lens-mode slender--attached (not slender-progress))
    (let ((buffer (current-buffer)) (pos (slender-doc-position)))
      (slender-rpc-call "Slender.proofLens" (list :position pos) pos
                        (lambda (items)
                          (when (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (slender-lens--show items))))))))

(defun slender-lens--schedule ()
  "Refresh the lens when point rests."
  (when slender-lens--timer (cancel-timer slender-lens--timer))
  (setq slender-lens--timer
        (run-with-idle-timer 0.3 nil
                             (let ((buffer (current-buffer)))
                               (lambda ()
                                 (when (buffer-live-p buffer)
                                   (with-current-buffer buffer
                                     (slender-lens--refresh))))))))

(define-minor-mode slender-lens-mode
  "Show the goal beside each tactic of the declaration at point."
  :lighter " Lens"
  (if slender-lens-mode
      (progn (add-hook 'post-command-hook #'slender-lens--schedule nil t)
             (add-hook 'slender-diag-update-hook #'slender-lens--schedule nil t)
             (slender-lens--schedule))
    (remove-hook 'post-command-hook #'slender-lens--schedule t)
    (remove-hook 'slender-diag-update-hook #'slender-lens--schedule t)
    (slender-lens--clear)))

(defun slender-document-goals ()
  "List the goal after every tactic line of the whole file, in a buffer.
A number jumps to its line.  The file is checked to its end first."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let ((buffer (current-buffer)) (pos (slender-doc-position)))
    (message "Collecting the goals of the whole file…")
    (slender-rpc-call
     "Slender.documentLens" (list :position pos) pos
     (lambda (items)
       (when (buffer-live-p buffer)
         (slender--document-goals-show buffer (append items nil))))
     (lambda (e) (message "Collecting goals failed: %s" (plist-get e :message))))))

(defun slender--document-goals-show (source items)
  "Show ITEMS, lens items of the buffer SOURCE, one tactic line each."
  (let ((texts (with-current-buffer source
                 (mapcar (lambda (item)
                           (save-excursion
                             (goto-char (point-min))
                             (forward-line (plist-get item :line))
                             (string-trim (buffer-substring-no-properties
                                           (pos-bol) (pos-eol)))))
                         items))))
    (with-current-buffer (get-buffer-create (format "*slender-goals: %s*" (buffer-name source)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (cl-loop for item in items for text in texts do
                 (let ((line (plist-get item :line))
                       (goals (plist-get item :goals)))
                   (insert (make-string (max 0 (- 4 (length (number-to-string (1+ line))))) ?\s))
                   (insert-text-button (number-to-string (1+ line))
                                       'follow-link t
                                       'action (lambda (_)
                                                 (pop-to-buffer source)
                                                 (goto-char (point-min))
                                                 (forward-line line)))
                   (insert "  " text "\n      "
                           (cond
                            ;; `sorry' closes its goal without proving it.
                            ((and (= goals 0) (string-match-p "\\_<\\(sorry\\|admit\\)\\_>" text))
                             (propertize "✗ closed by sorry, unproved" 'face 'error))
                            ((= goals 0)
                             (propertize "✓ no goals" 'face 'slender-lens-done))
                            (t
                             (concat (propertize "⊢ " 'face 'slender-goal-turnstile)
                                     (plist-get item :target)
                                     (if (> goals 1) (format "   (and %d more)" (1- goals)) ""))))
                           "\n"))))
      (special-mode)
      ;; TAB and S-TAB from link to link.
      (use-local-map (make-composed-keymap button-buffer-map special-mode-map))
      (goto-char (point-min))
      (display-buffer (current-buffer))))
  (message "Goals after %d tactic lines" (length items)))


;;; Stepping

(defun slender--steps ()
  "Return the tactics of the declaration at point as (POS . STEP), in source order."
  (let ((steps (slender--call "Slender.proofTree" (list :position (slender-doc-position)))))
    (sort (cl-map 'list (lambda (s)
                          (cons (slender-doc-pos (list :line (plist-get s :line)
                                                       :character (plist-get s :character)))
                                s))
                  steps)
          (lambda (a b) (< (car a) (car b))))))

(defun slender--step-report (step)
  "Say what STEP does to the goals."
  (message "%s  [%d → %d goals]" (plist-get step :text)
           (plist-get step :goalsBefore) (plist-get step :goalsAfter)))

(defun slender-step-forward ()
  "Move to the next tactic of this proof.  The panel follows."
  (interactive)
  (let ((next (cl-find-if (lambda (s) (> (car s) (point))) (slender--steps))))
    (unless next (user-error "End of proof"))
    (goto-char (car next))
    (slender--step-report (cdr next))))

(defun slender-step-backward ()
  "Move to the previous tactic of this proof.  The panel follows."
  (interactive)
  (let ((prev (cl-find-if (lambda (s) (< (car s) (point))) (reverse (slender--steps)))))
    (unless prev (user-error "Start of proof"))
    (goto-char (car prev))
    (slender--step-report (cdr prev))))

;;; Next step

(defun slender-next-step ()
  "Show what each next tactic would leave as goal, and insert the chosen one.
Every line comes from elaborating that tactic on a private copy."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let* ((pos (save-excursion (back-to-indentation) (point)))
         (actions (append
                   (slender-rpc-request-sync
                    slender--conn "textDocument/codeAction"
                    (list :textDocument (slender-doc-identifier)
                          :range (list :start (slender-doc-position pos)
                                       :end (slender-doc-position pos))
                          :context (list :diagnostics [] :only ["source.slender.step"]))
                    30)
                   nil))
         ;; The prompt says what these are, so the arrow of the titles goes.
         (table (mapcar (lambda (a) (cons (string-remove-prefix "→ " (plist-get a :title)) a))
                        actions)))
    (unless table (user-error "No step works here"))
    (slender--perform-action
     (cdr (assoc (completing-read "Next step: " table nil t nil nil (caar table)) table)))))

;;; Case split

(defun slender--sorry-bounds ()
  "Return the bounds of a `sorry' at point, or nil."
  (let ((bounds (bounds-of-thing-at-point 'symbol)))
    (and bounds (equal (buffer-substring-no-properties (car bounds) (cdr bounds)) "sorry")
         bounds)))

(defun slender--edit-range ()
  "Return the LSP range a generated tactic replaces at point."
  (let ((bounds (or (slender--sorry-bounds)
                    ;; Point in the indentation, as evil's `G' leaves it: the `sorry' of the line.
                    (and (<= (current-column) (current-indentation))
                         (save-excursion (back-to-indentation) (slender--sorry-bounds))))))
    (if (and bounds (equal (buffer-substring-no-properties (car bounds) (cdr bounds)) "sorry"))
        (list :start (slender-doc-position (car bounds)) :end (slender-doc-position (cdr bounds)))
      (let ((pos (save-excursion (back-to-indentation) (point))))
        (list :start (slender-doc-position pos) :end (slender-doc-position pos))))))

(defun slender-case-split (name)
  "Split on the variable NAME: one verified alternative per constructor.
Replaces a `sorry' at point.  Recursive types get `induction'."
  (interactive "sSplit on: ")
  (let* ((range (slender--edit-range))
         (r (slender--call "Slender.caseSplit"
                           (list :position (slender-doc-position) :name name :range range))))
    (unless (plist-get r :ok) (user-error "%s" (plist-get r :message)))
    (slender--apply-text-edits (vector (list :range range :newText (plist-get r :newText))))))

(defun slender-lemma-steps (name)
  "Apply the lemma NAME here and write down the goals it leaves, one step each.
Replaces a `sorry' at point.  Each goal is stated with `show', and the
whole is checked by Lean before it is inserted, as Metamath's mmj2
derives steps by unification."
  (interactive (list (read-string "Lemma: ")))
  (let* ((range (slender--edit-range))
         (r (slender--call "Slender.lemmaSteps"
                           (list :position (slender-doc-position) :name name :range range))))
    (unless (plist-get r :ok) (user-error "%s" (plist-get r :message)))
    (slender--apply-text-edits (vector (list :range range :newText (plist-get r :newText))))))


;;; Add clause

(defconst slender--clause-keyword
  (concat "^[ \t]*\\(?:@\\[[^]\n]*\\][ \t\n]*\\)?"
          "\\(?:\\(?:private\\|protected\\|noncomputable\\|partial\\|unsafe\\)[ \t]+\\)*"
          "\\(def\\|theorem\\|lemma\\|abbrev\\|instance\\|example\\)\\_>")
  "The start of a declaration that `slender-add-clause' gives a body.")

(defun slender--signature ()
  "Return (KIND BINDERS TYPE END) of the declaration without a body around point.
BINDERS is what stands between its name and the colon, TYPE what
follows the colon, END where the declaration ends."
  (save-excursion
    (end-of-line)
    (unless (re-search-backward slender--clause-keyword nil t)
      (user-error "No declaration here"))
    (let* ((kind (match-string-no-properties 1))
           (start (match-end 1))
           (end (save-excursion
                  (goto-char start)
                  (goto-char (if (re-search-forward "^[ \t]*$" nil t) (match-beginning 0)
                               (point-max)))
                  (skip-chars-backward " \t\n")
                  (point)))
           (depth 0) colon after-name)
      (goto-char start)
      (skip-chars-forward " \t\n")
      (skip-chars-forward "^ \t\n:({[")
      (setq after-name (point))
      (while (and (< (point) end) (not colon))
        (let ((c (char-after)))
          (cond ((memq c '(?\( ?\[ ?\{ ?⟨)) (setq depth (1+ depth)))
                ((memq c '(?\) ?\] ?\} ?⟩)) (setq depth (1- depth)))
                ((and (eq c ?:) (= depth 0))
                 (when (eq (char-after (1+ (point))) ?=)
                   (user-error "This declaration has a body already"))
                 (setq colon (point)))))
        (forward-char 1))
      (unless colon (user-error "This declaration has no type after a colon"))
      (let ((type (buffer-substring-no-properties (1+ colon) end)))
        (when (string-match-p ":=\\|^[ \t]*|\\|\\_<where\\_>" type)
          (user-error "This declaration has a body already"))
        (list kind (string-trim (buffer-substring-no-properties after-name colon))
              (string-trim type) end)))))

(defun slender-add-clause ()
  "Give the declaration at point, which has only its signature, a first body.
A definition whose type still takes arguments gets a clause naming
each: `def f : Nat → Bool → Nat' gets `| n, b => sorry'.  A theorem gets
`:= by', an `intro' of its hypotheses and `sorry'.  Lean reads the type
for this, so the names follow the types and those the signature gives.
Point ends on the `sorry': `slender-case-split' goes on from there, as
Idris adds a clause and then splits it."
  (interactive "*")
  (pcase-let* ((`(,kind ,binders ,type ,end) (slender--signature))
               (r (slender--call "Slender.clause"
                                 (list :position (slender-doc-position)
                                       :binders binders :type type)))
               (names (append (plist-get r :names) nil)))
    (unless (eq (plist-get r :ok) t)
      (user-error "%s" (string-trim (plist-get r :message))))
    (goto-char end)
    (insert (cond ((member kind '("theorem" "lemma"))
                   (concat " := by\n"
                           (if names (format "  intro %s\n" (string-join names " ")) "")
                           "  sorry"))
                  (names (format "\n  | %s => sorry" (string-join names ", ")))
                  (t " :=\n  sorry")))
    (search-backward "sorry")))

;;; Holes

(defconst slender--hole-regexp "\\_<\\(?:sorry\\|admit\\)\\_>\\|\\?_\\_>"
  "What stands where a proof or term is still missing.")

(defun slender--holes ()
  "Return the holes of this buffer as (BEG . END), in order.
A `sorry' in a comment or a string is none."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (let (out)
        (while (re-search-forward slender--hole-regexp nil t)
          (let ((beg (match-beginning 0)) (end (match-end 0)))
            (unless (save-excursion (save-match-data (nth 8 (syntax-ppss beg))))
              (push (cons beg end) out))))
        (nreverse out)))))

(defun slender--hole-here ()
  "Return the hole at point, or else the first one of this line, or nil."
  (let ((holes (slender--holes)) (p (point)) (bol (pos-bol)) (eol (pos-eol)))
    (or (seq-find (lambda (h) (<= (car h) p (cdr h))) holes)
        (seq-find (lambda (h) (<= bol (car h) eol)) holes))))

(defun slender--hole-goal (pos)
  "Return the goal of the hole at POS as text, or nil.  Waits for Lean."
  (let* ((params (slender-doc-position-params pos))
         (ask (lambda (method)
                (ignore-errors (slender-rpc-request-sync slender--conn method params 3))))
         (goals (plist-get (funcall ask "$/lean/plainGoal") :goals)))
    (if (and goals (> (length goals) 0))
        (aref goals 0)
      (plist-get (funcall ask "$/lean/plainTermGoal") :goal))))

(defun slender--hole-announce (pos note)
  "Show the goal of the hole at POS in the echo area once Lean has it, after NOTE."
  (when (and slender--conn (slender-server-p))
    (slender-doc-flush)
    (let* ((buffer (current-buffer))
           (conn slender--conn)
           (params (slender-doc-position-params pos))
           ;; Answers arrive in whatever buffer is current then.
           (show (lambda (goal)
                   (when (and goal (buffer-live-p buffer) (eq buffer (window-buffer))
                              (= (with-current-buffer buffer (point)) pos))
                     (message "%s%s" note (slender--code goal))))))
      (slender-rpc-request
       conn "$/lean/plainGoal" params
       (lambda (r)
         (let ((goals (plist-get r :goals)))
           (if (and goals (> (length goals) 0))
               (funcall show (aref goals 0))
             (slender-rpc-request
              conn "$/lean/plainTermGoal" params
              (lambda (r) (funcall show (plist-get r :goal)))))))))))

(defun slender--hole-move (forward)
  "Go to the next hole, or the previous one unless FORWARD, around the ends."
  (let* ((holes (or (slender--holes) (user-error "No holes in this file")))
         (p (point))
         (found (if forward (seq-find (lambda (h) (> (car h) p)) holes)
                  (seq-find (lambda (h) (< (car h) p)) (reverse holes))))
         (hole (or found (if forward (car holes) (car (last holes)))))
         (note (format "Hole %d of %d%s\n" (1+ (seq-position holes hole)) (length holes)
                       (if found "" ", wrapped around"))))
    (push-mark nil t)
    (goto-char (car hole))
    (message "%s" (string-trim note))
    (slender--hole-announce (car hole) note)))

(defun slender-next-hole ()
  "Go to the next `sorry', `admit' or `?_', and show its goal.
As agda2-mode goes from goal to goal: the holes are what is left to do."
  (interactive)
  (slender--hole-move t))

(defun slender-previous-hole ()
  "Go to the previous `sorry', `admit' or `?_', and show its goal."
  (interactive)
  (slender--hole-move nil))

(defun slender-give (text)
  "Fill the hole at point with TEXT, once Lean has checked that it fits.
The hole is a `sorry', `admit' or `?_' at point, or the first of the
line.  Lean elaborates the declaration with TEXT in its place; when
that fails nothing is written and the error is shown, as agda2-mode
refuses a term that does not fit its goal.  A term given
for an argument or an operand goes in parentheses, so that it stays
one term.  TEXT may hold holes of its own."
  (interactive
   (progn
     (slender-require-server)
     (unless (slender--hole-here) (user-error "No hole on this line"))
     (list (read-string "Give: "))))
  (slender-require-server)
  (let* ((hole (or (slender--hole-here) (user-error "No hole on this line")))
         (range (list :start (slender-doc-position (car hole))
                      :end (slender-doc-position (cdr hole))))
         (r (slender--call "Slender.give"
                           (list :position (slender-doc-position (car hole))
                                 :name text :range range))))
    (unless (eq (plist-get r :ok) t)
      (user-error "Lean refuses it: %s" (plist-get r :message)))
    (slender--apply-text-edits (vector (list :range range :newText (plist-get r :newText))))
    (slender-holes--follow)
    (message (if (eq (plist-get r :complete) t) "Given; nothing is left open in this declaration"
               "Given; the declaration still has a hole"))))

(defun slender-holes--follow ()
  "Bring a shown list of the holes of this buffer up to date, once Emacs is idle."
  (when-let* ((list (get-buffer (format "*slender-holes: %s*" (buffer-name))))
              ((get-buffer-window list t)))
    (run-with-idle-timer
     0.3 nil
     (lambda ()
       (when (and (buffer-live-p list)
                  (buffer-live-p (buffer-local-value 'slender-holes--source list)))
         (with-current-buffer list
           (let ((window (get-buffer-window list t)))
             (slender-holes--render)
             (when window (set-window-point window (point))))))))))

(defvar-local slender-holes--source nil "Buffer whose holes this list shows.")

(defun slender-holes--render ()
  "Draw the holes of the source buffer, each with its goal."
  (let* ((source slender-holes--source)
         (rows (with-current-buffer source
                 (slender-doc-flush)
                 (mapcar (lambda (h)
                           (list (copy-marker (car h))
                                 (line-number-at-pos (car h) t)
                                 (buffer-substring-no-properties (car h) (cdr h))
                                 (slender--hole-goal (car h))))
                         (slender--holes))))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (format "%d hole(s) in %s.  " (length rows) (buffer-name source))
            (substitute-command-keys
             "\\<slender-holes-mode-map>\\[slender-holes-goto] goes there, \\[slender-holes-refresh] again.\n"))
    (dolist (row rows)
      (pcase-let ((`(,marker ,line ,text ,goal) row))
        (let ((beg (point)))
          (insert "\n" (format "%5d  " line) (propertize text 'face 'font-lock-warning-face) "\n")
          (when goal
            (insert (replace-regexp-in-string "^" "       " (slender--code goal)) "\n"))
          (put-text-property beg (point) 'slender-hole marker))))
    (goto-char (point-min))
    (forward-line 2)))

(defun slender-holes-goto ()
  "Go to the hole on this line."
  (interactive)
  (let ((marker (or (get-text-property (point) 'slender-hole) (user-error "No hole here"))))
    (pop-to-buffer (marker-buffer marker))
    (goto-char marker)))

(defun slender-holes-refresh ()
  "List the holes again."
  (interactive)
  (unless (buffer-live-p slender-holes--source) (user-error "The buffer is gone"))
  (slender-holes--render))

(defvar-keymap slender-holes-mode-map
  :doc "Keymap of the list of holes."
  "RET" #'slender-holes-goto
  "g" #'slender-holes-refresh)

(define-derived-mode slender-holes-mode special-mode "Slender-Holes"
  "Mode of the list `slender-holes' shows.")

(defun slender-holes ()
  "List the holes of this file, each with its goal.
Holes are `sorry', `admit' and `?_': what is left to do, as the goals
of an Agda file are."
  (interactive)
  (slender-require-server)
  (let ((source (current-buffer)))
    (with-current-buffer (get-buffer-create (format "*slender-holes: %s*" (buffer-name source)))
      (slender-holes-mode)
      (setq slender-holes--source source)
      (slender-holes--render)
      (pop-to-buffer (current-buffer))
      (goto-char (point-min))
      (forward-line 2))))

;;; Tests

(defconst slender-tests--regexp "^[ \t]*\\(#guard_msgs\\|#guard_expr\\|#guard\\|#check_failure\\)\\_>"
  "A command that is a test: it fails with an error when it does not hold.")

(defconst slender-tests--update "Update #guard_msgs with generated message"
  "Title of Lean's own code action that writes the actual output into a test.")

(defun slender-tests--collect ()
  "Return the tests of this buffer as plists, in order.
Each has :pos, :line, :text, and :error, the first line of the error a
failing test reports on its own line, or nil."
  (save-excursion
    (goto-char (point-min))
    (let (tests)
      (while (re-search-forward slender-tests--regexp nil t)
        (let* ((pos (match-beginning 1))
               (diags (slender--line-diagnostics (pos-bol) (pos-eol)))
               (err (cl-find-if (lambda (d) (eql (plist-get d :severity) 1)) diags)))
          (push (list :pos (copy-marker pos) :line (line-number-at-pos pos)
                      :text (slender-tests--command)
                      :error (and err (truncate-string-to-width
                                       ;; Lean opens with ❌️, which few fonts have; ✗ says it.
                                       (string-remove-prefix
                                        "❌️ " (string-join (split-string (plist-get err :message)) " "))
                                       100 nil nil "…")))
                tests)))
      (nreverse tests))))

(defun slender-tests--command ()
  "Return the test command on this line, with what it tests if that follows."
  (let ((text (string-trim (buffer-substring-no-properties (pos-bol) (pos-eol)))))
    (if (and (string-suffix-p " in" text) (not (eobp)))
        ;; `#guard_msgs in' says nothing by itself: the command it watches does.
        (save-excursion
          (forward-line 1)
          (concat text " " (string-trim (buffer-substring-no-properties (pos-bol) (pos-eol)))))
      text)))

(defvar-local slender-tests--source nil "Buffer whose tests this buffer lists.")

(defun slender-tests--accept-at (pos)
  "Write the actual output into the `#guard_msgs' at POS.  Return non-nil if done."
  (save-excursion
    (goto-char pos)
    (let ((action (cl-find slender-tests--update (slender--code-actions pos pos)
                           :key (lambda (a) (plist-get a :title)) :test #'equal)))
      (when action (slender--perform-action action) t))))

(defun slender-tests--render ()
  "Fill this buffer from the tests of `slender-tests--source'."
  (let* ((source slender-tests--source)
         (tests (with-current-buffer source (slender-tests--collect)))
         (failing (cl-count-if (lambda (s) (plist-get s :error)) tests))
         (checking (buffer-local-value 'slender-progress source))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (format "%d test(s), %d failing%s.  " (length tests) failing
                    (if checking " so far, still checking" ""))
            ;; The keys as bound, which under Doom are not those of Emacs.
            (substitute-command-keys
             (concat "\\[slender-tests-goto] goes there, \\[slender-tests-accept] accepts the output, "
                     "\\[slender-tests-accept-all] all, \\[slender-tests-refresh] again.\n\n")))
    (dolist (s tests)
      (let ((start (point)))
        (insert (if (plist-get s :error)
                    (propertize "✗" 'face 'error)
                  (propertize "✓" 'face 'slender-lens-done))
                (format " %4d  " (plist-get s :line)) (plist-get s :text) "\n")
        (when (plist-get s :error)
          (insert "        " (propertize (plist-get s :error) 'face 'shadow) "\n"))
        (put-text-property start (point) 'slender-test s)))
    (goto-char (point-min))
    (forward-line 2)))

(defun slender-tests-goto ()
  "Go to the test on this line."
  (interactive)
  (let ((s (get-text-property (point) 'slender-test)))
    (unless s (user-error "No test on this line"))
    (pop-to-buffer slender-tests--source)
    (goto-char (plist-get s :pos))))

(defun slender-tests-refresh ()
  "List the tests again."
  (interactive)
  (slender-tests--render))

(defun slender-tests-accept ()
  "Write the actual output into the `#guard_msgs' on this line."
  (interactive)
  (let ((s (get-text-property (point) 'slender-test)))
    (unless (and s (plist-get s :error)) (user-error "This test passes"))
    (unless (with-current-buffer slender-tests--source (slender-tests--accept-at (plist-get s :pos)))
      (user-error "Lean offers no update here: only #guard_msgs can take its output"))
    (message "Accepted; the test runs again as Lean checks it")))

(defun slender-tests-accept-all ()
  "Write the actual output into every failing `#guard_msgs'."
  (interactive)
  (let ((n 0))
    (with-current-buffer slender-tests--source
      ;; From the bottom up, so that an edit does not move the tests still to come.
      (dolist (s (reverse (slender-tests--collect)))
        (when (and (plist-get s :error) (slender-tests--accept-at (plist-get s :pos)))
          (setq n (1+ n)))))
    (message "Accepted %d test(s); they run again as Lean checks them" n)))

(defvar-keymap slender-tests-mode-map
  :parent special-mode-map
  "RET" #'slender-tests-goto
  "a" #'slender-tests-accept
  "A" #'slender-tests-accept-all
  "g" #'slender-tests-refresh)

(define-derived-mode slender-tests-mode special-mode "Slender-Tests"
  "The tests of a Lean file and whether each holds.")

(defun slender-tests ()
  "List the tests of this file, `#guard_msgs' and `#guard', and whether each holds.
In the list, RET goes to a test and `a' writes the actual output into a
failing `#guard_msgs', through Lean's own update; `A' does it for all."
  (interactive)
  (slender-require-server)
  (let ((source (current-buffer)))
    (with-current-buffer (get-buffer-create (format "*slender-tests: %s*" (buffer-name)))
      (slender-tests-mode)
      (setq slender-tests--source source)
      (slender-tests--render)
      ;; Selected, as ERT selects its results: what is done next is done in the list.
      (pop-to-buffer (current-buffer))
      ;; A window that showed the list before keeps its own point: on the first test.
      (goto-char (point-min))
      (forward-line 2))))

;;; Macro expansion

(defface slender-expand-kind '((t :inherit font-lock-comment-face))
  "The macro that fired, in the expansion buffer." :group 'slender-faces)

(defun slender--expand-show (steps name)
  "Show the expansion STEPS at point of the buffer NAME."
  (with-current-buffer (get-buffer-create "*slender-expand*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Expansion at %s, %d step(s)\n" name (length steps)))
      (cl-loop for s across steps for i from 1 do
               (insert (format "\n%d. " i)
                       (propertize (plist-get s :kind) 'face 'slender-expand-kind) "\n"
                       (plist-get s :before) "\n  ⟶\n" (plist-get s :after) "\n"))
      (goto-char (point-min)))
    (special-mode)
    (display-buffer (current-buffer))))

(defun slender-macro-expand ()
  "Show how the macros and notations at point expand, one step at a time.
Each step is what Lean recorded: the syntax a macro saw and what it
made of it, in the order Lean took them, as macrostep shows for Lisp."
  (interactive)
  (slender-require-server)
  (let ((name (buffer-name))
        (steps (slender--call "Slender.expand" (list :position (slender-doc-position)))))
    (if (seq-empty-p steps)
        (message "No macro or notation expands here")
      (slender--expand-show steps name))))

;;; Describe and peek

(defvar slender--font-lock)
(defvar slender-mode-syntax-table)

(defcustom slender-peek-lines 14
  "How many lines of a definition `slender-peek' shows at most."
  :type 'integer :group 'slender)

(defcustom slender-describe-source-lines 40
  "How many lines of source `slender-describe' shows at most."
  :type 'integer :group 'slender)

(defface slender-describe-heading '((t :inherit (bold font-lock-keyword-face)))
  "Face of the section headings in a description." :group 'slender)

(defface slender-peek '((t :inherit secondary-selection :extend t))
  "Face behind the definition `slender-peek' shows under the line." :group 'slender)

(defvar-local slender-describe--origin nil
  "Marker in the source buffer a description was asked from.")
(defvar-local slender-describe--data nil "What this buffer describes.")
(defvar-local slender-describe--history nil "Names described before this one here.")
(defvar-local slender--peek-overlay nil "Overlay of the peek shown in this buffer.")

(defun slender--code (string)
  "Return STRING fontified as Lean code, by keywords alone."
  (with-temp-buffer
    (insert string)
    (set-syntax-table slender-mode-syntax-table)
    (setq-local font-lock-defaults '(slender--font-lock))
    (font-lock-ensure)
    (buffer-string)))

(defun slender--describe-fetch (&optional name)
  "Return the description of NAME, or of the constant at point, or nil."
  (slender--call "Slender.describe"
                 (list :position (slender-doc-position) :name (or name ""))))

(defun slender--describe-source (data limit)
  "Return the source of the constant in DATA as (TEXT MORE LINE), or nil.
TEXT has at most LIMIT lines, MORE is how many were left out, and LINE
is where TEXT starts, counted from 1.  A docstring before the declaration
is left out: the documentation is shown on its own."
  (let ((uri (plist-get data :uri))
        (first (plist-get data :line)) (last (plist-get data :endLine)))
    (when (and (stringp uri) (not (string-empty-p uri)) (<= first last))
      (let* ((file (slender--file-of-uri uri))
             (take (lambda ()
                     (save-excursion
                       (save-restriction
                         (widen)
                         (goto-char (point-min))
                         (forward-line (1+ last))
                         (let ((end (point)))
                           (goto-char (point-min))
                           (forward-line first)
                           (when (and (looking-at "[ \t]*/--")
                                      (search-forward "-/" end t)
                                      (< (line-end-position) end))
                             (forward-line 1))
                           (let* ((line (line-number-at-pos (point) t))
                                  (all (count-lines (point) end))
                                  (shown (min all limit)))
                             (list (string-trim-right
                                    (buffer-substring-no-properties
                                     (point) (progn (forward-line shown) (point))))
                                   (- all shown) line))))))))
        (cond ((find-buffer-visiting file)
               (with-current-buffer (find-buffer-visiting file) (funcall take)))
              ((file-readable-p file)
               (with-temp-buffer
                 (insert-file-contents file)
                 (funcall take))))))))

(defun slender--describe-goto (data)
  "Go to the source of the constant in DATA."
  (let ((uri (plist-get data :uri)))
    (if (or (not (stringp uri)) (string-empty-p uri))
        (user-error "No source for %s" (plist-get data :name))
      (xref-push-marker-stack)
      (pop-to-buffer (find-file-noselect (slender--file-of-uri uri)))
      (goto-char (point-min))
      (forward-line (plist-get data :line)))))

(defun slender--describe-name-button (name)
  "Insert NAME as a button that describes it."
  (insert-text-button name 'follow-link t 'help-echo "Describe this"
                      'action (lambda (_) (slender--describe-show name t))))

(defun slender--describe-section (title names &optional note)
  "Insert the section TITLE listing NAMES as buttons, with NOTE after the title."
  (unless (seq-empty-p names)
    (insert "\n" (propertize title 'face 'slender-describe-heading) (or note "") "\n")
    (seq-doseq (n names)
      (insert "  ")
      (slender--describe-name-button n)
      (insert "\n"))))

(defun slender--describe-render (data)
  "Draw the description DATA in the current buffer."
  (let ((inhibit-read-only t)
        (module (plist-get data :module)))
    (erase-buffer)
    (insert (propertize (plist-get data :name) 'face 'bold) "  "
            (propertize (plist-get data :kind) 'face 'slender-describe-heading)
            (if (string-empty-p module) "  in this file" (concat "  in " module)) "\n\n"
            (slender--code (plist-get data :signature)) "\n")
    (unless (string-empty-p (plist-get data :doc))
      (insert "\n" (propertize "Documentation" 'face 'slender-describe-heading) "\n"
              (replace-regexp-in-string "^" "  " (string-trim (plist-get data :doc))) "\n"))
    (dolist (part '((:ctors . "Constructors") (:fields . "Fields")))
      (unless (seq-empty-p (plist-get data (car part)))
        (insert "\n" (propertize (cdr part) 'face 'slender-describe-heading) "\n")
        (seq-doseq (line (plist-get data (car part)))
          (insert "  " (slender--code line) "\n"))))
    (let ((shown (length (plist-get data :instances))) (all (plist-get data :instanceCount)))
      (slender--describe-section "Instances" (plist-get data :instances)
                                 (if (< shown all) (format " (%d of %d)" shown all)
                                   (format " (%d)" all))))
    (slender--describe-section "Axioms" (plist-get data :axioms))
    (slender--describe-section "Used in this file by" (plist-get data :usedBy))
    (when-let* ((source (slender--describe-source data slender-describe-source-lines)))
      (insert "\n")
      (insert-text-button "Source" 'face 'slender-describe-heading 'follow-link t
                          'help-echo "Go to the source"
                          'action (lambda (_) (slender--describe-goto data)))
      (insert (format "  line %d\n" (nth 2 source))
              (slender--code (car source)) "\n")
      (when (> (nth 1 source) 0)
        (insert (propertize (format "… %d more line(s)\n" (nth 1 source)) 'face 'shadow))))
    (goto-char (point-min))))

(defun slender--describe-show (name &optional push)
  "Describe NAME in the description buffer, asked from where the first one was.
With PUSH, remember what was shown, for `slender-describe-back'."
  (let ((origin slender-describe--origin)
        (before (plist-get slender-describe--data :name)))
    (unless (and origin (buffer-live-p (marker-buffer origin)))
      (user-error "The buffer this was asked from is gone"))
    (let ((data (with-current-buffer (marker-buffer origin)
                  (save-excursion (goto-char origin) (slender--describe-fetch name)))))
      (unless data (user-error "Lean knows no constant %s here" name))
      (when (and push before) (push before slender-describe--history))
      (setq slender-describe--data data)
      (slender--describe-render data))))

(defun slender-describe-source ()
  "Go to the source of what this buffer describes."
  (interactive)
  (slender--describe-goto slender-describe--data))

(defun slender-describe-back ()
  "Describe what this buffer described before."
  (interactive)
  (if-let* ((name (pop slender-describe--history)))
      (slender--describe-show name)
    (user-error "Nothing described before this")))

(defvar-keymap slender-describe-mode-map
  :doc "Keymap of a description."
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "s" #'slender-describe-source
  "l" #'slender-describe-back)

(define-derived-mode slender-describe-mode special-mode "Slender-Describe"
  "Mode of the buffer `slender-describe' shows.")

(defun slender-describe (&optional name)
  "Describe the constant at point in a buffer of its own.
It shows what the constant is, its signature and documentation, its
constructors or fields, the instances of a class, the axioms it rests
on, who uses it in this file, and its source, as helpful shows a
Lisp function.  Names are buttons that describe them in turn.
With a prefix argument, or where no constant stands, ask for NAME."
  (interactive
   (list (when current-prefix-arg
           (read-string "Describe: " (thing-at-point 'symbol t)))))
  (slender-require-server)
  (let* ((origin (point-marker))
         (data (or (slender--describe-fetch name)
                   (and (not name)
                        (slender--describe-fetch
                         (read-string "Describe: " (thing-at-point 'symbol t)))))))
    (unless data (user-error "Lean knows no such constant here"))
    (with-current-buffer (get-buffer-create "*slender-describe*")
      (slender-describe-mode)
      (setq slender-describe--origin origin slender-describe--data data
            slender-describe--history nil)
      (slender--describe-render data)
      (pop-to-buffer (current-buffer)))))

(defun slender--peek-hide ()
  "Remove the peek of this buffer, unless the command asks for one again."
  (unless (eq this-command 'slender-peek)
    (when slender--peek-overlay
      (delete-overlay slender--peek-overlay)
      (setq slender--peek-overlay nil))
    (remove-hook 'pre-command-hook #'slender--peek-hide t)))

(defun slender-peek ()
  "Show the definition of the constant at point under this line.
The text stays where it is; the next command takes the peek away, and
calling this again while it shows goes to the source instead.  Where
there is no source to read, it shows the signature and documentation."
  (interactive)
  (slender-require-server)
  (if (overlayp slender--peek-overlay)
      (let ((data (overlay-get slender--peek-overlay 'slender-data)))
        (let ((this-command 'ignore)) (slender--peek-hide))
        (slender--describe-goto data))
    (let* ((data (or (slender--describe-fetch) (user-error "No constant here")))
           (source (slender--describe-source data slender-peek-lines))
           (text (if source
                     (concat (slender--code (car source))
                             (when (> (nth 1 source) 0)
                               (propertize (format "\n… %d more line(s)" (nth 1 source))
                                           'face 'shadow)))
                   (concat (slender--code (plist-get data :signature))
                           (unless (string-empty-p (plist-get data :doc))
                             (concat "\n" (string-trim (plist-get data :doc)))))))
           (where (if (string-empty-p (plist-get data :module)) "this file"
                    (plist-get data :module)))
           (block (concat (propertize (format "%s  %s, line %d" (plist-get data :name) where
                                              (or (nth 2 source) (1+ (plist-get data :line))))
                                      'face 'shadow)
                          "\n" text))
           (eol (line-end-position))
           (last (= eol (point-max)))
           (ov (make-overlay eol (if last eol (1+ eol)))))
      (setq block (concat block "\n"))
      (add-face-text-property 0 (length block) 'slender-peek t block)
      ;; The peek stands in for the newline of this line, so its rows belong to the line:
      ;; point at the end of the line is drawn there, and line numbers skip the peek.
      (if last (overlay-put ov 'after-string (concat "\n" block))
        (overlay-put ov 'display (concat "\n" block)))
      (overlay-put ov 'slender-data data)
      (setq slender--peek-overlay ov)
      (add-hook 'pre-command-hook #'slender--peek-hide nil t))))

;;; Namespaces and scope

(defun slender--browse-pick (ns)
  "Read one of the things in the namespace NS.
Return (namespace . NAME) to go into one, or (member . NAME)."
  (let* ((r (slender--call "Slender.browse"
                           (list :position (slender-doc-position) :name ns) 60))
         (ns (plist-get r :ns))
         (notes (make-hash-table :test #'equal))
         (names nil))
    (when (and (seq-empty-p (plist-get r :members)) (seq-empty-p (plist-get r :namespaces)))
      (user-error "Lean knows nothing under %s here" (if (string-empty-p ns) "the root" ns)))
    (unless (string-empty-p ns)
      (push ".." names)
      (puthash ".." "the namespace around this one" notes))
    (seq-doseq (n (plist-get r :namespaces))
      (push (concat n ".") names)
      (puthash (concat n ".") "namespace" notes))
    (seq-doseq (m (plist-get r :members))
      (push (plist-get m :name) names)
      (puthash (plist-get m :name)
               (concat (propertize (plist-get m :kind) 'face 'font-lock-keyword-face) "  "
                       (slender--code (plist-get m :type)))
               notes))
    (setq names (nreverse names))
    (let* ((width (+ 2 (min 44 (apply #'max 0 (mapcar #'string-width names)))))
           (completion-extra-properties
            (list :annotation-function
                  (lambda (c)
                    (when-let* ((note (gethash c notes)))
                      (concat (make-string (max 2 (- width (string-width c))) ?\s) note)))))
           (shown (length (plist-get r :members)))
           (choice (completing-read
                    (format "%s, %d member(s)%s: " (if (string-empty-p ns) "Root" ns)
                            (plist-get r :total)
                            (if (< shown (plist-get r :total)) (format ", first %d" shown) ""))
                    (lambda (string pred action)
                      (if (eq action 'metadata)
                          '(metadata (display-sort-function . identity)
                                     (cycle-sort-function . identity))
                        (complete-with-action action names string pred)))
                    nil t)))
      (cond ((equal choice "..")
             (cons 'namespace (string-join (butlast (split-string ns "\\.")) ".")))
            ((string-suffix-p "." choice) (cons 'namespace (string-remove-suffix "." choice)))
            (t (cons 'member choice))))))

(defun slender-browse (namespace)
  "Browse the constants of NAMESPACE and describe the one chosen.
Namespaces under it end in a dot and are gone into; `..' goes out.  The
empty name stands for the namespace point is in.  The default is the
namespace of the constant at point."
  (interactive
   (progn
     (slender-require-server)
     (let* ((here (ignore-errors (plist-get (slender--describe-fetch) :name)))
            (default (and here (string-join (butlast (split-string here "\\.")) "."))))
       (list (read-string "Namespace (empty for the current one): " default)))))
  (slender-require-server)
  (let ((pick (cons 'namespace namespace)) (root nil))
    (while (eq (car pick) 'namespace)
      ;; Going out of a top namespace leads to the root, which the empty name does not name.
      (setq pick (slender--browse-pick (if (and root (string-empty-p (cdr pick))) "_root_"
                                         (cdr pick)))
            root t))
    (slender-describe (cdr pick))))

(defun slender-why-in-scope ()
  "Say what the name at point stands for and how it comes to be in scope.
That is the full name, the `open' or `namespace' that lets the short
name stand for it, the module that defines it, and the chain of imports
from this file to that module."
  (interactive)
  (slender-require-server)
  (let* ((r (or (slender--call "Slender.scope" (list :position (slender-doc-position) :name ""))
                (user-error "No constant here")))
         (name (plist-get r :name)) (written (plist-get r :written))
         (via (plist-get r :via)) (module (plist-get r :module))
         (chain (plist-get r :chain)))
    (message "%s%s\n%s"
             (propertize name 'face 'bold)
             (cond ((string-empty-p written) "")
                   ((equal written name) ", written in full")
                   ((string-empty-p via) (format ", written %s" written))
                   (t (format ", written %s: %s" written via)))
             (cond ((string-empty-p module) "Defined in this file.")
                   ((seq-empty-p chain) (format "From %s, which no import of this file leads to." module))
                   ((= (length chain) 1) (format "From %s, imported here." module))
                   (t (format "From %s, through the imports %s." module
                              (mapconcat #'identity chain " → ")))))))

;;; Imports

(defvar-local slender-imports--source nil "Buffer whose imports this list shows.")

(defun slender-imports--lines ()
  "Return the imports written in this buffer as (MODULE . MARKER), in order."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (let (out)
        (while (re-search-forward
                "^\\(?:public \\|private \\|meta \\)*import \\(?:all \\)?\\([^ \t\n]+\\)" nil t)
          (push (cons (match-string-no-properties 1) (copy-marker (pos-bol))) out))
        (nreverse out)))))

(defun slender-imports--verdict (use)
  "Return what the import USE is there for, as (VERDICT . DETAIL)."
  (let* ((names (lambda (key) (mapconcat #'identity (plist-get use key) ", ")))
         (such (if (seq-empty-p (plist-get use :examples)) ""
                 (format "%d name(s), such as %s" (plist-get use :uses)
                         (funcall names :examples)))))
    (pcase (plist-get use :status)
      ("used" (cons (propertize "✓ used" 'face 'success) such))
      ("beneath" (cons (propertize "~ used for what it imports" 'face 'warning)
                       (format "%s: %s" (funcall names :beneath) such)))
      ("covered" (cons (propertize "~ used for what it imports, which other imports reach too"
                                   'face 'warning)
                       (format "%s, also through %s: %s" (funcall names :beneath)
                               (funcall names :through) such)))
      (_ (cons (propertize "✗ no use found" 'face 'error) nil)))))

(defun slender-imports--render ()
  "Draw the imports of the source buffer, each with what it is there for."
  (let* ((source slender-imports--source)
         (uses (with-current-buffer source
                 (save-excursion
                   (goto-char (point-max))
                   (slender--call "Slender.imports" (list :position (slender-doc-position)) 120))))
         (lines (with-current-buffer source (slender-imports--lines)))
         (width (apply #'max 0 (mapcar (lambda (l) (string-width (car l))) lines)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (format "%d import(s) in %s.  " (length lines) (buffer-name source))
            (substitute-command-keys
             (concat "\\<slender-imports-mode-map>\\[slender-imports-goto] goes there, "
                     "\\[slender-imports-remove] removes one, \\[slender-imports-refresh] again.\n")))
    (dolist (line lines)
      (let* ((beg (point))
             (use (seq-find (lambda (u) (equal (plist-get u :module) (car line))) uses))
             (verdict (if use (slender-imports--verdict use) '("not known to Lean yet"))))
        (insert "\n" (car line) (make-string (+ 2 (- width (string-width (car line)))) ?\s)
                (car verdict) "\n")
        (when (and (cdr verdict) (not (string-empty-p (cdr verdict))))
          (insert (propertize (concat "    " (cdr verdict)) 'face 'shadow) "\n"))
        (put-text-property beg (point) 'slender-import (cdr line))))
    (goto-char (point-min))
    (forward-line 2)))

(defun slender-imports-goto ()
  "Go to the import on this line."
  (interactive)
  (let ((marker (or (get-text-property (point) 'slender-import) (user-error "No import here"))))
    (pop-to-buffer (marker-buffer marker))
    (goto-char marker)))

(defun slender-imports-remove ()
  "Remove the import on this line from the file, and list the imports again.
Lean then checks the file anew, and an import that was needed after all
shows as errors; `undo' in the file brings it back."
  (interactive)
  (let ((marker (or (get-text-property (point) 'slender-import) (user-error "No import here")))
        (row (line-number-at-pos)))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (goto-char marker)
        (delete-region (pos-bol) (min (point-max) (1+ (pos-eol))))))
    (slender-imports--render)
    (goto-char (point-min))
    (forward-line (1- row))))

(defun slender-imports-refresh ()
  "List the imports again."
  (interactive)
  (unless (buffer-live-p slender-imports--source) (user-error "The buffer is gone"))
  (slender-imports--render))

(defvar-keymap slender-imports-mode-map
  :doc "Keymap of the list of imports."
  "RET" #'slender-imports-goto
  "d" #'slender-imports-remove
  "g" #'slender-imports-refresh)

(define-derived-mode slender-imports-mode special-mode "Slender-Imports"
  "Mode of the list `slender-imports' shows.")

(defun slender-imports ()
  "List the imports of this file, each with what the file uses it for.
An import is used when the file names something its module defines, in
a statement, a proof, a notation or a tactic.  One that is used only
for what it imports itself could be narrowed to those modules, and one
whose uses other imports reach as well is not needed.  Where Lean left
no trace of a use the list says so and decides nothing: an import that
only serves an `example' through an instance looks that way."
  (interactive)
  (slender-require-server)
  (let ((source (current-buffer)))
    (with-current-buffer (get-buffer-create (format "*slender-imports: %s*" (buffer-name source)))
      (slender-imports-mode)
      (setq slender-imports--source source)
      (slender-imports--render)
      (pop-to-buffer (current-buffer))
      (goto-char (point-min))
      (forward-line 2))))

;;; Structural editing

(defun slender--move (down)
  "Swap the piece of syntax at point with the one after it, if DOWN, or before it."
  (slender-require-server)
  (let* ((r (or (slender--call "Slender.siblings" (list :position (slender-doc-position)))
                (user-error "Nothing here that stands in a row")))
         (cur (slender-doc-range (plist-get r :current)))
         (other (or (plist-get r (if down :next :previous))
                    (user-error "This is the %s one" (if down "last" "first"))))
         (oth (slender-doc-range other))
         (offset (max 0 (- (point) (car cur))))
         (a (if down cur oth)) (b (if down oth cur))
         (text-a (buffer-substring (car a) (cdr a)))
         (text-b (buffer-substring (car b) (cdr b)))
         (gap (- (car b) (cdr a))))
    (atomic-change-group
      (goto-char (car b))
      (delete-region (car b) (cdr b))
      (insert text-a)
      (goto-char (car a))
      (delete-region (car a) (cdr a))
      (insert text-b))
    ;; Point stays on the piece that moved, where it was in it.
    (goto-char (+ (if down (+ (car a) (length text-b) gap) (car a))
                  (min offset (- (cdr cur) (car cur)))))))

(defun slender-move-down ()
  "Move the piece of syntax at point after the next one of its row.
A piece is a tactic of a block, an alternative of a match, an argument,
a field, or a declaration among those of the file: whatever Lean's
parser holds as one of several.  The innermost row around point counts,
so on a tactic it is the tactic that moves, and on the keyword of a
declaration the declaration.  Separators stay where they are."
  (interactive)
  (slender--move t))

(defun slender-move-up ()
  "Move the piece of syntax at point before the previous one of its row.
See `slender-move-down'."
  (interactive)
  (slender--move nil))

(defun slender-raise ()
  "Replace the syntax around the term at point with that term.
With an active region, as `slender-expand-selection' leaves it, the
region is what stays.  What goes is the next larger piece of syntax
around it: in `f (g x)' with point on `x', first `g x', then the
parentheses, then the call of `f'.  As paredit's raise for Lisp."
  (interactive)
  (let* ((chain (or (slender--syntax-chain) (user-error "No syntax here")))
         (inner (if (use-region-p) (cons (region-beginning) (region-end)) (car chain)))
         (outer (or (seq-find (lambda (c)
                                (and (<= (car c) (car inner)) (>= (cdr c) (cdr inner))
                                     (> (- (cdr c) (car c)) (- (cdr inner) (car inner)))))
                              chain)
                    (user-error "Nothing around this to replace")))
         (text (buffer-substring (car inner) (cdr inner)))
         (offset (max 0 (min (- (point) (car inner)) (length text)))))
    (atomic-change-group
      (goto-char (car outer))
      (delete-region (car outer) (cdr outer))
      (insert text))
    (deactivate-mark)
    (goto-char (+ (car outer) offset))))

;;; Minimize

(defun slender-minimize ()
  "Remove tactics this proof does not need, keeping it verified."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let ((buffer (current-buffer)) (version slender--version) (pos (slender-doc-position)))
    (message "Minimizing…")
    (slender-rpc-call
     "Slender.minimize" (list :position pos) pos
     (lambda (r)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (slender--minimize-apply r version))))
     (lambda (e) (message "Minimize failed: %s" (plist-get e :message))))))

(defun slender-harden ()
  "Pin the `simp' and `grind' calls of this proof to what they use.
A pinned call stays as it is when the library changes what it marks.
Each one is kept only if the proof still checks."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let ((buffer (current-buffer)) (version slender--version) (pos (slender-doc-position)))
    (message "Hardening…")
    (slender-rpc-call
     "Slender.harden" (list :position pos) pos
     (lambda (r)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (slender--minimize-apply r version "Nothing to pin" "Pinned %d call(s)"))))
     (lambda (e) (message "Hardening failed: %s" (plist-get e :message))))))

(defun slender--minimize-apply (r version &optional nothing done)
  "Install the changed proof R, computed for VERSION of this buffer.
NOTHING and DONE are the messages without a change and with a count."
  (let ((removed (plist-get r :removed)))
    (cond
     ((= 0 (length removed)) (message "%s" (or nothing "Nothing to remove")))
     ;; It runs for seconds; text typed since then must not be overwritten.
     ((/= version slender--version) (message "The buffer changed: minimize again"))
     (t
      (save-excursion
        (goto-char (point-min))
        (forward-line (plist-get r :start))
        (let ((beg (point)))
          (forward-line (- (plist-get r :stop) (plist-get r :start)))
          (delete-region beg (pos-eol))
          (insert (plist-get r :newText))))
      (message (or done "Removed %d line(s) the proof did not need") (length removed))))))

;;; Fix everything

(defun slender--wait-checked (timeout)
  "Wait up to TIMEOUT seconds until the server has caught up with the buffer."
  (slender-doc-flush)
  (let ((end (+ (float-time) timeout)))
    (accept-process-output nil 0.3)
    (while (and slender-progress (< (float-time) end))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.3)))

(defun slender-fix-all ()
  "Apply the first verified fix of every error, until none has one."
  (interactive)
  (let ((fixed 0) (tried nil) (going t))
    (while (and going (< fixed 50))
      (slender--wait-checked 30)
      (setq going nil)
      (cl-loop
       for d in slender-diag--items
       until going
       when (eql (plist-get d :severity) 1) do
       (pcase-let* ((`(,beg . ,end) (slender-doc-range (plist-get d :range)))
                    (key (plist-get d :message))
                    (actions (and (not (member key tried))
                                  (slender--code-actions beg end)))
                    (good (cl-find-if (lambda (a) (string-prefix-p "✓" (plist-get a :title)))
                                      actions)))
         (push key tried)
         (when good
           (slender--perform-action good)
           (cl-incf fixed)
           (setq going t)))))
    (message "Applied %d verified fix(es), %d error(s) left" fixed
             (cl-count 1 slender-diag--items
                       :key (lambda (d) (plist-get d :severity))))))

;;; Trust diff

(defun slender-trust--audit-lines (text)
  "Return the audit of Lean TEXT, each declaration a list of its fields."
  (let ((file (make-temp-file "slender-trust" nil ".lean"))
        (default-directory (slender--root)))
    ;; Written silently: the echo area is for what the user asked, not for a scratch file.
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region text nil file nil 'silent))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process (car (slender-lake-command)) nil t nil
                               (append (cdr (slender-lake-command))
                                       (list "env" slender-program "audit" file)))))
            (unless (eql status 0)
              (user-error "Audit failed: %s" (string-trim (buffer-string)))))
          (cl-loop for line in (split-string (buffer-string) "\n" t)
                   for fields = (split-string line "\t")
                   when (= 7 (length fields)) collect fields))
      (delete-file file))))

(defun slender-trust--audit-text (text)
  "Return audit rows of Lean TEXT as an alist from name to (KIND . AXIOMS)."
  (mapcar (lambda (fields)
            (cons (nth 0 fields)
                  (cons (nth 1 fields) (split-string (nth 2 fields) "," t))))
          (slender-trust--audit-lines text)))

(defun slender-trust--old-text ()
  "Return the text of this file at HEAD, or the empty string if it has none."
  (let* ((default-directory (file-name-directory buffer-file-name))
         (file (file-name-nondirectory buffer-file-name)))
    (with-temp-buffer
      (if (eql 0 (call-process "git" nil t nil "show" (concat "HEAD:./" file)))
          (buffer-string)
        ""))))

(defun slender-trust-diff-rows (old new)
  "Return what changed in trust from audit OLD to audit NEW, worst first."
  (let (rows)
    (pcase-dolist (`(,name ,kind . ,axioms) new)
      (let* ((before (assoc name old))
             (gained (cl-set-difference axioms (cddr before) :test #'equal)))
        (cond ((and (equal kind "axiom") (not before))
               (push (list 0 name "new axiom") rows))
              ((member "sorryAx" gained)
               (push (list 1 name "now rests on sorry") rows))
              (gained
               (push (list 2 name (concat "now uses " (string-join gained ", "))) rows)))))
    (pcase-dolist (`(,name ,_ . ,axioms) old)
      (let ((after (assoc name new)))
        (cond ((null after) (push (list 4 name "removed") rows))
              ((and (member "sorryAx" axioms) (not (member "sorryAx" (cddr after))))
               (push (list 3 name "no longer rests on sorry") rows)))))
    (sort rows (lambda (a b) (< (car a) (car b))))))

(defun slender-trust-diff ()
  "Show what changed in trust in this file against HEAD: axioms and `sorry'.
Works from real axiom data, so a `sorry' reached through a lemma counts,
and a file git does not know yet counts as all new."
  (interactive)
  (save-buffer)
  (let* ((new (slender-trust--audit-text (buffer-string)))
         (old-text (slender-trust--old-text))
         (old (and (not (string-empty-p old-text)) (slender-trust--audit-text old-text)))
         (rows (slender-trust-diff-rows old new)))
    (with-current-buffer (get-buffer-create "*slender-trust*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if rows
            (pcase-dolist (`(,rank ,name ,what) rows)
              (insert (propertize what 'face (if (< rank 3) 'warning 'success)) "  " name "\n"))
          (insert "No change in trust.\n")))
      (special-mode)
      (goto-char (point-min))
      (display-buffer (current-buffer)))))

;;; Profile

(defface slender-profile-cheap '((t :inherit shadow))
  "Time of a tactic that costs little." :group 'slender-faces)
(defface slender-profile-costly '((t :inherit warning))
  "Time of a tactic with a real share of the proof." :group 'slender-faces)
(defface slender-profile-worst '((t :inherit error :weight bold))
  "Time of the most expensive tactic." :group 'slender-faces)

(defvar-local slender-profile--overlays nil "Times shown beside tactics.")
(defvar-local slender-profile--costs nil
  "Alist from line to (MS . KILO-HEARTBEATS), the costliest step of each line.")
(defvar-local slender-profile--strategy nil
  "The `eldoc-documentation-strategy' before the times were shown.")

(defun slender-profile-clear ()
  "Remove the times from this buffer."
  (interactive)
  (mapc #'delete-overlay slender-profile--overlays)
  (setq slender-profile--overlays nil
        slender-profile--costs nil)
  (remove-hook 'eldoc-documentation-functions #'slender-profile--eldoc t)
  (when slender-profile--strategy
    (setq-local eldoc-documentation-strategy slender-profile--strategy
                slender-profile--strategy nil)))

(defun slender-profile-lines (items)
  "Return alist from line to milliseconds of ITEMS, the costliest of each line."
  (mapcar (lambda (c) (cons (car c) (cadr c))) (slender-profile-costs items)))

(defun slender-profile-costs (items)
  "Return alist from line to (MS . KILO-HEARTBEATS) of ITEMS, costliest per line."
  (let (lines)
    (dolist (item items)
      (let* ((line (plist-get item :line))
             (cost (cons (plist-get item :ms) (or (plist-get item :kiloHeartbeats) 0)))
             (known (assq line lines)))
        (cond ((null known) (push (cons line cost) lines))
              ((> (car cost) (cadr known)) (setcdr known cost)))))
    lines))

(defun slender-profile--describe (cost)
  "Say in words what COST, (MS . KILO-HEARTBEATS), means."
  (format "Elaboration: %.1f ms, %.0fk heartbeats (allocations, in the unit of maxHeartbeats)"
          (car cost) (cdr cost)))

(defun slender-profile--eldoc (callback &rest _)
  "Give CALLBACK the cost of the profiled step on this line, if there is one."
  (when-let* ((cost (cdr (assq (1- (line-number-at-pos)) slender-profile--costs))))
    (funcall callback (slender-profile--describe cost))))

(defun slender-profile--face (ms worst)
  "Return the face of MS, given the WORST time."
  (cond ((and (>= ms worst) (> worst 1)) 'slender-profile-worst)
        ((> ms (* 0.1 worst)) 'slender-profile-costly)
        (t 'slender-profile-cheap)))

(defun slender--profile-show (items)
  "Show ITEMS beside their lines."
  (slender-profile-clear)
  (let* ((costs (slender-profile-costs items))
         (worst (apply #'max 0 (mapcar #'cadr costs))))
    (save-excursion
      (pcase-dolist (`(,line ,ms . ,kilo) costs)
        (goto-char (point-min))
        (forward-line line)
        (let ((o (make-overlay (pos-eol) (pos-eol))))
          (overlay-put o 'after-string
                       (concat "  " (propertize (format "%.1f ms · %.0fk hb" ms kilo)
                                                'face (slender-profile--face ms worst)
                                                'help-echo (slender-profile--describe
                                                            (cons ms kilo)))))
          (push o slender-profile--overlays))))
    (setq slender-profile--costs costs)
    ;; ElDoc shows the first answer only, and the hover answers almost everywhere.
    (setq slender-profile--strategy eldoc-documentation-strategy)
    (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose)
    (add-hook 'eldoc-documentation-functions #'slender-profile--eldoc 90 t)
    (message "The costliest tactic took %.1f ms" worst)))

(defun slender-profile ()
  "Show what each tactic of this proof costs.  Again, remove the times."
  (interactive)
  (if slender-profile--overlays
      (slender-profile-clear)
    (slender-require-server)
    (slender-doc-flush)
    (let ((buffer (current-buffer)) (pos (slender-doc-position)))
      (message "Timing this proof…")
      (slender-rpc-call
       "Slender.profile" (list :position pos) pos
       (lambda (r)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (if (= 0 (length r))
                 (message "No tactics to time here")
               (slender--profile-show (append r nil))))))
       (lambda (e) (message "Timing failed: %s" (plist-get e :message)))))))

;;; Semantic diff

(defun slender-diff--changed (old new)
  "Return names in NEW that mean something else than in OLD.
That is direct, or through what they use.  Theorems do not count: a
proof cannot change what anything means."
  (let ((changed nil) (grew t))
    (dolist (row new)
      (let ((before (assoc (car row) old)))
        (when (and before (not (equal (nth 1 row) "theorem"))
                   (not (and (equal (nth 3 before) (nth 3 row))
                             (equal (nth 4 before) (nth 4 row)))))
          (push (car row) changed))))
    (while grew
      (setq grew nil)
      (dolist (row new)
        (when (and (not (equal (nth 1 row) "theorem"))
                   (not (member (car row) changed))
                   (cl-intersection (split-string (nth 5 row) "," t) changed :test #'equal))
          (push (car row) changed)
          (setq grew t))))
    changed))

(defun slender-diff-rows (old new)
  "Return what changed from audit OLD to audit NEW, the most important first.
Each row is (RANK NAME TEXT), and audits are lists of fields as printed by
`slender audit'."
  (let ((changed (slender-diff--changed old new)) rows)
    (dolist (row new)
      (pcase-let* ((`(,name ,kind ,_ ,statement ,body ,uses ,shown) row)
                   (before (assoc name old))
                   (theorem (equal kind "theorem"))
                   (reached (cl-intersection (split-string uses "," t) changed :test #'equal)))
        (cond
         ((null before) (push (list 4 name (format "new %s" kind)) rows))
         ((not (equal (nth 3 before) statement))
          (push (list 0 name (format "statement changed: %s  ⇒  %s" (nth 6 before) shown)) rows))
         (reached
          (when theorem
            (push (list 1 name (format "same text, new meaning: rests on %s"
                                       (string-join reached ", ")))
                  rows)))
         ((and (not (equal (nth 4 before) body)) (not theorem))
          (push (list 2 name "definition changed") rows))
         ((not (equal (nth 4 before) body))
          (push (list 5 name "proof changed, statement the same") rows)))
        ;; A definition can both change and rest on another change.
        (when (and before reached (not theorem) (not (equal (nth 4 before) body))
                   (equal (nth 3 before) statement))
          (push (list 2 name "definition changed") rows))))
    (dolist (row old)
      (unless (assoc (car row) new)
        (push (list 3 (car row) (format "removed %s" (nth 1 row))) rows)))
    (sort rows (lambda (a b) (< (car a) (car b))))))

(defun slender-semantic-diff ()
  "Show what changed in meaning in this file against HEAD.
Compares elaborated terms, not lines: a change of proof is told from a
change of statement, and a theorem that a definition changed under is
found although its own line did not change."
  (interactive)
  (save-buffer)
  (let* ((new (slender-trust--audit-lines (buffer-string)))
         (old-text (slender-trust--old-text))
         (old (and (not (string-empty-p old-text)) (slender-trust--audit-lines old-text)))
         (rows (slender-diff-rows old new)))
    (with-current-buffer (get-buffer-create "*slender-diff*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if rows
            (pcase-dolist (`(,rank ,name ,what) rows)
              (insert (propertize name 'face 'bold) "  "
                      (propertize what 'face (cond ((< rank 2) 'error)
                                                   ((< rank 4) 'warning)
                                                   (t 'success)))
                      "\n"))
          (insert "No change in meaning.\n")))
      (special-mode)
      (goto-char (point-min))
      (display-buffer (current-buffer)))))

;;; Audit

(defvar-local slender-audit--source nil "Audited buffer.")

(define-derived-mode slender-audit-mode tabulated-list-mode "Slender-Audit"
  "What each declaration of a file rests on."
  (setq tabulated-list-format [("" 2 t) ("declaration" 40 t) ("kind" 10 t)
                               ("ms" 7 slender-audit--by-ms) ("axioms" 0 t)])
  (tabulated-list-init-header))

(defun slender-audit--by-ms (a b)
  "Sort rows A and B by checking time."
  (> (string-to-number (aref (cadr a) 3)) (string-to-number (aref (cadr b) 3))))

(defun slender-audit--ms (line timing)
  "Return the checking time of the span of TIMING starting at zero-based LINE."
  (let ((entry (cl-find (1+ line) timing :key #'cadr)))
    (if entry (format "%.0f" (car entry)) "")))

(defun slender-audit--error-p (line next)
  "Return non-nil when an error lies between lines LINE and NEXT."
  (cl-some (lambda (d)
             (and (eql (plist-get d :severity) 1)
                  (<= line (plist-get (plist-get (plist-get d :range) :start) :line) next)))
           slender-diag--items))

(defun slender-audit--row (item source &optional timing next)
  "Return the table row of ITEM from buffer SOURCE.
TIMING holds spans from `slender-timing-entries', NEXT is the line of the
next declaration."
  (let* ((axioms (append (plist-get item :axioms) nil))
         (sorry (plist-get item :sorry_))
         (classical '("propext" "Classical.choice" "Quot.sound"))
         (extra (cl-set-difference axioms (cons "sorryAx" classical) :test #'equal))
         (failed (and next (with-current-buffer source
                             (slender-audit--error-p (plist-get item :line) next))))
         (mark (cond (failed (propertize "E" 'face 'error))
                     (sorry (propertize "✗" 'face 'error))
                     (extra (propertize "!" 'face 'warning))
                     (t (propertize "✓" 'face 'success))))
         (line (plist-get item :line)))
    (list (plist-get item :name)
          (vector mark
                  (list (plist-get item :name)
                        'action (lambda (_)
                                  (pop-to-buffer source)
                                  (goto-char (point-min))
                                  (forward-line line)))
                  (plist-get item :kind)
                  (slender-audit--ms line timing)
                  (if axioms (string-join axioms ", ") "none")))))

(defun slender-audit ()
  "Show which axioms each declaration of this file depends on.
A theorem marked ✗ rests on `sorry', maybe through another declaration."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let ((source (current-buffer))
        (pos (save-excursion
               (goto-char (point-max))
               (skip-chars-backward " \t\n")
               (slender-doc-position))))
    (message "Auditing…")
    (slender-rpc-call "Slender.audit" (list :position pos) pos
                      (lambda (items) (slender-audit--show items source))
                      (lambda (e) (message "Audit failed: %s" (plist-get e :message))))))

(defun slender-audit--show (items source)
  "Show the audit ITEMS of buffer SOURCE."
  (let* ((timing (with-current-buffer source (slender-timing-entries)))
         (list (append items nil))
         (rows (cl-loop for (it next) on list
                        collect (slender-audit--row
                                 it source timing
                                 (if next (1- (plist-get next :line)) most-positive-fixnum))))
         (bad (cl-count-if (lambda (it) (plist-get it :sorry_)) items)))
    (with-current-buffer (get-buffer-create "*slender-audit*")
      (slender-audit-mode)
      (setq slender-audit--source source
            tabulated-list-entries rows
            header-line-format (format " %d declarations, %d resting on sorry"
                                       (length items) bad))
      (tabulated-list-print)
      (pop-to-buffer (current-buffer)))))

;;; Inspector

(defvar-local slender-inspect--source nil "Marker of the place the inspected text is read at.")
(defvar-local slender-inspect--text nil "The expression under inspection.")
(defvar-local slender-inspect--path nil
  "The parts gone into, innermost first, each as (INDEX . NAME).")

(defun slender-inspect--render ()
  "Fetch the part `slender-inspect--path' leads to and draw it."
  (let* ((marker slender-inspect--source)
         (text slender-inspect--text)
         (path (reverse slender-inspect--path))
         (r (with-current-buffer (or (marker-buffer marker)
                                     (user-error "The file of this value is gone"))
              (save-excursion
                ;; The end of the line: on the first line of a declaration, the
                ;; declaration itself is then in scope.
                (goto-char marker)
                (end-of-line)
                (slender--call "Slender.inspect"
                               (list :position (slender-doc-position) :text text
                                     :path (vconcat (mapcar #'car path)))))))
         (inhibit-read-only t))
    (unless (eq (plist-get r :ok) t)
      (user-error "%s" (string-trim (plist-get r :message))))
    (erase-buffer)
    (insert (propertize (mapconcat #'identity (cons text (mapcar #'cdr path)) " › ")
                        'face 'slender-describe-heading)
            "\n\n"
            "Type   " (slender--code (plist-get r :type)) "\n")
    (unless (string-empty-p (plist-get r :kind))
      (insert "Is     " (plist-get r :kind) "\n"))
    (insert "Value  "
            (replace-regexp-in-string "\n" "\n       " (slender--code (plist-get r :value)))
            "\n")
    (let ((parts (append (plist-get r :parts) nil)) (i 0))
      (when parts
        (insert "\n" (propertize (format "Parts%s" (if (eq (plist-get r :more) t)
                                                       ", the first of more" ""))
                                 'face 'slender-describe-heading)
                "\n")
        (let ((width (apply #'max (mapcar (lambda (p) (string-width (plist-get p :name))) parts))))
          (dolist (p parts)
            (let ((beg (point)))
              (insert (format (format "  %%-%ds  " width) (plist-get p :name))
                      (slender--code (plist-get p :value))
                      (propertize (concat "  : " (plist-get p :type)) 'face 'shadow)
                      "\n")
              (put-text-property beg (point) 'slender-inspect-part
                                 (cons i (plist-get p :name)))
              (setq i (1+ i)))))))
    ;; Point on the first part, ready to go into.
    (goto-char (point-min))
    (while (and (not (eobp)) (not (get-text-property (point) 'slender-inspect-part)))
      (forward-line 1))
    (when (eobp) (goto-char (point-min)))
    (setq header-line-format
          (substitute-command-keys
           "\\<slender-inspect-mode-map>\\[slender-inspect-into] goes into a part, \\[slender-inspect-up] back out, \\[slender-inspect-refresh] again"))))

(defun slender-inspect-into ()
  "Show the part on this line."
  (interactive)
  (let ((part (or (get-text-property (line-beginning-position) 'slender-inspect-part)
                  (user-error "No part on this line"))))
    (push part slender-inspect--path)
    (condition-case err
        (slender-inspect--render)
      (error (pop slender-inspect--path)
             (signal (car err) (cdr err))))))

(defun slender-inspect-up ()
  "Go back to what the shown part is a part of."
  (interactive)
  (unless slender-inspect--path (user-error "This is the whole value"))
  (let ((from (car (pop slender-inspect--path))))
    (slender-inspect--render)
    ;; Back on the line that was gone into.
    (goto-char (point-min))
    (while (and (not (eobp))
                (not (eql (car (get-text-property (point) 'slender-inspect-part)) from)))
      (forward-line 1))))

(defun slender-inspect-refresh ()
  "Work the value out again, as after an edit of the file."
  (interactive)
  (slender-inspect--render))

(defvar slender-inspect-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'slender-inspect-into)
    (define-key map (kbd "TAB") #'slender-inspect-into)
    (define-key map (kbd "l") #'slender-inspect-up)
    (define-key map (kbd "u") #'slender-inspect-up)
    (define-key map (kbd "^") #'slender-inspect-up)
    (define-key map (kbd "g") #'slender-inspect-refresh)
    map)
  "Keys of the inspector.")

(define-derived-mode slender-inspect-mode special-mode "Slender-Inspect"
  "Mode of the buffer `slender-inspect' shows."
  ;; One part a line, so that moving by lines moves by parts.
  (setq truncate-lines t))

(defun slender-inspect (text)
  "Take the value of the expression TEXT apart: its type, what it is, its parts.
The parts of a structure are its fields, those of another constructor
its arguments, those of a list or an array its elements.  RET on a part
shows that part the same way, and \\`l' goes back.

The expression is read at point, with what is in scope there; the
default is the region or the name at point.  Nothing is run: Lean
reduces the expression, so a value needs no `Repr', and what Lean
cannot reduce, as an opaque or partial definition, shows as written."
  (interactive
   (let ((default (if (use-region-p)
                      (buffer-substring-no-properties (region-beginning) (region-end))
                    (thing-at-point 'symbol t))))
     (list (read-string (format-prompt "Inspect" default) nil nil default))))
  (slender-require-server)
  (when (string-empty-p (string-trim (or text ""))) (user-error "Nothing to inspect"))
  (let ((marker (point-marker))
        (buffer (get-buffer-create "*slender-inspect*")))
    (with-current-buffer buffer
      (slender-inspect-mode)
      (setq slender-inspect--source marker slender-inspect--text text slender-inspect--path nil)
      (slender-inspect--render))
    (pop-to-buffer buffer)))

;;; Search and replace by syntax

(defvar slender-search-history nil "Patterns given to the structural search.")

(defun slender-search--hits (pattern template)
  "Return the matches of PATTERN in this file, with TEMPLATE filled in for each."
  (let ((r (slender--call "Slender.search"
                          (list :position (slender-doc-position)
                                :pattern pattern :template template)
                          60)))
    (unless (eq (plist-get r :ok) t)
      (user-error "%s" (string-trim (plist-get r :message))))
    (or (append (plist-get r :hits) nil)
        (user-error "No syntax in this file matches %s" pattern))))

(defun slender-search--read ()
  "Read a pattern."
  (read-string "Pattern, with $a for any syntax: " nil 'slender-search-history))

(defun slender-search-structurally (pattern)
  "List what matches PATTERN in this file, by syntax and not by text.
PATTERN is Lean with placeholders: `$a + 0' is every sum with the
literal 0 on its right, whatever stands for `$a'.  Layout and comments
make no difference, and nothing is found inside a comment or a string.
A placeholder used twice stands for the same syntax both times.  The
matches are `next-error' targets."
  (interactive (list (slender-search--read)))
  (let* ((hits (slender-search--hits pattern ""))
         (file (or buffer-file-name (user-error "This buffer has no file")))
         (lines (mapcar (lambda (h)
                          (save-excursion
                            (goto-char (car (slender-doc-range (plist-get h :range))))
                            (format "%s:%d:%d:%s\n" (file-name-nondirectory file)
                                    (line-number-at-pos) (1+ (current-column))
                                    (replace-regexp-in-string
                                     "[ \t]*\n[ \t]*" " " (plist-get h :text)))))
                        hits))
         (buffer (get-buffer-create "*slender-search*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory (file-name-directory file))
        (insert (format "%d match(es) of %s\n\n" (length hits) pattern))
        (mapc #'insert lines))
      (grep-mode)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

(defcustom slender-search-file-seconds 60
  "How long `slender-search-project' waits for one file to be checked.
A file that takes longer is left out and named in the result."
  :type 'natnum :group 'slender)

(defun slender-search--over (pattern template directory visit)
  "Search PATTERN in each Lean file under DIRECTORY and call VISIT on its matches.
TEMPLATE is filled in for each match.  VISIT runs in the buffer of the
file with the file and its matches; when it returns non-nil a buffer
opened here stays open.  A key stops the walk.  Return a plist with
:searched, :total, :failed and :stopped."
  (let* (;; Not what Lake fetched, nor lock files of Emacs, nor the build description.
         (files (cl-remove-if (lambda (f)
                                (or (string-match-p "/\\.lake/\\|/\\.git/" f)
                                    (string-prefix-p ".#" (file-name-nondirectory f))
                                    (equal (file-name-nondirectory f) "lakefile.lean")))
                              (directory-files-recursively directory "\\.lean\\'")))
         (total (length files)) (count 0) (searched 0) failed stopped)
    (unless files (user-error "No Lean files under %s" directory))
    (catch 'stopped
      (dolist (file files)
        (setq count (1+ count))
        (message "Searching %d of %d: %s" count total (file-relative-name file directory))
        (let* ((was (get-file-buffer file))
               (buffer (or was (let ((inhibit-message t)) (find-file-noselect file t))))
               keep)
          (unwind-protect
              (with-current-buffer buffer
                (condition-case err
                    (let ((r (slender--call "Slender.search"
                                            (list :position (slender-doc-position)
                                                  :pattern pattern :template template)
                                            slender-search-file-seconds)))
                      (unless (eq (plist-get r :ok) t)
                        (user-error "%s" (string-trim (plist-get r :message))))
                      (setq searched (1+ searched))
                      (when-let* ((hits (append (plist-get r :hits) nil)))
                        (setq keep (funcall visit file hits))))
                  (user-error
                   (if (string-match-p "cancelled by input" (error-message-string err))
                       (progn (setq stopped t) (throw 'stopped nil))
                     ;; A pattern that does not parse fails everywhere: say so once.
                     (when (and (= count 1) (string-match-p "pattern\\|\\$" (error-message-string err)))
                       (signal (car err) (cdr err)))
                     (push (file-relative-name file directory) failed)))))
            (unless (or was keep) (kill-buffer buffer))))))
    (when stopped (discard-input))
    (list :searched searched :total total :failed (nreverse failed) :stopped stopped)))

(defun slender-search--summary (state)
  "Return the lines saying how far the walk STATE got."
  (concat (format " in %d of %d file(s)%s\n" (plist-get state :searched) (plist-get state :total)
                  (if (plist-get state :stopped) ", stopped by a key" ""))
          (if (plist-get state :failed)
              (format "Not searched, no server, an error or over %d s: %s\n"
                      slender-search-file-seconds (string-join (plist-get state :failed) ", "))
            "")))

(defun slender-search--directory ()
  "Read the directory a project search covers."
  (read-directory-name "The Lean files under: " (slender--root) nil t))

(defun slender-search-project (pattern directory)
  "List what matches PATTERN, by syntax, in the Lean files under DIRECTORY.
PATTERN is as for `slender-search-structurally'; DIRECTORY defaults to
the project.  Each file is checked by its server first, since a pattern
is matched against syntax as Lean parses it with the notations in
force, so a large project takes its time: any key stops the search and
shows what was found so far.  Files this opens are closed again.  The
matches are `next-error' targets."
  (interactive (list (slender-search--read) (slender-search--directory)))
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         lines
         (state (slender-search--over
                 pattern "" directory
                 (lambda (file hits)
                   (dolist (h hits)
                     (save-excursion
                       (goto-char (car (slender-doc-range (plist-get h :range))))
                       (push (format "%s:%d:%d:%s\n" (file-relative-name file directory)
                                     (line-number-at-pos) (1+ (current-column))
                                     (replace-regexp-in-string
                                      "[ \t]*\n[ \t]*" " " (plist-get h :text)))
                             lines)))
                   nil)))
         (buffer (get-buffer-create "*slender-search*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory directory)
        (insert (format "%d match(es) of %s" (length lines) pattern)
                (slender-search--summary state) "\n")
        (mapc #'insert (nreverse lines)))
      (grep-mode)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

(defun slender-replace-project (pattern template directory)
  "Replace what matches PATTERN with TEMPLATE in the Lean files under DIRECTORY.
PATTERN and TEMPLATE are as for `slender-replace-structurally'.  For
each file with matches the question is whether to replace them there:
y for this file, n to skip it, ! for all files that follow, q to stop.
Nothing is saved: the changed files stay open and modified, to look
at, to undo, and to save with `save-some-buffers'."
  (interactive
   (let* ((pattern (slender-search--read))
          (template (read-string (format "Replace %s with: " pattern) nil
                                 'slender-search-history)))
     (list pattern template (slender-search--directory))))
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (replaced 0) changed all quit
         (state (slender-search--over
                 pattern template directory
                 (lambda (file hits)
                   (let* ((name (file-relative-name file directory))
                          (answer (cond (quit ?n) (all ?y)
                                        (t (read-char-choice
                                            (format "Replace %d match(es) in %s?  y, n, ! for all files, q to stop: "
                                                    (length hits) name)
                                            '(?y ?\s ?n ?! ?q))))))
                     (when (eq answer ?!) (setq all t answer ?y))
                     (when (eq answer ?q) (setq quit t))
                     (when (memq answer '(?y ?\s))
                       ;; From the end, so that earlier places stay where they are.
                       (with-undo-amalgamate
                         (dolist (h (reverse hits))
                           (let ((r (slender-doc-range (plist-get h :range))))
                             (save-excursion
                               (goto-char (car r))
                               (delete-region (car r) (cdr r))
                               (insert (plist-get h :replacement))))))
                       (setq replaced (+ replaced (length hits)))
                       (push name changed)
                       t))))))
    (message "Replaced %d match(es) in %d file(s)%s%s"
             replaced (length changed)
             (string-trim-right (slender-search--summary state))
             (if changed (format ".  Not saved: %s" (string-join (nreverse changed) ", ")) ""))))

(defun slender-replace-structurally (pattern template)
  "Replace what matches PATTERN in this file with TEMPLATE, asking for each.
PATTERN is as for `slender-search-structurally'.  TEMPLATE names its
placeholders again: with `$a + 0' and `$a', every `x + 0' becomes `x'.
What a placeholder stood for is put in parentheses where it is more
than one token and not the whole TEMPLATE.  Answer y to replace, n to
skip, ! to replace all that are left, q to stop.  One undo takes it all
back."
  (interactive
   (let* ((pattern (slender-search--read))
          (template (read-string (format "Replace %s with: " pattern) nil
                                 'slender-search-history)))
     (barf-if-buffer-read-only)
     (list pattern template)))
  (let* ((items (mapcar (lambda (h)
                          (let ((r (slender-doc-range (plist-get h :range))))
                            (list (copy-marker (car r)) (copy-marker (cdr r))
                                  (plist-get h :replacement))))
                        (slender-search--hits pattern template)))
         (overlay (make-overlay (point) (point)))
         (done 0) all)
    (overlay-put overlay 'face 'query-replace)
    (unwind-protect
        (with-undo-amalgamate
          (catch 'stop
            (pcase-dolist (`(,beg ,end ,new) items)
              (goto-char beg)
              (move-overlay overlay beg end)
              (let ((answer (if all ?y
                              (read-char-choice
                               (format "Replace with %s?  y, n, ! for all, q to stop: " new)
                               '(?y ?\s ?n ?! ?q)))))
                (when (eq answer ?!) (setq all t answer ?y))
                (when (eq answer ?q) (throw 'stop nil))
                (when (memq answer '(?y ?\s))
                  (delete-region beg end)
                  (goto-char beg)
                  (insert new)
                  (setq done (1+ done)))))))
      (delete-overlay overlay)
      (dolist (item items)
        (set-marker (nth 0 item) nil)
        (set-marker (nth 1 item) nil)))
    (message "Replaced %d of %d" done (length items))))

;;; Normal forms

(defun slender-normalize (text)
  "Show the expression TEXT normalised, at every strength side by side.
The forms are: as written, with its head unfolded once, the head
normal form with reducible definitions only and with all, what `simp'
makes of it, and the full normal form.  In a proof TEXT is read in the
goal at point, so it may name the hypotheses; with TEXT empty the goal
itself is normalised.  The default is the region.  A form that cannot
be had says why."
  (interactive
   (let ((default (and (use-region-p)
                       (buffer-substring-no-properties (region-beginning) (region-end)))))
     (list (read-string (if default (format-prompt "Normalise" default)
                          "Normalise (empty for the goal): ")
                        nil nil default))))
  (let* ((text (string-trim (or text "")))
         (line (line-number-at-pos))
         (r (slender--call "Slender.normalize"
                           (list :position (slender-doc-position) :text text)
                           60))
         (buffer (if (eq (plist-get r :ok) t)
                     (get-buffer-create "*slender-normal*")
                   (user-error "%s" (string-trim (plist-get r :message))))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (insert (propertize (if (string-empty-p text) (format "The goal at line %d" line) text)
                            'face 'slender-describe-heading)
                "\n"
                (propertize (concat ": " (plist-get r :type)) 'face 'shadow)
                "\n"
                (if (eq (plist-get r :inGoal) t)
                    (format "Read in the goal at line %d, with its hypotheses.\n" line)
                  ""))
        (dolist (f (append (plist-get r :forms) nil))
          (insert "\n" (propertize (plist-get f :name) 'face 'slender-describe-heading) "\n  "
                  (replace-regexp-in-string
                   "\n" "\n  "
                   (if (eq (plist-get f :ok) t)
                       (slender--code (plist-get f :text))
                     (propertize (concat "none: " (string-trim (plist-get f :text)))
                                 'face 'shadow)))
                  "\n"))
        (goto-char (point-min))))
    (display-buffer buffer)))

;;; Linters of the environment

(defun slender-lint ()
  "List what the linters of the environment find in the declarations of this file.
They look at the declarations after elaboration, where Lean's own
linters look at syntax: an argument that neither the body nor a later
type uses, a definition whose type is a proposition and which should
be a theorem, a public definition without a docstring, a name that
repeats its namespace.  The findings are `next-error' targets.  This
is what Batteries' `#lint' does, without Batteries."
  (interactive)
  (let* ((file (or buffer-file-name (user-error "This buffer has no file")))
         (found (append (slender--call "Slender.lint" (list :position (slender-doc-position)) 60)
                        nil))
         (buffer (get-buffer-create "*slender-lint*")))
    (unless found (user-error "The linters find nothing in %s" (file-name-nondirectory file)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory (file-name-directory file))
        (insert (format "%d finding(s) in %s\n\n" (length found) (file-name-nondirectory file)))
        (dolist (f found)
          (insert (format "%s:%d:%d:%s: %s: %s\n" (file-name-nondirectory file)
                          (1+ (plist-get f :line)) (1+ (plist-get f :character))
                          (plist-get f :name) (plist-get f :kind) (plist-get f :message)))))
      (grep-mode)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

(provide 'slender-craft)
;;; slender-craft.el ends here
