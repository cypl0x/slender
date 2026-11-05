;;; slender-craft.el --- editing that understands Lean  -*- lexical-binding: t; -*-

;;; Commentary:

;; Motion by declaration, outline, selection by syntax, a lens showing the goal beside each
;; tactic, stepping through a proof, and refactorings that only return what elaborated:
;; case split, proof minimization, fixing a whole file.  Also a trust audit: which axioms
;; each declaration rests on, and whether a `sorry' is hiding in what it depends on.

;;; Code:

(require 'cl-lib)
(require 'compile)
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
                        (append (slender-lake-command) '("build")) " "))))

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

(defun slender--select (index)
  "Show range INDEX of the walk."
  (setq slender--selection-index index)
  (pcase-let ((`(,beg . ,end) (nth index slender--selection)))
    (goto-char end)
    (push-mark beg t t)
    (setq deactivate-mark nil)))

(defun slender-expand-selection ()
  "Select the syntax around point, then what encloses it."
  (interactive)
  (if (and (eq last-command 'slender-expand-selection) slender--selection)
      (slender--select (min (1+ slender--selection-index) (1- (length slender--selection))))
    (slender-doc-flush)
    (let* ((r (slender-rpc-request-sync
               slender--conn "textDocument/selectionRange"
               (list :textDocument (slender-doc-identifier)
                     :positions (vector (slender-doc-position)))
               5))
           (chain (cl-remove-if (lambda (c) (= (car c) (cdr c)))
                                (slender--selection-chain (aref r 0)))))
      (unless chain (user-error "No syntax here"))
      (setq slender--selection (cl-remove-duplicates chain :test #'equal :from-end t))
      (slender--select 0))))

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
         (table (mapcar (lambda (a) (cons (plist-get a :title) a)) actions)))
    (unless table (user-error "No step works here"))
    (slender--perform-action
     (cdr (assoc (completing-read "Next step: " table nil t) table)))))

;;; Case split

(defun slender--edit-range ()
  "Return the LSP range a generated tactic replaces at point."
  (let ((bounds (bounds-of-thing-at-point 'symbol)))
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

(defun slender--minimize-apply (r version)
  "Install the minimized proof R, computed for VERSION of this buffer."
  (let ((removed (plist-get r :removed)))
    (cond
     ((= 0 (length removed)) (message "Nothing to remove"))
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
      (message "Removed %d line(s) the proof did not need" (length removed))))))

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

;;; Audit

(defvar-local slender-audit--source nil "Audited buffer.")

(define-derived-mode slender-audit-mode tabulated-list-mode "Slender-Audit"
  "What each declaration of a file rests on."
  (setq tabulated-list-format [("" 2 t) ("declaration" 40 t) ("kind" 10 t) ("axioms" 0 t)])
  (tabulated-list-init-header))

(defun slender-audit--row (item source)
  "Return the table row of ITEM from buffer SOURCE."
  (let* ((axioms (append (plist-get item :axioms) nil))
         (sorry (plist-get item :sorry_))
         (classical '("propext" "Classical.choice" "Quot.sound"))
         (extra (cl-set-difference axioms (cons "sorryAx" classical) :test #'equal))
         (mark (cond (sorry (propertize "✗" 'face 'error))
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
  (let ((rows (cl-map 'list (lambda (it) (slender-audit--row it source)) items))
        (bad (cl-count-if (lambda (it) (plist-get it :sorry_)) items)))
    (with-current-buffer (get-buffer-create "*slender-audit*")
      (slender-audit-mode)
      (setq slender-audit--source source
            tabulated-list-entries rows
            header-line-format (format " %d declarations, %d resting on sorry"
                                       (length items) bad))
      (tabulated-list-print)
      (pop-to-buffer (current-buffer)))))

(provide 'slender-craft)
;;; slender-craft.el ends here
