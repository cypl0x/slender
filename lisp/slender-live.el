;;; slender-live.el --- unsaved imports, evaluation, document preview  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `slender-live-imports' lets files see the unsaved text of what they import: when an
;; imported buffer rests, its text is compiled into `.lake/slender-shadow', and the server
;; substitutes that olean for the real one.  `slender-eval' runs an expression in the
;; environment at point and shows the result beside it.  `slender-preview' reads a file as
;; a document.

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'slender-panel)

(declare-function slender--dependents "slender")
(declare-function slender-lake-command "slender-craft")
(declare-function slender--module-name "slender")
(declare-function slender-restart-file "slender-diag")

;;; Unsaved imports

(defcustom slender-live-imports t
  "When non-nil, open files see the unsaved text of the files they import."
  :type 'boolean :group 'slender)

(defcustom slender-live-delay 1.0
  "Seconds an imported buffer must rest before it is compiled."
  :type 'number :group 'slender)

(defvar-local slender-live--timer nil "Idle timer of this buffer.")
(defvar-local slender-live--process nil "Running compilation.")

(defun slender-live--shadow-dir ()
  "Return the shadow root of this project."
  (expand-file-name ".lake/slender-shadow/" (slender-conn-root slender--conn)))

(defun slender-live--paths (module)
  "Return (SOURCE . OLEAN) of the shadow of MODULE."
  (let ((base (expand-file-name (string-replace "." "/" module) (slender-live--shadow-dir))))
    (cons (concat base ".lean") (concat base ".olean"))))

(defun slender-live--restart (buffers)
  "Recheck BUFFERS."
  (dolist (b buffers)
    (when (buffer-live-p b)
      (with-current-buffer b (slender-restart-file)))))

(defun slender-live--compile ()
  "Compile this buffer's unsaved text and let its dependents see it."
  (when (and slender--attached (buffer-modified-p)
             (not (process-live-p slender-live--process)))
    (when-let* ((dependents (slender--dependents (current-buffer))))
      (pcase-let* ((module (slender--module-name (current-buffer)))
                   (`(,source . ,olean) (slender-live--paths module))
                   (text (save-restriction (widen) (buffer-string)))
                   (default-directory (slender-conn-root slender--conn)))
        (make-directory (file-name-directory source) t)
        (let ((coding-system-for-write 'utf-8))
          (with-temp-file source (insert (substring-no-properties text))))
        (setq slender-live--process
              (make-process
               :name "slender-shadow" :noquery t :buffer nil :connection-type 'pipe
               :stderr (get-buffer-create " *slender-shadow*")
               :command (append (slender-lake-command)
                                (list "env" "lean" "-R" (slender-live--shadow-dir)
                                      "-o" olean source))
               :sentinel (lambda (proc _)
                           (when (and (memq (process-status proc) '(exit))
                                      (= 0 (process-exit-status proc)))
                             (slender-live--restart dependents)))))))))

(defun slender-live--schedule (&rest _)
  "Compile once this buffer has rested."
  (when (and slender-live-imports slender--conn
             (cdr (plist-get (slender-conn-plist slender--conn) :buffers)))
    (when slender-live--timer (cancel-timer slender-live--timer))
    (setq slender-live--timer
          (run-with-timer slender-live-delay nil
                          (let ((buffer (current-buffer)))
                            (lambda ()
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (setq slender-live--timer nil)
                                  (slender-live--compile)))))))))

(defun slender-live-drop-shadow ()
  "Forget the shadow of this buffer, now that its file is current."
  (when slender--attached
    (pcase-let ((`(,source . ,olean) (slender-live--paths
                                      (slender--module-name (current-buffer)))))
      (dolist (f (list source olean))
        (when (file-exists-p f) (delete-file f))))))

(defun slender-live-enable ()
  "Enable unsaved import tracking in this buffer."
  (add-hook 'after-change-functions #'slender-live--schedule nil t)
  (add-hook 'before-save-hook #'slender-live-drop-shadow nil t))

;;; Evaluation

(defface slender-eval-result '((t :inherit success)) "Evaluation result." :group 'slender-faces)
(defface slender-eval-error '((t :inherit error)) "Evaluation failure." :group 'slender-faces)

(defvar-local slender-eval--overlay nil "Overlay showing the last result.")

(defun slender-eval--show (ok output)
  "Show OUTPUT beside the current line, marked as success when OK."
  (when slender-eval--overlay (delete-overlay slender-eval--overlay))
  (let ((o (make-overlay (pos-eol) (pos-eol))))
    (overlay-put o 'after-string
                 (propertize (concat "  ⇒ " (car (last (split-string output "\n" t))))
                             'face (if ok 'slender-eval-result 'slender-eval-error)))
    (setq slender-eval--overlay o))
  (message "%s" output))

(defun slender-eval (text)
  "Evaluate TEXT in the environment at point and show the result inline.
Commands such as #check pass through.  The buffer is not changed."
  (interactive
   (list (if (use-region-p)
             (buffer-substring-no-properties (region-beginning) (region-end))
           (read-string "Evaluate: " (thing-at-point 'symbol t)))))
  (slender-require-server)
  (slender-doc-flush)
  (let ((pos (slender-doc-position)) (buffer (current-buffer)))
    (slender-rpc-call
     "Slender.eval" (list :position pos :text text :logpoints (slender-logpoints--wire)) pos
     (lambda (r)
       (with-current-buffer buffer
         (slender-eval--show (plist-get r :ok) (plist-get r :output))))
     (lambda (e) (message "slender-eval: %s" (plist-get e :message))))))

;;; REPL

(defvar-local slender-repl--source nil "Lean buffer whose environment this REPL uses.")

(defun slender-repl--send (_proc input)
  "Evaluate INPUT in the environment at the end of the source buffer."
  (let ((repl (current-buffer)) (source slender-repl--source))
    (if (not (buffer-live-p source))
        (comint-output-filter (get-buffer-process repl) "source buffer is gone\nλ> ")
      (with-current-buffer source
        (slender-doc-flush)
        (let ((pos (save-excursion
                     (goto-char (point-max))
                     (skip-chars-backward " \t\n")
                     (slender-doc-position))))
          (slender-rpc-call
           "Slender.eval" (list :position pos :text (string-trim input) :logpoints []) pos
           (lambda (r)
             (when (buffer-live-p repl)
               (with-current-buffer repl
                 (comint-output-filter (get-buffer-process repl)
                                       (concat (plist-get r :output) "\nλ> ")))))
           (lambda (e)
             (when (buffer-live-p repl)
               (with-current-buffer repl
                 (comint-output-filter (get-buffer-process repl)
                                       (concat (plist-get e :message) "\nλ> ")))))))))))

(define-derived-mode slender-repl-mode comint-mode "Slender-REPL"
  "Evaluate Lean in the environment of a file."
  (setq-local comint-prompt-regexp "^λ> "
              comint-input-sender #'slender-repl--send
              comint-process-echoes nil))

;;;###autoload
(defun slender-repl ()
  "Open a REPL over the environment of this file.
Everything the file declares is in scope, and nothing is written to it."
  (interactive)
  (slender-require-server)
  (let ((source (current-buffer))
        (buffer (get-buffer-create (format "*slender-repl %s*" (buffer-name)))))
    (with-current-buffer buffer
      (unless (comint-check-proc buffer)
        (slender-repl-mode)
        (setq slender-repl--source source)
        (let ((proc (start-process "slender-repl" buffer "cat")))
          (set-process-query-on-exit-flag proc nil)
          (goto-char (point-max))
          (comint-output-filter proc "λ> "))))
    (pop-to-buffer buffer)
    buffer))

;;; Logpoints

(defvar-local slender-logpoints nil "Overlays marking logpoints.")

(define-fringe-bitmap 'slender-logpoint [#b00111100 #b01111110 #b01111110 #b00111100])

(defun slender-logpoints--line-text (vars indent line)
  "Return the print statement for VARS, indented by INDENT, labelled with LINE."
  (format "%sIO.println s!\"L%d:%s\"" (make-string indent ?\s) (1+ line)
          (mapconcat (lambda (v) (format " %s={%s}" v v))
                     (split-string vars "[, ]+" t) "")))

(defun slender-logpoint-toggle (vars)
  "Print the variables VARS, comma separated, when running reaches this line.
Without VARS, or on a line that has one, remove it.  Runs of
`slender-eval' below this line show the output.  Works in `IO' code.  The
buffer is not changed: the lines exist only in a private copy."
  (interactive (list (unless (slender-logpoints--at (pos-bol))
                       (read-string "Log variables: "))))
  (let ((existing (slender-logpoints--at (pos-bol))))
    (if existing
        (progn (delete-overlay existing)
               (setq slender-logpoints (delq existing slender-logpoints)))
      (let ((o (make-overlay (pos-bol) (pos-bol))))
        (overlay-put o 'slender-logpoint
                     (cons vars (current-indentation)))
        (overlay-put o 'before-string
                     (propertize " " 'display '(left-fringe slender-logpoint warning)))
        (push o slender-logpoints)))))

(defun slender-logpoints--at (pos)
  "Return the logpoint overlay at POS."
  (cl-find-if (lambda (o) (overlay-get o 'slender-logpoint)) (overlays-in pos pos)))

(defun slender-logpoints--wire ()
  "Return the logpoints as the server expects them."
  (vconcat
   (mapcar (lambda (o)
             (pcase-let* ((`(,vars . ,indent) (overlay-get o 'slender-logpoint))
                          (line (1- (line-number-at-pos (overlay-start o) t))))
               (list :line line
                     :text (slender-logpoints--line-text vars indent line))))
           slender-logpoints)))

;;; Document preview

(defface slender-preview-decl '((t :inherit (fixed-pitch font-lock-function-name-face)))
  "Declarations in the preview." :group 'slender-faces)

(defun slender-preview--strip (text)
  "Remove the comment delimiters of doc comment TEXT."
  (string-trim (replace-regexp-in-string "\\`/-[-!]\\|-/\\'" "" text)))

(defun slender-preview--heading (line)
  "Return LINE with a Markdown heading rendered, or as it is."
  (if (string-match "\\`\\(#+\\) +\\(.*\\)" line)
      (let ((level (length (match-string 1 line))))
        (propertize (match-string 2 line)
                    'face (list :inherit 'bold :height (max 1.0 (- 1.5 (* 0.15 level))))))
    line))

(defun slender-preview ()
  "Show the documentation of this file as a document.
RET on a declaration jumps to it."
  (interactive)
  (let ((source (current-buffer)) (items nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^/-[-!]" nil t)
        (let* ((beg (match-beginning 0))
               (module (eq (char-before) ?!))
               (end (progn (search-forward "-/" nil t) (point)))
               (decl (unless module
                       (save-excursion
                         (forward-line 1)
                         (cons (point) (buffer-substring-no-properties (point) (pos-eol)))))))
          (push (list (slender-preview--strip (buffer-substring-no-properties beg end)) decl)
                items))))
    (with-current-buffer (get-buffer-create "*slender-preview*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (pcase-dolist (`(,text ,decl) (nreverse items))
          (when decl
            (insert-text-button (cdr decl) 'face 'slender-preview-decl 'follow-link t
                                'action (let ((pos (car decl)))
                                          (lambda (_)
                                            (pop-to-buffer source)
                                            (goto-char pos))))
            (insert "\n"))
          (insert (mapconcat #'slender-preview--heading (split-string text "\n") "\n") "\n\n"))
        (goto-char (point-min)))
      (special-mode)
      (setq-local word-wrap t truncate-lines nil)
      (pop-to-buffer (current-buffer)))))

(provide 'slender-live)
;;; slender-live.el ends here
