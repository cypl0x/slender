;;; slender-diag.el --- diagnostics and checking progress for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Flymake is the diagnostics surface, so `flymake-goto-next-error', consult-flymake and
;; friends work unchanged.  Checking progress is shown directly in the text: code not
;; yet elaborated is dimmed, and the boundary moves through the file as Lean proceeds.
;; `goalsAccomplished' tags become fringe checkmarks instead of noise.

;;; Code:

(require 'cl-lib)
(require 'flymake)
(require 'slender-doc)
(require 'slender-tokens)

(declare-function slender-buffer-of-uri "slender")
(defvar slender-notification-functions)

(defface slender-checking '((t :inherit shadow)) "Text not yet checked." :group 'slender-faces)
(defface slender-accomplished-fringe '((t :inherit success)) "Finished proof." :group 'slender-faces)
(defface slender-unsolved '((t :underline (:style wave :color "orange")))
  "Span with unsolved goals." :group 'slender-faces)

(define-fringe-bitmap 'slender-check
  [#b00000001 #b00000011 #b10000110 #b11001100 #b01111000 #b00110000] nil nil 'center)

(defvar-local slender-diag--items nil "Raw diagnostics of the last publication.")
(defvar-local slender-diag--report nil "Function reporting to Flymake.")
(defvar-local slender-diag--marks nil "Fringe overlays of finished proofs.")
(defvar-local slender-progress--overlay nil "Overlay over unchecked text.")
(defvar-local slender-progress nil "Unchecked ranges as (BEG . END), nil when idle.")

(defvar slender-diag-update-hook nil "Run in the document buffer after new diagnostics.")
(defvar slender-progress-update-hook nil "Run in the document buffer after progress changes.")

(defun slender-diag--type (severity)
  "Return the Flymake type of LSP SEVERITY."
  (pcase severity (1 :error) (2 :warning) (_ :note)))

(defun slender-diag--tagged (d tag)
  "Return non-nil when diagnostic D carries the Lean TAG."
  (let ((tags (plist-get d :leanTags)))
    (and tags (cl-find tag tags))))

(defun slender-diag--flymake-items (items)
  "Convert the raw diagnostics ITEMS to Flymake diagnostics."
  (cl-loop
   for d in items
   unless (or (plist-get d :isSilent) (slender-diag--tagged d 2))
   collect
   (pcase-let* ((`(,beg . ,end) (slender-doc-range (plist-get d :range)))
                (end (if (= beg end) (min (point-max) (1+ end)) end)))
     (flymake-make-diagnostic (current-buffer) beg end
                              (slender-diag--type (plist-get d :severity))
                              (plist-get d :message)
                              (list :lsp d)))))

(defun slender-diag--report-now ()
  "Send stored diagnostics to Flymake."
  (when slender-diag--report
    (funcall slender-diag--report (slender-diag--flymake-items slender-diag--items)
             :region (cons (point-min) (point-max)))))

(defun slender-diag-backend (report-fn &rest _)
  "Flymake backend.  Diagnostics are pushed, so REPORT-FN is kept for later."
  (setq slender-diag--report report-fn)
  (slender-diag--report-now))

;; Newer versions of Flymake run a backend in an untrusted file only when it is marked safe, and
;; no file is trusted by default.  This one runs nothing: it shows what the server has sent.
(put 'slender-diag-backend 'flymake-always-safe t)

(defun slender-diag--add-marks (items)
  "Show fringe checkmarks for the finished proofs among ITEMS."
  (dolist (d items)
    (when (slender-diag--tagged d 2)
      (let* ((pos (slender-doc-pos (plist-get (plist-get d :range) :start)))
             (o (and (not (slender-diag--mark-at pos)) (make-overlay pos pos nil t))))
       (when o
        (overlay-put o 'before-string
                     (propertize " " 'display
                                 '(left-fringe slender-check slender-accomplished-fringe)))
        (overlay-put o 'slender-mark t)
        (push o slender-diag--marks))))))

(defun slender-diag--mark-at (pos)
  "Return non-nil when a checkmark sits at POS."
  (cl-some (lambda (o) (overlay-get o 'slender-mark)) (overlays-in pos pos)))

(defun slender-diag--prune-marks ()
  "Remove checkmarks of proofs no longer reported as finished."
  (let ((keep (make-hash-table :test #'eql)))
    (dolist (d slender-diag--items)
      (when (slender-diag--tagged d 2)
        (puthash (slender-doc-pos (plist-get (plist-get d :range) :start)) t keep)))
    (setq slender-diag--marks
          (cl-remove-if (lambda (o)
                          (unless (gethash (overlay-start o) keep)
                            (delete-overlay o)
                            t))
                        slender-diag--marks))))

(defun slender-diag--refutes-p (d)
  "Return non-nil when diagnostic D means that a proof is not finished."
  (or (eql (plist-get d :severity) 1)
      (string-search "sorry" (or (plist-get d :message) ""))))

(defun slender-diag--refute-marks (items)
  "Remove the checkmark of each declaration that one of ITEMS shows is unfinished.
No order of notifications may leave a mark on a broken proof.  Marks are
otherwise pruned when checking ends, of which a small file reports
nothing.  This costs per problem, not per mark, as a long file has many."
  (dolist (d items)
    (when (slender-diag--refutes-p d)
      (let* ((pos (slender-doc-pos (plist-get (plist-get d :range) :start)))
             (start (or (slender-doc--command-start pos) pos))
             (end (or (slender-doc--boundary pos) (point-max))))
        (dolist (o (overlays-in start end))
          (when (overlay-get o 'slender-mark)
            (setq slender-diag--marks (delq o slender-diag--marks))
            (delete-overlay o)))))))

(defvar slender-diag-interval 0.2
  "Least seconds between repaints of arriving diagnostics.")

(defvar-local slender-diag--pending nil "Unapplied publications, newest first.")
(defvar-local slender-diag--timer nil "Timer applying pending publications.")

(defun slender-diag--flush-pending ()
  "Apply pending publications in order."
  (let ((batch (reverse slender-diag--pending)))
    (setq slender-diag--pending nil)
    ;; A full publication makes everything before it irrelevant.
    (when-let* ((tail (cl-member-if-not (lambda (p) (plist-get p :isIncremental))
                                        (reverse batch))))
      (setq batch (memq (car tail) batch)))
    (mapc #'slender-diag--apply batch)
    (run-hooks 'slender-diag-update-hook)))

(defun slender-diag--publish (buffer params)
  "Accept PARAMS of publishDiagnostics for BUFFER, repainting at a limited rate.
The first of a burst shows at once, so a fresh error is not delayed."
  (with-current-buffer buffer
    (cond
     (slender-diag--timer (push params slender-diag--pending))
     (t
      (push params slender-diag--pending)
      (slender-diag--flush-pending)
      (setq slender-diag--timer
            (run-with-timer
             slender-diag-interval nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq slender-diag--timer nil)
                   (when slender-diag--pending
                     (slender-diag--flush-pending)))))))))))

(defun slender-diag--apply (params)
  "Install the publication PARAMS in the current buffer."
  (let ((fresh (append (plist-get params :diagnostics) nil)))
      (cond
       ((plist-get params :isIncremental)
        ;; Only additions: Flymake appends when no region is given, and nothing
        ;; already shown is touched, so a long file stays linear.
        (setq slender-diag--items (nconc slender-diag--items fresh))
        (when slender-diag--report
          (funcall slender-diag--report (slender-diag--flymake-items fresh)))
        (slender-diag--add-marks fresh))
       (t
        (setq slender-diag--items fresh)
        (slender-diag--report-now)
        ;; After an edit this list is partial while checking catches up, and removing
        ;; marks to add them again costs thousands of overlay changes.  Pruning waits
        ;; for the end of checking.
        (slender-diag--add-marks fresh)))
      ;; A new mark may land on a declaration with an older problem.
      (slender-diag--refute-marks
       (if (cl-some (lambda (d) (slender-diag--tagged d 2)) fresh) slender-diag--items fresh))))

(defvar slender-progress-interval 0.25
  "Least seconds between redraws of the checking boundary.")

(defvar-local slender-progress--pending nil "Latest fileProgress params, unapplied.")
(defvar-local slender-progress--timer nil "Timer applying pending progress.")

(defvar-local slender-progress--lines nil "Lines (FIRST . LAST) last shown.")
(defvar-local slender-progress--percent nil "Percentage last shown.")

(defun slender-progress--line-span (processing)
  "Return (FIRST . LAST), the lines spanned by PROCESSING, or nil."
  (when (> (length processing) 0)
    (let (lo hi)
      (cl-loop for p across processing do
               (let* ((range (plist-get p :range))
                      (s (plist-get (plist-get range :start) :line))
                      (e (plist-get (plist-get range :end) :line)))
                 (setq lo (if lo (min lo s) s) hi (if hi (max hi e) e))))
      (cons lo hi))))

(defun slender-progress--bounds (processing)
  "Return (BEG . END) positions spanning the ranges in PROCESSING, or nil.
Lean sends one range per running command, so only the extremes become
buffer positions."
  (when (> (length processing) 0)
    (let (lo hi)
      (cl-loop for p across processing do
               (let* ((range (plist-get p :range))
                      (s (plist-get range :start))
                      (e (plist-get range :end)))
                 (when (or (null lo) (< (plist-get s :line) (plist-get lo :line)))
                   (setq lo s))
                 (when (or (null hi) (> (plist-get e :line) (plist-get hi :line)))
                   (setq hi e))))
      (cons (slender-doc-pos lo) (slender-doc-pos hi)))))

(defun slender-progress--apply ()
  "Show the newest progress state."
  (let* ((params slender-progress--pending)
         (span (slender-progress--line-span (plist-get params :processing)))
         (same (equal span slender-progress--lines))
         (bounds (unless same (slender-progress--bounds (plist-get params :processing))))
         (ov slender-progress--overlay))
    (setq slender-progress--pending nil
          slender-progress--lines span)
    ;; Each overlay change repaints the window: nothing moved, nothing to do.
    (unless same
      (slender-progress--show bounds ov))))

(defun slender-progress--show (bounds ov)
  "Move the boundary to BOUNDS using overlay OV."
  (progn
    (setq slender-progress (and bounds (list bounds)))
    (slender-timing--record slender-progress)
    (unless bounds (slender-diag--prune-marks))
    (cond ((null bounds) (when ov (delete-overlay ov)))
          ((and ov (overlay-buffer ov)) (move-overlay ov (car bounds) (cdr bounds)))
          (t (setq ov (make-overlay (car bounds) (cdr bounds) nil t t)
                   slender-progress--overlay ov)
             (overlay-put ov 'face 'slender-checking)
             (overlay-put ov 'priority -10)))
    (if bounds
        (slender-tok-progress (car bounds))
      (setq slender-tok--seen-to 1)
      (slender-tok-schedule))
    (let ((percent (and bounds (/ (* 100 (car bounds)) (max 1 (buffer-size))))))
      (unless (equal percent slender-progress--percent)
        (setq slender-progress--percent percent)
        (force-mode-line-update)))
    (run-hooks 'slender-progress-update-hook)))

(defun slender-progress--update (buffer params)
  "Note the fileProgress PARAMS for BUFFER and redraw at a limited rate.
The end of checking is shown at once."
  (with-current-buffer buffer
    (setq slender-progress--pending params)
    (cond
     ((= 0 (length (plist-get params :processing)))
      (when slender-progress--timer
        (cancel-timer slender-progress--timer)
        (setq slender-progress--timer nil))
      (slender-progress--apply))
     ((null slender-progress--timer)
      (slender-progress--apply)
      (setq slender-progress--timer
            (run-with-timer
             slender-progress-interval nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq slender-progress--timer nil)
                   (when slender-progress--pending
                     (slender-progress--apply)))))))))))

;;; Timing

(defvar-local slender-timing--marks nil "Boundary samples (POS . TIME), newest first.")

(defun slender-timing--record (ranges)
  "Sample the checking boundary given by RANGES."
  (let ((pos (if ranges (apply #'min (mapcar #'car ranges)) (point-max)))
        (now (float-time)))
    ;; An edit restarts checking further up: samples below it no longer apply.
    (while (and slender-timing--marks (> (caar slender-timing--marks) pos))
      (pop slender-timing--marks))
    (unless (and slender-timing--marks (= (caar slender-timing--marks) pos))
      (push (cons pos now) slender-timing--marks))))

(defun slender-timing-entries ()
  "Return (MS LINE TEXT POS) for each checked span, slowest first."
  (let (out)
    (cl-loop for (b a) on slender-timing--marks
             while a do
             (let ((pos (car a)))
               (push (list (* 1000 (- (cdr b) (cdr a)))
                           (line-number-at-pos pos t)
                           (save-excursion
                             (goto-char pos)
                             (skip-chars-forward " \t\n")
                             (buffer-substring-no-properties (point) (pos-eol)))
                           pos)
                     out)))
    (sort out (lambda (x y) (> (car x) (car y))))))

(define-derived-mode slender-timing-mode tabulated-list-mode "Slender-Timing"
  "Checking time per span of the document."
  (setq tabulated-list-format [("ms" 9 slender-timing--ms) ("line" 6 nil) ("source" 0 nil)])
  (tabulated-list-init-header))

(defun slender-timing--ms (a b)
  "Sort predicate on the ms column of rows A and B."
  (> (string-to-number (aref (cadr a) 0)) (string-to-number (aref (cadr b) 0))))

(defun slender-timing ()
  "Show where the checker spent its time, slowest first.
RET jumps to the source."
  (interactive)
  (let ((entries (slender-timing-entries)) (source (current-buffer)))
    (with-current-buffer (get-buffer-create "*slender-timing*")
      (slender-timing-mode)
      (setq tabulated-list-entries
            (mapcar
             (pcase-lambda (`(,ms ,line ,text ,pos))
               (list pos (vector (format "%.0f" ms) (number-to-string line)
                                 (list text 'action
                                       (lambda (_)
                                         (pop-to-buffer source)
                                         (goto-char pos))))))
             entries))
      (tabulated-list-print)
      (pop-to-buffer (current-buffer)))))

(defun slender-diag--on-notification (conn method params)
  "Handle diagnostics and progress METHOD with PARAMS from CONN."
  (pcase method
    ("textDocument/publishDiagnostics"
     (when-let* ((buffer (slender-buffer-of-uri conn (plist-get params :uri))))
       (slender-diag--publish buffer params)))
    ("$/lean/fileProgress"
     (when-let* ((buffer (slender-buffer-of-uri
                          conn (plist-get (plist-get params :textDocument) :uri))))
       (slender-progress--update buffer params)))))

(defun slender-restart-file ()
  "Recheck this file against the current state of its imports."
  (interactive)
  (slender-doc-close)
  (slender-doc-open)
  (slender-tok-schedule))

(add-hook 'slender-notification-functions #'slender-diag--on-notification)

(defcustom slender-diagnostics-ui 'flymake
  "What shows diagnostics: `flymake', `flycheck', or nil for the panel only."
  :type '(choice (const flymake) (const flycheck) (const nil)) :group 'slender)

(declare-function slender-flycheck-enable "slender-flycheck")

(defun slender-diag-enable ()
  "Enable diagnostics in this buffer."
  (pcase slender-diagnostics-ui
    ('flymake
     (add-hook 'flymake-diagnostic-functions #'slender-diag-backend nil t)
     (flymake-mode 1))
    ('flycheck
     (require 'slender-flycheck)
     (slender-flycheck-enable))))

(defcustom slender-progress-symbols '("⏳" "◴" "…")
  "Symbols that mark checking in the mode line, best first.
The first one the frame has a font for is shown: the hourglass is an
emoji, and a machine without an emoji font would draw it as a box."
  :type '(repeat string) :group 'slender)

(defvar slender--progress-symbol nil
  "Chosen symbol of `slender-progress-symbols' per display, as (DISPLAY . SYMBOL).")

(defcustom slender-symbol-fonts
  '("DejaVu Sans Mono" "Noto Sans Symbols" "Symbola" "DejaVu Sans" "FreeSerif" "Unifont")
  "Fonts for the symbols Lean prints that fonts often lack, first found wins.
Lean marks inaccessible names with ✝.  Where the default font has no
such glyph Emacs may pick a colour emoji font, and ✝ turns into a
picture.  Set to nil to leave fontsets alone."
  :type '(repeat string) :group 'slender)

(declare-function set-fontset-font "fontset.c")

(defconst slender--text-symbols '(?✝)
  "Characters Lean prints that should look like text, not emoji.")

(defvar slender--symbol-fonts-done nil
  "Non-nil once `slender-symbol-fonts' went into the default fontset.")

(defun slender--symbol-fonts ()
  "Prefer text fonts for `slender--text-symbols', once per session."
  ;; A daemon may open Lean files before it has a graphic frame: then on the first one.
  (unless (display-graphic-p)
    (add-hook 'server-after-make-frame-hook #'slender--symbol-fonts))
  ;; An Emacs built without a window system has no fontsets at all.
  (when (and slender-symbol-fonts (display-graphic-p) (fboundp 'set-fontset-font)
             (not slender--symbol-fonts-done))
    (setq slender--symbol-fonts-done t)
    ;; Prepended in reverse, so that the first in the list comes first.  A font without the
    ;; glyph is passed over by Emacs, which then tries the next.
    (dolist (family (reverse slender-symbol-fonts))
      (when (find-font (font-spec :family family))
        (dolist (char slender--text-symbols)
          (set-fontset-font t char family nil 'prepend))))))

(defun slender--displayable-p (char)
  "Whether the selected frame has a glyph for CHAR.
On a graphic frame this asks for the font that would draw it:
`char-displayable-p' answers `unicode' for the hourglass even where no
font has it."
  (if (display-graphic-p)
      (let ((font (internal-char-font nil char)))
        (and font (cdr font) t))
    (char-displayable-p char)))

(defun slender--progress-symbol ()
  "The first symbol of `slender-progress-symbols' the selected frame can display."
  (let ((display (frame-parameter nil 'display)))
    (or (cdr (assoc display slender--progress-symbol))
        (let ((symbol (or (cl-find-if (lambda (s) (slender--displayable-p (string-to-char s)))
                                      slender-progress-symbols)
                          "")))
          (push (cons display symbol) slender--progress-symbol)
          symbol))))

(defun slender-mode-line ()
  "Return the checking indicator, for `mode-line-process'.
The mode line reads `%' in it as the start of a construct, so the percent
sign is doubled; Doom's mode line formats `mode-line-process' once more,
so there it is doubled twice."
  (if slender-progress
      (format " %s%d%s" (slender--progress-symbol)
              (/ (* 100 (1- (apply #'min (mapcar #'car slender-progress))))
                 (max 1 (buffer-size)))
              (if (bound-and-true-p doom-modeline-mode) "%%%%" "%%"))
    ""))

(defun slender-abort ()
  "Stop checking at the running command, or resume if already stopped."
  (interactive)
  (cond
   (slender-doc--paused
    (slender-doc-resume)
    (message "Checking the whole file again"))
   (slender-progress
    (let ((cut (slender-doc-pause (caar slender-progress))))
      (when cut
        (message "Stopped at line %d: %s resumes" (line-number-at-pos cut)
                 (substitute-command-keys "\\[slender-abort]")))))
   (t (message "Nothing is being checked"))))

(provide 'slender-diag)
;;; slender-diag.el ends here
