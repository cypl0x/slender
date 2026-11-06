;;; slender-doc.el --- document synchronization for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Incremental text sync.  Positions are UTF-16 as LSP requires.  Each buffer change is
;; recorded as a replacement of the range named by `before-change-functions', with the
;; new text read back through markers, which stays correct when Emacs reports a before
;; range wider than the after range (`capitalize-word', `fill-paragraph').

;;; Code:

(require 'cl-lib)
(require 'slender-rpc)

(defvar-local slender--conn nil "Connection serving this buffer.")
(defvar-local slender--attached nil "Non-nil once this buffer is open on the server.")
(defvar-local slender--uri nil "Document URI.")
(defvar-local slender--version 0 "Document version.")
(defvar-local slender-doc--changes nil "Unsent content changes, newest first.")
(defvar-local slender-doc--before nil "State captured by the before-change hook.")
(defvar-local slender-doc--timer nil "Timer flushing unsent changes.")

(defvar slender-doc-flush-hook nil
  "Run in the document buffer after didChange was sent.")

(declare-function slender-tok-edit "slender-tokens")
(declare-function slender-tok-resync "slender-tokens")

(defun slender-doc-col (pos)
  "Return the UTF-16 column of POS."
  (save-excursion
    (let* ((inhibit-field-text-motion t)
           (bol (progn (goto-char pos) (pos-bol)))
           (col (- pos bol)))
      (goto-char bol)
      (while (progn (skip-chars-forward "\u0000-￿" pos) (< (point) pos))
        (setq col (1+ col))
        (forward-char 1))
      col)))

(defun slender-doc-position (&optional pos)
  "Return the LSP position of POS, default point."
  (let ((pos (or pos (point))))
    (list :line (1- (line-number-at-pos pos t)) :character (slender-doc-col pos))))

(defvar-local slender-doc--anchor nil
  "Last line visited, as (TICK LINE . POS), so that nearby lookups stay local.")

(defun slender-doc--goto-line (line)
  "Move to the start of zero-based LINE, from the last line visited if still valid.
Servers send positions in document order, so walking from the previous
one makes a whole batch linear instead of quadratic."
  (let ((a slender-doc--anchor) (tick (buffer-chars-modified-tick)))
    (if (and a (= (car a) tick))
        (progn (goto-char (cddr a)) (forward-line (- line (cadr a))))
      (goto-char (point-min))
      (forward-line line))
    (setq slender-doc--anchor (cons tick (cons line (point))))))

(defun slender-doc-pos (position)
  "Return the buffer position of the LSP POSITION plist."
  (save-excursion
    (save-restriction
      (widen)
      (slender-doc--goto-line (plist-get position :line))
      (let ((left (plist-get position :character)) (eol (pos-eol)))
        (while (and (> left 0) (< (point) eol))
          (setq left (- left (if (> (char-after) #xFFFF) 2 1)))
          (forward-char 1))
        (point)))))

(defun slender-doc-range (range)
  "Return (BEG . END) for the LSP RANGE plist."
  (cons (slender-doc-pos (plist-get range :start))
        (slender-doc-pos (plist-get range :end))))

(defun slender-doc-identifier ()
  "Return the TextDocumentIdentifier of this buffer."
  (list :uri slender--uri))

(defun slender-doc-goal-point ()
  "Return where to ask for the goal at point.
Lean answers with the state after a tactic for any place past its first
character.  For `sorry' that is no goal at all, while the goal it stands
for is the one wanted, so anywhere on the word means its start."
  (save-excursion
    (let ((bounds (bounds-of-thing-at-point 'symbol)))
      (if (and bounds (equal (buffer-substring-no-properties (car bounds) (cdr bounds)) "sorry"))
          (car bounds)
        (point)))))

(defun slender-doc-position-params (&optional pos)
  "Return TextDocumentPositionParams at POS."
  (list :textDocument (slender-doc-identifier) :position (slender-doc-position pos)))

;;; Visibility-driven checking

(defcustom slender-check-visible nil
  "When non-nil, Lean sees a file only as far as it has been shown.
The document sent to the server ends at a command boundary past the
window.  Scrolling or jumping further extends it.  Long files then cost
only what is read, as with Isabelle's visible perspective."
  :type 'boolean :group 'slender)

(defvar slender-doc-visible-margin 2000
  "Characters past the window end that are checked as well.")

(defvar-local slender-doc--limit nil
  "Marker where the document known to the server ends, nil for the whole file.")

(defvar slender--top-level)

(defun slender-doc--boundary (pos)
  "Return the start of the first command after POS, or nil at the end of the file."
  (save-excursion
    ;; Strictly after POS: a command starting right there is not a new boundary.
    (goto-char (min (point-max) (1+ pos)))
    (when (re-search-forward (concat "^" slender--top-level) nil t)
      (match-beginning 0))))

(defun slender-doc--extend (pos)
  "Make the server's document reach past POS."
  (when (and slender-doc--limit (>= pos slender-doc--limit))
    (save-restriction
      (widen)
      (let* ((boundary (slender-doc--boundary pos))
             (stop (or boundary (point-max)))
             (at (slender-doc-position slender-doc--limit)))
        (push (list :range (list :start at :end at)
                    :text (buffer-substring-no-properties slender-doc--limit stop))
              slender-doc--changes)
        (setq slender--version (1+ slender--version))
        (if boundary
            (set-marker slender-doc--limit stop)
          (set-marker slender-doc--limit nil)
          (setq slender-doc--limit nil))
        (slender-doc-flush)))))

(defvar-local slender-doc--paused nil
  "Non-nil while the user stopped checking at `slender-doc--limit'.")

(defun slender-doc--command-start (pos)
  "Return the start of the command holding POS, or nil before the first one.
Any text at the margin counts, as `run_cmd' and user syntax start commands too."
  (save-excursion
    (goto-char pos)
    (end-of-line)
    (when (re-search-backward "^[[:alpha:]#@]" nil t)
      (match-beginning 0))))

(defun slender-doc-pause (pos)
  "Stop checking at the command holding POS.
The server loses the rest of the file, which is what cancels a running
command.  Every other route to it would only ask the server to check more."
  (save-restriction
    (widen)
    (let* ((cut (or (slender-doc--command-start pos) pos))
           (end (or slender-doc--limit (point-max))))
      (when (< cut end)
        (push (list :range (list :start (slender-doc-position cut)
                                 :end (slender-doc-position end))
                    :text "")
              slender-doc--changes)
        (setq slender--version (1+ slender--version))
        (if slender-doc--limit
            (set-marker slender-doc--limit cut)
          (setq slender-doc--limit (copy-marker cut)))
        ;; Scrolling must not undo this.
        (remove-hook 'window-scroll-functions #'slender-doc--on-scroll t)
        (setq slender-doc--paused t)
        (slender-doc-flush)
        cut))))

(defun slender-doc-resume ()
  "Give the server the whole file again."
  (setq slender-doc--paused nil)
  (slender-doc--extend (point-max)))

(defun slender-doc--on-scroll (win _start)
  "Extend the server's document to cover WIN."
  (when slender-doc--limit
    (with-current-buffer (window-buffer win)
      (slender-doc--extend (min (point-max)
                                (+ (window-end win t) slender-doc-visible-margin))))))

(defun slender-doc--initial-limit ()
  "Set the first boundary from the selected window, or the buffer start."
  (when slender-check-visible
    (let* ((win (get-buffer-window))
           (end (+ (if win (window-end win t) (point-min)) slender-doc-visible-margin))
           (boundary (and (< end (point-max)) (slender-doc--boundary end))))
      (when boundary
        (setq slender-doc--limit (copy-marker boundary))
        (add-hook 'window-scroll-functions #'slender-doc--on-scroll nil t)))))

(defvar-local slender-doc--lost nil
  "Non-nil when a change escaped tracking, so the next flush sends the whole text.")

(defun slender-doc--before-change (beg end)
  "Capture positions of a change over BEG..END."
  (save-restriction
    (widen)
    ;; An edit across the boundary must be seen by the server in one piece.
    (when (and slender-doc--limit (< beg slender-doc--limit) (> end slender-doc--limit))
      (slender-doc--extend end))
    ;; Two before calls in a row mean the first change will never be reported properly.
    (when slender-doc--before (setq slender-doc--lost t))
    (setq slender-doc--before
          (list (slender-doc-position beg) (slender-doc-position end) beg end
                (and slender-doc--limit (>= beg slender-doc--limit))))))

(defun slender-doc--after-change (beg end len)
  "Record the change of BEG..END, which had length LEN before it.
The range from the before hook can be wider, as with `capitalize-word'.
What it holds now follows from its old end and the change in length.
Markers cannot do this: `transpose-regions' moves them with the text."
  (pcase slender-doc--before
    ('nil (setq slender-doc--lost t))
    (`(,lsp-beg ,lsp-end ,b0 ,e0 ,hidden)
     (setq slender-doc--before nil)
     (save-restriction
       (widen)
       (let ((e1 (+ e0 (- end beg) (- len))))
         (if (or (> b0 beg) (< e0 (+ beg len)) (> e1 (point-max)))
             (setq slender-doc--lost t)
           (unless hidden
             (push (list :range (list :start lsp-beg :end lsp-end)
                         :text (buffer-substring-no-properties b0 e1))
                   slender-doc--changes))
           ;; Emacs clears the change hooks when one signals, which would end all
           ;; syncing without a word.  Nothing may escape from here.
           (condition-case err
               (let ((new-end (slender-doc-position e1)))
                 (slender-tok-edit (plist-get lsp-beg :line) (plist-get lsp-beg :character)
                                   (plist-get lsp-end :line) (plist-get lsp-end :character)
                                   (plist-get new-end :line) (plist-get new-end :character)))
             (error
              (push (cons "slender-tok-edit" err) slender-rpc-errors)
              (slender-tok-resync))))))))
  (setq slender--version (1+ slender--version))
  (slender-doc--schedule))

(defun slender-doc--schedule ()
  "Arrange for a flush once Emacs is idle."
  (unless slender-doc--timer
    (setq slender-doc--timer
          (run-with-idle-timer 0 nil
                               (let ((buffer (current-buffer)))
                                 (lambda ()
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (slender-doc-flush)))))))))

(defun slender-doc-flush ()
  "Send unsent changes."
  (when slender-doc--timer
    (cancel-timer slender-doc--timer)
    (setq slender-doc--timer nil))
  (when slender-doc--lost
    (setq slender-doc--changes
          (list (list :text (save-restriction
                              (widen)
                              (buffer-substring-no-properties
                               (point-min) (or slender-doc--limit (point-max))))))
          slender-doc--lost nil)
    (when (fboundp 'slender-tok-resync) (slender-tok-resync)))
  (when (and slender-doc--changes slender--conn)
    ;; The queue must be empty before sending: while `process-send-string' waits on the
    ;; pipe, Emacs runs timers, and one of them flushing again would send it all twice.
    (let ((changes (nreverse slender-doc--changes)))
      (setq slender-doc--changes nil)
      (slender-rpc-notify
       slender--conn "textDocument/didChange"
       (list :textDocument (list :uri slender--uri :version slender--version)
             :contentChanges (vconcat changes))))
    (run-hooks 'slender-doc-flush-hook)))

(defun slender-doc--after-save ()
  "Tell the server this document was saved."
  (when slender--conn
    (slender-doc-flush)
    (slender-rpc-notify slender--conn "textDocument/didSave"
                        (list :textDocument (slender-doc-identifier)))))

(defun slender-doc-open ()
  "Announce this buffer on its connection."
  (setq slender--version 1
        slender-doc--changes nil)
  (add-hook 'before-change-functions #'slender-doc--before-change nil t)
  (add-hook 'after-change-functions #'slender-doc--after-change nil t)
  (add-hook 'after-save-hook #'slender-doc--after-save nil t)
  (slender-doc--initial-limit)
  (slender-rpc-notify
   slender--conn "textDocument/didOpen"
   (list :textDocument
         (list :uri slender--uri :languageId "lean4" :version slender--version
               :text (save-restriction
                       (widen)
                       (buffer-substring-no-properties
                        (point-min) (or slender-doc--limit (point-max))))))))

(defun slender-doc-close ()
  "Withdraw this buffer from its connection."
  (remove-hook 'before-change-functions #'slender-doc--before-change t)
  (remove-hook 'after-change-functions #'slender-doc--after-change t)
  (remove-hook 'after-save-hook #'slender-doc--after-save t)
  (when slender--conn
    (slender-rpc-notify slender--conn "textDocument/didClose"
                        (list :textDocument (slender-doc-identifier)))))

(provide 'slender-doc)
;;; slender-doc.el ends here
