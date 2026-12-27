;;; slender-refute.el --- false statements, marked by themselves  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Isabelle runs quickcheck on every goal by itself.  Here the server is asked, once checking
;; has ended and Emacs rests, for theorems without a finished proof that small values make
;; false.  Each answer has been checked by the kernel.  It is shown behind the first line of
;; the statement, and goes away as soon as the theorem is edited.

;;; Code:

(require 'cl-lib)
(require 'slender-doc)
(require 'slender-diag)
(require 'slender-panel)

(defcustom slender-refute t
  "Whether to mark theorems that have a counterexample.
Only theorems whose proof is missing or has an error are looked at."
  :type 'boolean :group 'slender)

(defcustom slender-refute-delay 0.8
  "Seconds of rest before counterexamples are looked for."
  :type 'number :group 'slender)

(defface slender-refuted '((t :inherit error :slant italic))
  "A counterexample behind a statement." :group 'slender-faces)

(defvar-local slender-refute--overlays nil "Overlays of the counterexamples shown.")
(defvar-local slender-refute--done nil "Tick of the text last asked about.")
(defvar-local slender-refute--timer nil "Timer of the next question.")

(defun slender-refute--clear ()
  "Remove every counterexample."
  (mapc #'delete-overlay slender-refute--overlays)
  (setq slender-refute--overlays nil))

(defun slender-refute--edited (overlay after &rest _)
  "Before a change, AFTER nil, remove OVERLAY and the text that goes with it."
  (unless after
    (let ((text (overlay-get overlay 'slender-refute-text)))
      (setq slender-refute--overlays (delq overlay (delq text slender-refute--overlays)))
      (when text (delete-overlay text))
      (delete-overlay overlay))))

(defun slender-refute--show (findings)
  "Show FINDINGS in the current buffer, instead of those before."
  (slender-refute--clear)
  (mapc
   (lambda (f)
     (save-excursion
       (goto-char (slender-doc-pos (plist-get f :position)))
       (let* ((eol (line-end-position))
              (text (make-overlay eol eol))
              (whole (make-overlay (or (slender-doc--command-start (point)) (line-beginning-position))
                                   (or (slender-doc--boundary (point)) (point-max)) nil nil t)))
         (overlay-put text 'after-string
                      (propertize (if (equal (plist-get f :values) "") "  ✗ false"
                                    (format "  ✗ false for %s" (plist-get f :values)))
                                  'face 'slender-refuted 'cursor t))
         (overlay-put whole 'slender-refute-text text)
         (overlay-put whole 'modification-hooks '(slender-refute--edited))
         (overlay-put whole 'insert-in-front-hooks '(slender-refute--edited))
         (setq slender-refute--overlays (cons text (cons whole slender-refute--overlays))))))
   findings))

(defun slender-refute--open-p ()
  "Return non-nil when some proof here is missing or broken."
  (cl-some #'slender-diag--refutes-p slender-diag--items))

(defun slender-refute--ask (buffer)
  "Ask the server about BUFFER, unless it has changed or is being checked."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq slender-refute--timer nil)
      (let ((tick (buffer-chars-modified-tick)))
        (when (and slender-refute slender--attached (slender-server-p)
                   (null slender-progress) (not (eql tick slender-refute--done)))
          (if (not (slender-refute--open-p))
              (progn (slender-refute--clear) (setq slender-refute--done tick))
            (let ((pos (slender-doc-position (point-max))))
              (slender-rpc-call
               "Slender.refute" (list :position pos) pos
               (lambda (findings)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (eql tick (buffer-chars-modified-tick))
                       (setq slender-refute--done tick)
                       (slender-refute--show findings)))))
               ;; The text went on, or the server did: the next end of checking asks again.
               #'ignore))))))))

(defun slender-refute--schedule ()
  "Ask for counterexamples when Emacs next rests."
  ;; What this file imports may have changed, with its own text the same.
  (when slender-progress (setq slender-refute--done nil))
  (when (and slender-refute (not slender-refute--timer))
    (setq slender-refute--timer
          (run-with-idle-timer slender-refute-delay nil #'slender-refute--ask (current-buffer)))))

(add-hook 'slender-diag-update-hook #'slender-refute--schedule)
(add-hook 'slender-progress-update-hook #'slender-refute--schedule)

(provide 'slender-refute)
;;; slender-refute.el ends here
