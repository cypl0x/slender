;;; slender-flycheck.el --- Flycheck front end for slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Diagnostics are pushed by the server, whereas Flycheck pulls.  The checker therefore
;; answers from what has already arrived, and each publication asks Flycheck to look.
;; Everything built on Flycheck, like sideline and popups, then works unchanged.

;;; Code:

(require 'cl-lib)
(require 'flycheck nil t)
(require 'slender-doc)

(declare-function flycheck-error-new-at "flycheck")
(declare-function flycheck-define-generic-checker "flycheck")
(declare-function flycheck-buffer "flycheck")
(declare-function flycheck-mode "flycheck")
(declare-function flycheck-select-checker "flycheck")
(declare-function flycheck-overlay-errors-at "flycheck")
(declare-function flycheck-clear-displayed-errors "flycheck")
(defvar flycheck-checkers)
(defvar flycheck-check-syntax-automatically)

(defvar slender-diag--items)
(defvar slender-diag-update-hook)
(declare-function slender-diag--tagged "slender-diag")

(defun slender-flycheck--error (d checker)
  "Return the Flycheck error of raw diagnostic D for CHECKER."
  (let* ((range (plist-get d :range))
         (start (plist-get range :start))
         (end (plist-get range :end))
         ;; A parse error is a point, usually where the input ended. As a point it
         ;; would show only with the cursor exactly there, so it takes the whole line.
         (point-like (equal start end)))
    (flycheck-error-new-at
     (1+ (plist-get start :line)) (unless point-like (1+ (plist-get start :character)))
     (pcase (plist-get d :severity) (1 'error) (2 'warning) (_ 'info))
     (plist-get d :message)
     :checker checker
     :buffer (current-buffer)
     :end-line (unless point-like (1+ (plist-get end :line)))
     :end-column (unless point-like (1+ (plist-get end :character))))))

(defun slender-flycheck--start (checker callback)
  "Report stored diagnostics for CHECKER through CALLBACK."
  (funcall callback 'finished
           (cl-loop for d in slender-diag--items
                    unless (or (plist-get d :isSilent) (slender-diag--tagged d 2))
                    collect (slender-flycheck--error d checker))))

(with-eval-after-load 'flycheck
  (flycheck-define-generic-checker 'slender
    "Lean diagnostics as they come from the language server."
    :start #'slender-flycheck--start
    ;; No predicate: before the server is attached there is nothing to report, which is no
    ;; reason for Flycheck to say that no checker can run, as it did under Doom.
    :modes '(slender-mode))
  (add-to-list 'flycheck-checkers 'slender))

(defun slender-flycheck--refresh ()
  "Let Flycheck show what the server just published."
  (when (bound-and-true-p flycheck-mode)
    (flycheck-buffer)))

(defun slender-flycheck--clear-stale ()
  "Hide a shown error that the server no longer reports at point.
Flycheck hides what it shows only on the next command, so the popup of a
fixed error would stay until point moved."
  (unless (flycheck-overlay-errors-at (point))
    (flycheck-clear-displayed-errors)
    ;; Popups clear the echo area only; each hides on its own, before the next command.
    (dolist (hide '(flycheck-popup-tip-delete-popup flycheck-posframe-hide-posframe))
      (when (fboundp hide) (funcall hide)))))

(defun slender-flycheck-enable ()
  "Show diagnostics of this buffer through Flycheck."
  (setq-local flycheck-check-syntax-automatically nil)
  (flycheck-mode 1)
  (flycheck-select-checker 'slender)
  (add-hook 'slender-diag-update-hook #'slender-flycheck--refresh nil t)
  (add-hook 'flycheck-after-syntax-check-hook #'slender-flycheck--clear-stale nil t))

(provide 'slender-flycheck)
;;; slender-flycheck.el ends here
