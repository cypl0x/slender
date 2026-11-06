;;; slender-spec.el --- does each theorem say what it should  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A proof shows that a statement holds, not that it is worth stating.  The server tests the
;; statements of this file and returns what it has proved about them: contradictory
;; hypotheses, hypotheses that are not needed, conclusions that could be stronger, theorems
;; the library already has.

;;; Code:

(require 'cl-lib)
(require 'slender-panel)

(defconst slender-spec--faces
  '(("vacuous" . error) ("echo" . error) ("unused" . warning) ("needless" . warning)
    ("stronger" . success) ("known" . success))
  "Face of each kind of finding, the worst first.")

(defvar-local slender-spec--source nil "Lean buffer this report is about.")

(defun slender-spec-visit ()
  "Go to the theorem of the finding on this line."
  (interactive)
  (when-let* ((line (get-text-property (point) 'slender-spec-line))
              (source slender-spec--source))
    (pop-to-buffer source)
    (goto-char (point-min))
    (forward-line line)))

(defvar-keymap slender-spec-mode-map
  :doc "Keys of the report."
  :parent special-mode-map
  "RET" #'slender-spec-visit)

(define-derived-mode slender-spec-mode special-mode "Slender-Spec"
  "What was shown about the statements of a file.")

(defun slender-spec--rank (finding)
  "Return the position of the kind of FINDING in the severity order."
  (or (cl-position (plist-get finding :kind) slender-spec--faces
                   :key #'car :test #'equal)
      99))

(defun slender-spec--show (findings source)
  "Report FINDINGS about buffer SOURCE."
  (with-current-buffer (get-buffer-create "*slender-spec*")
    (slender-spec-mode)
    (setq slender-spec--source source)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize (format "%d finding(s), each proved. RET goes to the theorem.\n\n"
                                  (length findings))
                          'face 'shadow))
      (dolist (f (cl-stable-sort (append findings nil) #'< :key #'slender-spec--rank))
        (let ((kind (plist-get f :kind)))
          (insert (propertize
                   (concat (propertize (format "%-9s" kind)
                                       'face (alist-get kind slender-spec--faces nil nil #'equal))
                           (format "%-14s %s\n" (plist-get f :theorem_) (plist-get f :message)))
                   'slender-spec-line (plist-get f :line)))))
      (goto-char (point-min)))
    (display-buffer (current-buffer))))

(defun slender-spec-check ()
  "Test the theorem statements of this file."
  (interactive)
  (slender-require-server)
  (slender-doc-flush)
  (let ((source (current-buffer)) (pos (slender-doc-position)))
    (message "Testing the statements of this file…")
    (slender-rpc-call
     "Slender.specCheck" (list :position pos) pos
     (lambda (r)
       (message "")
       (slender-spec--show r source))
     (lambda (e) (message "Statement check failed: %s" (plist-get e :message))))))

(provide 'slender-spec)
;;; slender-spec.el ends here
