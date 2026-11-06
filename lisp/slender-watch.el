;;; slender-watch.el --- expressions that follow the code  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A watch is an expression pinned to a place in the file.  Whenever checking finishes, it is
;; evaluated again in the environment of that place, so its value sits beside the code and
;; follows every edit, with a history of what it was.  Nothing is written to the file.

;;; Code:

(require 'cl-lib)
(require 'slender-panel)

(defvar slender-progress)

(defcustom slender-watch-history 8
  "How many values of a watch are kept."
  :type 'natnum :group 'slender)

(defcustom slender-watch-max-length 4000
  "Longest value of a watch that is kept, in characters."
  :type 'natnum :group 'slender)

(defface slender-watch-value '((t :inherit success))
  "The value of a watch." :group 'slender-faces)
(defface slender-watch-changed '((t :inherit warning :weight bold))
  "The value of a watch, when the last edit changed it." :group 'slender-faces)
(defface slender-watch-failed '((t :inherit error))
  "A watch that does not evaluate." :group 'slender-faces)

(cl-defstruct (slender-watch (:constructor slender-watch--make))
  expression marker values overlay running)

(defvar-local slender-watches nil "The watches of this buffer.")
(defvar-local slender-watch--seen nil "Document version the watches last ran for.")

(defun slender-watch-record (values value limit)
  "Return VALUES with VALUE in front, at most LIMIT long.
Each is (OK . TEXT).  A value equal to the latest one is no event, so it
leaves VALUES as they are.  A failure is what a half typed edit looks
like, so it lasts only until the next value: the history holds what the
code really computed."
  (let ((values (if (and values (not (caar values)) (not (equal (car values) value)))
                    (cdr values)
                  values)))
    (if (equal (car values) value)
        values
      (seq-take (cons value values) limit))))

(defun slender-watch--panel ()
  "Show all watches of this buffer in their panel."
  (let ((watches (reverse slender-watches)) (buffer (buffer-name)))
    (with-current-buffer (get-buffer-create "*slender-watch*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (format "Watches of %s, newest value first\n\n" buffer) 'face 'shadow))
        (dolist (w watches)
          (pcase-let ((`(,now . ,past) (slender-watch-values w)))
            (insert (propertize (slender-watch-expression w) 'face 'bold) "\n  "
                    (propertize (cdr now) 'face (if (car now)
                                                    'slender-watch-value
                                                  'slender-watch-failed))
                    "\n")
            (dolist (old past)
              (insert "  " (propertize (cdr old) 'face 'shadow) "\n"))
            (insert "\n"))))
      (special-mode)
      (goto-char (point-min)))))

(defun slender-watch--paint (w)
  "Show the current value of W beside its line."
  (pcase-let* ((`(,now . ,past) (slender-watch-values w))
               (face (cond ((not (car now)) 'slender-watch-failed)
                           (past 'slender-watch-changed)
                           (t 'slender-watch-value)))
               (text (car (split-string (cdr now) "\n" t))))
    (overlay-put (slender-watch-overlay w) 'after-string
                 (concat "  " (propertize (format "%s = %s" (slender-watch-expression w)
                                                  (truncate-string-to-width (or text "") 60 nil nil t))
                                          'face face)))))

(defun slender-watch--run (w)
  "Evaluate W, unless it is still running."
  (unless (slender-watch-running w)
    (setf (slender-watch-running w) t)
    (slender-doc-flush)
    (let ((buffer (current-buffer))
          (pos (save-excursion (goto-char (slender-watch-marker w))
                               (slender-doc-position))))
      (slender-rpc-call
       "Slender.eval"
       (list :position pos :text (slender-watch-expression w) :logpoints [])
       pos
       (lambda (r)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setf (slender-watch-running w) nil)
             (let ((ok (not (memq (plist-get r :ok) '(nil :false)))))
               (setf (slender-watch-values w)
                     (slender-watch-record (slender-watch-values w)
                                           (cons ok (truncate-string-to-width
                                                     (string-trim (plist-get r :output))
                                                     slender-watch-max-length nil nil t))
                                           slender-watch-history)))
             (slender-watch--paint w)
             (slender-watch--panel))))
       (lambda (_)
         (setf (slender-watch-running w) nil))))))

(defun slender-watch--checked ()
  "Run the watches once checking has finished a new version."
  (when (and slender-watches (null slender-progress)
             (not (eql slender-watch--seen slender--version)))
    (setq slender-watch--seen slender--version)
    (mapc #'slender-watch--run slender-watches)))

(defun slender-watch-add (expression)
  "Watch EXPRESSION here: its value follows every edit."
  (interactive (list (read-string "Watch: " (thing-at-point 'symbol t))))
  (slender-require-server)
  (slender-doc-flush)
  (let* ((marker (copy-marker (pos-eol)))
         (w (slender-watch--make :expression expression :marker marker
                                 :overlay (make-overlay (pos-eol) (pos-eol)))))
    (push w slender-watches)
    ;; A quick check reports no progress at all, but it always ends in diagnostics.
    (add-hook 'slender-progress-update-hook #'slender-watch--checked nil t)
    (add-hook 'slender-diag-update-hook #'slender-watch--checked nil t)
    (slender-watch--run w)
    (display-buffer (get-buffer-create "*slender-watch*"))))

(defun slender-watch-clear ()
  "Remove all watches of this buffer."
  (interactive)
  (dolist (w slender-watches)
    (delete-overlay (slender-watch-overlay w))
    (set-marker (slender-watch-marker w) nil))
  (setq slender-watches nil)
  (remove-hook 'slender-progress-update-hook #'slender-watch--checked t)
  (remove-hook 'slender-diag-update-hook #'slender-watch--checked t)
  (slender-watch--panel))

(provide 'slender-watch)
;;; slender-watch.el ends here
