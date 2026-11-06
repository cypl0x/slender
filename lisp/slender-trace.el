;;; slender-trace.el --- record a run and step through it both ways  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Lean's interpreter cannot stop, so the debugger records.  The server names the statements
;; of the declaration at point and the variables each one sees, a private copy prints them, and
;; the run comes back as a list of steps.  Stepping backwards costs the same as forwards.

;;; Code:

(require 'cl-lib)
(require 'slender-panel)

(defface slender-trace-line '((t :inherit highlight :extend t))
  "The statement of the current step." :group 'slender-faces)
(defface slender-trace-value '((t :inherit font-lock-comment-face))
  "Values beside the current statement." :group 'slender-faces)
(defface slender-trace-changed '((t :inherit warning :weight bold))
  "Values that the previous step changed." :group 'slender-faces)

(defcustom slender-trace-seconds 10
  "How long a recording may run, counted from the request."
  :type 'natnum :group 'slender)

(defvar-local slender-trace--ending nil "What ended the recording, if it failed.")
(defvar-local slender-trace--steps nil "Vector of (LINE ALIST OUTPUT).")
(defvar-local slender-trace--index 0 "Current position in `slender-trace--steps'.")
(defvar-local slender-trace--overlays nil "Overlays of the current step.")
(defvar-local slender-trace--was-read-only nil "`buffer-read-only' before the replay.")

(defun slender-trace-parse (output)
  "Return the steps of a recorded OUTPUT, and what the program printed by itself.
A record is \\001LINE, then \\002NAME\\003VALUE for each variable, then \\004."
  (let ((steps nil) (start 0))
    (while (string-match "\001\\([0-9]+\\)\\([^\004]*\\)\004\n?" output start)
      (let ((line (string-to-number (match-string 1 output)))
            (body (match-string 2 output))
            (printed (substring output start (match-beginning 0)))
            (end (match-end 0)))
        (push (list line
                    (mapcar (lambda (pair)
                              (let ((cut (string-search "\003" pair)))
                                (cons (substring pair 0 cut) (substring pair (1+ cut)))))
                            (split-string body "\002" t))
                    printed)
              steps)
        (setq start end)))
    (cons (vconcat (nreverse steps)) (substring output start))))

(defun slender-trace--clear ()
  "Remove the overlays of the current step."
  (mapc #'delete-overlay slender-trace--overlays)
  (setq slender-trace--overlays nil))

(defun slender-trace--values (vars before)
  "Return VARS as text, marking those that differ from BEFORE."
  (mapconcat (lambda (v)
               (let ((old (assoc (car v) before)))
                 (propertize (format "%s = %s" (car v) (cdr v))
                             'face (if (and old (not (equal old v)))
                                       'slender-trace-changed
                                     'slender-trace-value))))
             vars (propertize ", " 'face 'slender-trace-value)))

(defun slender-trace--show ()
  "Display the current step."
  (slender-trace--clear)
  (let* ((steps slender-trace--steps)
         (step (aref steps slender-trace--index))
         (before (and (> slender-trace--index 0)
                      (cadr (aref steps (1- slender-trace--index)))))
         (printed (cl-loop for i from 0 to slender-trace--index
                           concat (nth 2 (aref steps i)))))
    (goto-char (point-min))
    (forward-line (car step))
    (back-to-indentation)
    (let ((line (make-overlay (pos-bol) (1+ (pos-eol))))
          (values (make-overlay (pos-eol) (pos-eol))))
      (overlay-put line 'face 'slender-trace-line)
      (overlay-put values 'after-string
                   (concat "   " (slender-trace--values (cadr step) before)))
      (setq slender-trace--overlays (list line values)))
    (setq header-line-format
          (format " step %d of %d   n next  p previous  l to this line  < first  > last  q quit%s%s"
                  (1+ slender-trace--index) (length steps)
                  (if (string-empty-p printed) ""
                    (format "   printed: %s"
                            (car (last (split-string printed "\n" t)))))
                  (if (and slender-trace--ending
                           (= slender-trace--index (1- (length steps))))
                      (format "   then: %s" slender-trace--ending)
                    "")))))

(defun slender-trace-go (index)
  "Show step INDEX, kept within the recording."
  (setq slender-trace--index
        (max 0 (min index (1- (length slender-trace--steps)))))
  (slender-trace--show))

(defun slender-trace-next (n)
  "Go N steps forward."
  (interactive "p")
  (slender-trace-go (+ slender-trace--index n)))

(defun slender-trace-previous (n)
  "Go N steps back."
  (interactive "p")
  (slender-trace-go (- slender-trace--index n)))

(defun slender-trace-first ()
  "Go to the first step."
  (interactive)
  (slender-trace-go 0))

(defun slender-trace-last ()
  "Go to the last step."
  (interactive)
  (slender-trace-go (1- (length slender-trace--steps))))

(defun slender-trace-to-line ()
  "Go to the next step on the line of point, and around to the first such step."
  (interactive)
  (let* ((line (1- (line-number-at-pos)))
         (n (length slender-trace--steps))
         (found (cl-loop for k from 1 to n
                         for i = (mod (+ slender-trace--index k) n)
                         when (= line (car (aref slender-trace--steps i))) return i)))
    (if found (slender-trace-go found)
      (message "The run never reached this line"))))

(defun slender-trace-quit ()
  "Leave the replay."
  (interactive)
  (slender-trace-mode -1))

(defvar-keymap slender-trace-mode-map
  :doc "Keys of a replay."
  "n" #'slender-trace-next
  "p" #'slender-trace-previous
  "<" #'slender-trace-first
  ">" #'slender-trace-last
  "l" #'slender-trace-to-line
  "q" #'slender-trace-quit)

(define-minor-mode slender-trace-mode
  "Step through a recorded run.  The buffer is read-only meanwhile."
  :lighter " Replay"
  (if slender-trace-mode
      (setq slender-trace--was-read-only buffer-read-only
            buffer-read-only t)
    (slender-trace--clear)
    (setq buffer-read-only slender-trace--was-read-only
          header-line-format nil)))

(defun slender-trace--replay (buffer result)
  "Start the replay of RESULT in BUFFER."
  (with-current-buffer buffer
    (pcase-let ((`(,steps . ,rest) (slender-trace-parse (plist-get result :output))))
      (let ((failed (memq (plist-get result :ok) '(:false nil))))
        (cond
         ((= 0 (length steps))
          (message "Nothing was recorded: %s" (string-trim rest)))
         (t
          (setq slender-trace--steps steps
                slender-trace--ending (and failed (string-trim rest)))
          (slender-trace-mode 1)
          (slender-trace-go 0)
          (message "Recorded %d steps, %s: %s" (length steps)
                   (if failed "then it failed" "result") (string-trim rest))))))))

(defun slender-trace (expression &optional whole)
  "Run EXPRESSION, record the declaration at point, and replay it.
With a prefix argument, WHOLE, record the declarations above it too, so
that the steps go into what it calls.  Works on the `do' blocks of code
that can do `IO'.  The buffer is not changed."
  (interactive (list (read-string "Run: ") current-prefix-arg))
  (slender-require-server)
  (slender-doc-flush)
  (let ((pos (slender-doc-position)) (buffer (current-buffer)))
    (slender-rpc-call
     "Slender.tracePoints"
     (list :position pos :whole (if whole t :false) :seconds slender-trace-seconds) pos
     (lambda (found)
       (if (= 0 (length (plist-get found :points)))
           (message "No `do' block here that can do IO")
         (with-current-buffer buffer
           (slender-rpc-call
            "Slender.eval"
            (list :position pos :text expression
                  :logpoints (plist-get found :points)
                  :recording (plist-get found :recording))
            pos
            (lambda (r) (slender-trace--replay buffer r))
            (lambda (e) (message "Recording failed: %s" (plist-get e :message)))))))
     (lambda (e) (message "Recording failed: %s" (plist-get e :message))))))

(provide 'slender-trace)
;;; slender-trace.el ends here
