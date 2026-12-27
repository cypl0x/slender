;;; slender-map.el --- the whole file at a glance  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Isabelle/jEdit marks the messages of the whole file beside the scroll bar.  Emacs has no
;; room there, and marks in the fringe hang on lines of text, so they would have to be moved
;; with every scroll.  `slender-map-mode' draws the file from left to right in the header line
;; instead: errors, warnings, sorries, what is not checked yet, and the part on screen.
;; A click goes there.
;;
;; Positions are looked up when diagnostics arrive.  Redisplay only sorts them into a string,
;; and only when something it shows has changed.

;;; Code:

(require 'cl-lib)
(require 'slender-doc)
(require 'slender-diag)

(defface slender-map '((t :inherit header-line :box nil :underline nil))
  "The strip of `slender-map-mode'." :group 'slender-faces)
(defface slender-map-visible '((t :inherit region)) "The part of the file on screen."
  :group 'slender-faces)

(defvar-local slender-map--marks nil "Problems as (POSITION . FACE), the worst last.")
(defvar-local slender-map--old-header nil "The header line before the mode.")

(defun slender-map--collect (&rest _)
  "Look up where the problems of this buffer are."
  (setq slender-map--marks
        (sort (cl-loop for d in slender-diag--items
                       for severity = (or (plist-get d :severity) 1)
                       when (<= severity 2)
                       collect (cons (slender-doc-pos (plist-get (plist-get d :range) :start))
                                     (cond ((= severity 1) 'error)
                                           ((string-search "sorry" (or (plist-get d :message) ""))
                                            'slender-sorry)
                                           (t 'warning))))
              (lambda (a b) (> (slender-map--rank (cdr a)) (slender-map--rank (cdr b))))))
  (force-mode-line-update))

(defun slender-map--rank (face)
  "Return how much FACE matters, the most for 0."
  (cl-position face '(error slender-sorry warning)))

(defun slender-map--runs (width size visible unchecked marks thick)
  "Return the strip as a list of (CELLS . FACE), WIDTH cells for SIZE characters.
VISIBLE and each of UNCHECKED are ranges (BEG . END), MARKS a list of
\(POSITION . FACE), of which later ones cover earlier ones, THICK cells wide."
  (let ((cells (make-vector width nil)) runs)
    (cl-flet* ((cell (pos) (min (1- width) (/ (* (max 0 (1- pos)) width) (max 1 size))))
               (paint (from to face) (cl-loop for i from from to (min to (1- width))
                                              do (aset cells i face))))
      (pcase-dolist (`(,beg . ,end) unchecked) (paint (cell beg) (cell end) 'slender-checking))
      (paint (cell (car visible)) (cell (cdr visible)) 'slender-map-visible)
      (pcase-dolist (`(,pos . ,face) marks)
        (let ((at (min (cell pos) (- width thick)))) (paint at (+ at thick -1) face))))
    (cl-loop for face across cells
             do (if (and runs (eq face (cdar runs))) (cl-incf (caar runs))
                  (push (cons 1 face) runs)))
    (nreverse runs)))

(defun slender-map--colour (face)
  "Return FACE as something to fill a cell with."
  (if (memq face '(nil slender-map-visible)) (list face 'slender-map)
    (list (list :background (or (face-foreground face nil t) "red")) 'slender-map)))

(defvar-keymap slender-map--keys
  "<header-line> <mouse-1>" #'slender-map-click)

(defun slender-map--string ()
  "Return the strip for the selected window, as the header line."
  (let* ((graphic (display-graphic-p))
         (width (max 1 (if graphic (window-body-width nil t) (window-body-width))))
         (key (list width (window-start) (window-end) (buffer-size) slender-progress slender-map--marks))
         (known (window-parameter nil 'slender-map)))
    (if (and known (equal (car known) key)) (cdr known)
      (let ((strip (mapconcat
                    (lambda (run)
                      (propertize " " 'face (slender-map--colour (cdr run))
                                  'display `(space :width ,(if graphic (list (car run)) (car run)))
                                  'keymap slender-map--keys
                                  'help-echo "mouse-1: go to this part of the file"))
                    (slender-map--runs width (buffer-size)
                                       (cons (window-start) (min (window-end) (point-max)))
                                       slender-progress slender-map--marks (if graphic 4 1)))))
        (set-window-parameter nil 'slender-map (cons key strip))
        strip))))

(defun slender-map-click (event)
  "Go to the part of the file that EVENT points at in the strip."
  (interactive "e")
  (let* ((start (event-start event)) (window (posn-window start)))
    (select-window window)
    (push-mark nil t)
    (goto-char (1+ (floor (* (buffer-size)
                             (/ (float (max 0 (car (posn-x-y start))))
                                (max 1 (window-body-width nil t)))))))
    ;; A mark is worth more than the middle of a line close to it.
    (when-let* ((near (cl-loop with reach = (/ (* 6 (buffer-size)) (max 1 (window-body-width nil t)))
                               for (pos . _) in slender-map--marks
                               when (<= (abs (- pos (point))) reach) minimize pos)))
      (goto-char near))
    (recenter)))

;;;###autoload
(define-minor-mode slender-map-mode
  "Show the whole file as a strip above it, with its problems.
Red is an error, the colour of `sorry' an unfinished proof, yellow a
warning; the part on screen and what is still being checked are filled.
A click goes there."
  :lighter nil
  (if slender-map-mode
      (progn
        (setq slender-map--old-header (list header-line-format)
              header-line-format '(:eval (slender-map--string)))
        (add-hook 'slender-diag-update-hook #'slender-map--collect nil t)
        (add-hook 'slender-progress-update-hook #'force-mode-line-update nil t)
        (slender-map--collect))
    (setq header-line-format (car slender-map--old-header))
    (remove-hook 'slender-diag-update-hook #'slender-map--collect t)
    (remove-hook 'slender-progress-update-hook #'force-mode-line-update t)))

(provide 'slender-map)
;;; slender-map.el ends here
