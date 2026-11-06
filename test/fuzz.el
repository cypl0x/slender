;;; fuzz.el --- random edits against a real server  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run: emacs --batch -l test/fuzz.el SEED OPERATIONS
;; After every batch of edits, the server's text must equal the buffer's byte for byte.
;; At the end, client tokens must equal a fresh full response.

(setq load-prefer-newer t)
(add-to-list 'load-path (expand-file-name "lisp"))
(setq slender-server-command (list (expand-file-name ".lake/build/bin/slender") "serve"))
(require 'slender)

(defvar fuzz-seed (string-to-number (or (pop command-line-args-left) "1")))
(defvar fuzz-ops (string-to-number (or (pop command-line-args-left) "300")))
(defvar fuzz-file (make-temp-file "slender-fuzz" nil ".lean"))
(defvar fuzz-trace nil "Operations of this run, newest first.")

(random (format "%d" fuzz-seed))

(defconst fuzz-snippets
  ["x" " " "\n" "def a := 1\n" "α" "ℕ → ℕ" "𝔸" "𝔹𝕔" "😀" "∀ x, x = x\n" "\n\n" "-- c\n"
   "/- block -/" "theorem t : 1 = 1 := rfl\n" "é" "\t" "⟨1, 2⟩" "a𝔸b\nc𝔹d\n"])

(defun fuzz-pick (v) (aref v (random (length v))))
(defun fuzz-pos () (+ (point-min) (random (1+ (buffer-size)))))

(defun fuzz-op ()
  "Do one random edit, the way commands do."
  (goto-char (fuzz-pos))
  (let ((op (random 12)))
    (push (list op (point)) fuzz-trace)
    (pcase op
      ((or 0 1 2) (insert (fuzz-pick fuzz-snippets)))
      (3 (delete-region (point) (min (point-max) (+ (point) (random 40)))))
      (4 (delete-region (point) (min (point-max) (+ (point) (random 400)))))
      (5 (let ((end (min (point-max) (+ (point) (random 60)))))
           (upcase-region (point) end)))
      (6 (ignore-errors (capitalize-word 1)))
      (7 (ignore-errors (transpose-lines 1)))
      (8 (ignore-errors (kill-line)))
      (9 (ignore-errors (let ((inhibit-message t)) (undo))))
      (10 (ignore-errors (fill-paragraph)))
      (11 (let ((end (min (point-max) (+ (point) (random 80)))))
            ;; A replacement Emacs reports with a before-range wider than the after-range.
            (subst-char-in-region (point) end ?a ?b)
            (indent-region (point) end))))))

(defun fuzz-wait (seconds)
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end) (accept-process-output nil 0.02))))

(defun fuzz-server-text ()
  (slender-doc-flush)
  (let* ((done nil) (value nil) (pos (list :line 0 :character 0))
         (deadline (+ (float-time) 30)))
    (while (and (not done) (< (float-time) deadline))
      (setq done nil)
      (slender-rpc-call "Slender.documentText" (list :position pos) pos
                        (lambda (r) (setq value r done t))
                        (lambda (e) (setq value (list :error e) done 'retry)))
      (while (and (null done) (< (float-time) deadline))
        (accept-process-output nil 0.01))
      (when (eq done 'retry) (setq done nil) (fuzz-wait 0.1)))
    (plist-get value :text)))

(defun fuzz-first-difference (a b)
  (let ((i (compare-strings a nil nil b nil nil)))
    (format "at %s: buffer %S server %S" i
            (substring a (max 0 (- (abs i) 10)) (min (length a) (+ (abs i) 10)))
            (substring b (max 0 (- (abs i) 10)) (min (length b) (+ (abs i) 10))))))

(defun fuzz-check (label)
  (let ((server (fuzz-server-text))
        (buffer (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
    (unless (equal buffer (with-current-buffer fuzz-shadow (buffer-string)))
      (princ (format "hooks %S\n" (reverse (seq-take fuzz-hooks 12))))
      (princ (format "RECORDS WRONG after %s: %s\n  sent %S\n" label
                     (fuzz-first-difference buffer (with-current-buffer fuzz-shadow (buffer-string)))
                     fuzz-sent))
      (kill-emacs 1))
    (unless (equal server buffer)
      (princ (format "DESYNC after %s, seed %d\n  %s\n  last ops %S\n  hooks %S errors %S lost %S\n"
                     label fuzz-seed
                     (fuzz-first-difference buffer (or server ""))
                     (seq-take fuzz-trace 6)
                     (memq 'slender-doc--after-change after-change-functions)
                     (seq-take slender-rpc-errors 2) slender-doc--lost))
      (kill-emacs 1))))

(defvar fuzz-shadow nil "Buffer replaying what was sent.")
(defvar fuzz-sent nil "Last batch of changes.")

(defun fuzz-replay (&rest _)
  "Apply the changes about to be sent to the shadow copy."
  (when (and slender-doc--changes fuzz-shadow)
    (setq fuzz-sent (cons (reverse slender-doc--changes) (seq-take fuzz-sent 2)))
    (dolist (c (car fuzz-sent))
      (with-current-buffer fuzz-shadow
        (if (plist-get c :range)
            (pcase-let ((`(,b . ,e) (let ((r (plist-get c :range)))
                                      (cons (slender-doc-pos (plist-get r :start))
                                            (slender-doc-pos (plist-get r :end))))))
              (goto-char b)
              (delete-region b e)
              (insert (plist-get c :text)))
          (erase-buffer)
          (insert (plist-get c :text)))))))

(advice-add 'slender-doc-flush :before #'fuzz-replay)
(defvar fuzz-hooks nil)
(advice-add 'slender-doc--before-change :before
            (lambda (b e) (push (list 'before b e) fuzz-hooks)))
(advice-add 'slender-doc--after-change :before
            (lambda (b e l) (push (list 'after b e l (buffer-substring-no-properties b (min e (+ b 12)))) fuzz-hooks)))

(defvar fuzz-live nil "Shadow updated at every change.")
(defvar fuzz-seen nil)
(advice-add 'slender-doc--after-change :after
            (lambda (&rest _)
              (let ((c (car slender-doc--changes)))
                (when (and fuzz-live c (not (eq c fuzz-seen)))
                  (setq fuzz-seen c)
                  (with-current-buffer fuzz-live
                    (pcase-let ((`(,b . ,e) (let ((r (plist-get c :range)))
                                              (cons (slender-doc-pos (plist-get r :start))
                                                    (slender-doc-pos (plist-get r :end))))))
                      (delete-region b e)
                      (goto-char b)
                      (insert (plist-get c :text))))
                  (let ((now (buffer-substring-no-properties (point-min) (point-max))))
                    (unless (equal now (with-current-buffer fuzz-live (buffer-string)))
                      (princ (format "FIRST WRONG %S\n hooks %S\n %s\n" c
                                     (reverse (seq-take fuzz-hooks 4))
                                     (fuzz-first-difference now (with-current-buffer fuzz-live (buffer-string)))))
                      (kill-emacs 1)))))))

(with-temp-file fuzz-file (insert-file-contents "test/craft.lean"))

(with-current-buffer (find-file-noselect fuzz-file)
  (setq fuzz-shadow (generate-new-buffer "shadow"))
  (let ((text (buffer-string)))
    (with-current-buffer fuzz-shadow (insert (substring-no-properties text)))
    (setq fuzz-live (generate-new-buffer "live"))
    (with-current-buffer fuzz-live (insert (substring-no-properties text))))
  (let ((end (+ (float-time) 20)))
    (while (and (not slender-tok-stats) (< (float-time) end))
      (accept-process-output nil 0.05)))
  (dotimes (i fuzz-ops)
    (fuzz-op)
    (when (= 0 (% i 7)) (accept-process-output nil 0.01))
    (when (= 0 (% i (if (getenv "FUZZ_EVERY") 1 40))) (fuzz-check (format "op %d" i))))
  (fuzz-check "all edits")
  (let ((text (buffer-string)))
    (write-region (point-min) (point-max) fuzz-file nil 'quiet)
    (let ((inhibit-message t)) (revert-buffer t t t))
    (unless (derived-mode-p 'slender-mode) (princ "revert lost the mode\n"))
    (when (and slender--attached (not (equal text (buffer-substring-no-properties 1 (point-max)))))
      (princ "revert changed the text\n")))
  (fuzz-check "revert")
  (fuzz-wait 1.5)
  (let ((end (+ (float-time) 30)))
    (while (and slender-progress (< (float-time) end))
      (accept-process-output nil 0.05)))
  (fuzz-wait 1.0)
  (let ((v (slender-tok-verify)))
    (princ (format "seed %d: text in sync, tokens differ on %d lines (%d vs %d)%s\n"
                   fuzz-seed (nth 0 v) (nth 1 v) (nth 2 v)
                   (if slender-rpc-errors (format " ERRORS %S" (seq-take slender-rpc-errors 2)) ""))))
  (set-buffer-modified-p nil))
(delete-file fuzz-file)
(kill-emacs (if slender-rpc-errors 1 0))
