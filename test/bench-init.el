;;; bench-init.el --- one client under measurement in a real frame  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;; BENCH_CLIENT selects the client.  Measurements are taken inside this Emacs with
;; timers and command hooks.  Input comes from real key events.

(require 'cl-lib)
(require 'seq)

(defvar bench-root (file-name-directory (directory-file-name
                                         (file-name-directory load-file-name))))
(defvar bench-client (getenv "BENCH_CLIENT"))
(defvar bench-t0 (float-time))
(defvar bench-first-semantic nil)
(defvar bench-last-change nil)
(defvar bench-last-count 0)
(defvar bench-gaps nil "UI stalls over 16 ms as (TIME . MS).")
(defvar bench-last-tick (float-time))
(defvar bench-command-ms nil)
(defvar bench-command-start nil)

(setq inhibit-startup-screen t)
(tool-bar-mode -1)
(menu-bar-mode -1)
(load-theme 'modus-vivendi t)
(set-face-attribute 'default nil :height 130)

(defun bench-straight (&rest pkgs)
  (dolist (p pkgs)
    (add-to-list 'load-path
                 (expand-file-name (concat "~/.config/emacs/.local/straight/build-32.0.50/" p)))))

(define-derived-mode bench-lean-mode prog-mode "BenchLean"
  "Bare major mode for the Eglot baseline.")

(pcase bench-client
  ((or "slender" "slender-stock")
   (add-to-list 'load-path (expand-file-name "lisp" bench-root))
   (setq slender-server-command
         (if (equal bench-client "slender")
             (list (expand-file-name ".lake/build/bin/slender" bench-root) "serve")
           ;; The stock server the way a Lake project starts it.
           (if (locate-dominating-file default-directory "lakefile.lean")
               (list "lake" "serve")
             (list "lean" "--server"))))
   (require 'slender)
   (setq slender-check-visible (getenv "SLENDER_VISIBLE"))
   ;; Controlled experiments: BENCH_OFF names features to switch off.
   (let ((off (split-string (or (getenv "BENCH_OFF") "") ",")))
     (when (member "marks" off) (advice-add 'slender-diag--add-marks :override #'ignore))
     (when (member "dim" off)
       (custom-set-faces '(slender-checking ((t nil))))
       (advice-add 'slender-progress--show :override
                   (lambda (bounds _ov) (setq slender-progress (and bounds (list bounds))))))
     (when (member "flymake" off) (advice-add 'slender-diag-enable :override #'ignore))
     (when (member "highlight" off) (advice-add 'slender--highlight-now :override #'ignore))
     (when (member "eldoc" off) (advice-add 'slender--eldoc-hover :override #'ignore))
     (when (member "tokens" off) (advice-add 'slender-tok-request :override #'ignore))))
  ("eglot"
   (require 'eglot)
   (add-to-list 'auto-mode-alist '("\\.lean\\'" . bench-lean-mode))
   ;; As an Eglot user would set it up: `lake serve' in a Lake project, `lean --server' elsewhere.
   (add-to-list 'eglot-server-programs
                (cons 'bench-lean-mode
                      (lambda (&rest _)
                        (if (locate-dominating-file default-directory "lakefile.lean")
                            '("lake" "serve")
                          '("lean" "--server")))))
   (add-hook 'bench-lean-mode-hook #'eglot-ensure))
  ("lean4-mode"
   (bench-straight "dash" "f" "s" "ht" "spinner" "lv" "markdown-mode" "lsp-mode" "compat"
                   "magit-section" "cond-let" "llama" "seq" "transient")
   (add-to-list 'load-path (expand-file-name ".refs/lean4-mode" bench-root))
   (setq lsp-semantic-tokens-enable t lsp-enable-file-watchers nil lsp-keep-workspace-alive nil)
   (require 'lean4-mode)
   (add-to-list 'auto-mode-alist '("\\.lean\\'" . lean4-mode))))

(defun bench--faces-at (pos)
  (let ((f (get-char-property pos 'face)))
    (if (listp f) f (list f))))

(defun bench--semantic-face-p (face)
  "Return non-nil when FACE comes from a semantic token, not from regex font-lock."
  (and (symbolp face) face
       (let ((n (symbol-name face)))
         (or (and (string-prefix-p "slender-" n) (not (string-prefix-p "slender-keyword" n)))
             (string-prefix-p "eglot-semantic" n)
             (string-prefix-p "lsp-face-semhl" n)))))

(defun bench--viewport ()
  "Return semantic char count and distinct semantic faces in the selected window."
  (let ((w (frame-first-window)) (count 0) (faces nil))
    (with-current-buffer (window-buffer w)
      (let ((p (window-start w)) (end (window-end w t)))
        (while (< p end)
          (let ((next (next-property-change p nil end)))
            (dolist (f (bench--faces-at p))
              (when (bench--semantic-face-p f)
                (setq count (+ count (- next p)))
                (cl-pushnew f faces)))
            (setq p next)))))
    (cons count faces)))

(defun bench--poll ()
  (let* ((v (ignore-errors (bench--viewport))) (count (or (car v) 0)))
    (when (and (> count 0) (not bench-first-semantic))
      (setq bench-first-semantic (- (float-time) bench-t0)))
    (when (/= count bench-last-count)
      (setq bench-last-count count bench-last-change (- (float-time) bench-t0)))))

(defun bench--tick ()
  (let* ((now (float-time)) (gap (* 1000 (- now bench-last-tick))))
    (when (> gap 16) (push (cons (- now bench-t0) gap) bench-gaps))
    (setq bench-last-tick now)))

(run-with-timer 0 0.1 #'bench--poll)
(run-with-timer 0 0.005 #'bench--tick)
(add-hook 'pre-command-hook (lambda () (setq bench-command-start (float-time))))
(add-hook 'post-command-hook
          (lambda ()
            (when bench-command-start
              (push (* 1000 (- (float-time) bench-command-start)) bench-command-ms))))

(defun bench--stats (ms)
  (let* ((s (sort (copy-sequence ms) #'<)) (n (length s)))
    (if (= n 0) "none"
      (format "n=%d p50=%.1f p95=%.1f max=%.1f"
              n (nth (/ n 2) s) (nth (/ (* n 95) 100) s) (car (last s))))))

(defun bench-report (label)
  "Return a measurement summary tagged LABEL and reset the stall counters."
  (let* ((v (bench--viewport))
         (r (format "%s %s: first=%.2fs lastchange=%.2fs semchars=%d faces=%d stalls=%s cmds=%s"
                    bench-client label (or bench-first-semantic -1) (or bench-last-change -1)
                    (car v) (length (cdr v))
                    (bench--stats (mapcar #'cdr bench-gaps))
                    (bench--stats bench-command-ms))))
    (setq bench-gaps nil bench-command-ms nil)
    r))

(require 'profiler)

(defun bench-profile-report ()
  "Stop the profiler and return its heaviest call paths as text."
  (let* ((profile (prog1 (profiler-cpu-profile) (profiler-stop)))
         (totals (make-hash-table :test #'equal))
         (sum 0))
    (maphash
     (lambda (bt count)
       (setq sum (+ sum count))
       (let ((seen nil))
         (cl-loop for f across bt
                  for name = (cond ((symbolp f) f)
                                   ((byte-code-function-p f) 'bytecode)
                                   (t 'lambda))
                  when (and name (not (memq name seen)))
                  do (push name seen)
                  (puthash name (+ count (gethash name totals 0)) totals))))
     ;; No samples leaves no log at all.
     (or (profiler-profile-log profile) (make-hash-table)))
    (let (rows)
      (maphash (lambda (k v) (push (cons k v) rows)) totals)
      (format "total=%d\n%s" sum
              (mapconcat (lambda (r) (format "%5d %3d%% %s" (cdr r) (/ (* 100 (cdr r)) (max 1 sum)) (car r)))
                         (seq-take (sort rows (lambda (a b) (> (cdr a) (cdr b)))) 30)
                         "\n")))))

(require 'server)
(setq server-name "drive")
(server-start)
