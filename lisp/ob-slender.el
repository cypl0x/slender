;;; ob-slender.el --- Org Babel for Lean through slender  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Lean source blocks run as `lean --stdin'.  With `:project DIR' they run under `lake env'
;; there, so imports resolve.  Blocks with the same `:session' see what the blocks before
;; them declared.  `C-c '' opens a block in `slender-mode' with the full client.

;;; Code:

(require 'ob)

(defvar slender-program)
(defvar org-babel-default-header-args:lean '((:results . "output")))

(declare-function org-element-map "org-element")
(declare-function org-element-parse-buffer "org-element")
(declare-function org-element-property "org-element")
(declare-function org-babel-get-src-block-info "ob-core")

(defconst ob-slender--marker "⟦slender-output⟧"
  "Printed between the blocks before this one and this one.")

(defun ob-slender--previous (session)
  "Return the text of the Lean blocks of SESSION above point."
  (let ((here (point)) (acc nil))
    (org-element-map (org-element-parse-buffer) 'src-block
      (lambda (block)
        (when (and (equal (org-element-property :language block) "lean")
                   (< (org-element-property :begin block) here)
                   (not (<= (org-element-property :begin block) here
                            (1- (org-element-property :end block))))
                   (string-search (concat ":session " session)
                                  (or (org-element-property :parameters block) "")))
          (push (org-element-property :value block) acc))))
    (string-join (nreverse acc) "\n")))

(defun org-babel-execute:lean (body params)
  "Run the Lean BODY under PARAMS."
  (let* ((project (cdr (assq :project params)))
         (session (let ((s (cdr (assq :session params))))
                    (and s (not (equal s "none")) s)))
         (previous (if session (ob-slender--previous session) ""))
         (shared (not (string-empty-p previous)))
         (body (if shared
                   (format "%s\n#eval IO.println %S\n%s" previous ob-slender--marker body)
                 body))
         (default-directory (if project (file-name-as-directory (expand-file-name project))
                              default-directory))
         ;; The binary knows its Lean; the PATH of an editor may not.
         (own (and (boundp 'slender-program) (executable-find slender-program)))
         (args (append (and own (list (if project "lake" "lean")))
                       (if project '("env" "lean" "--stdin") '("--stdin"))))
         (program (cond (own) (project "lake") (t "lean"))))
    (with-temp-buffer
      (insert body)
      (let ((coding-system-for-read 'utf-8) (coding-system-for-write 'utf-8))
        (apply #'call-process-region (point-min) (point-max) program t t nil args))
      ;; Only what this block printed belongs to it.
      (let ((output (buffer-string)))
        (string-trim
         (if (and shared (string-search ob-slender--marker output))
             (cadr (split-string output (regexp-quote ob-slender--marker)))
           output))))))

(with-eval-after-load 'org-src
  (add-to-list 'org-src-lang-modes '("lean" . slender)))

(provide 'ob-slender)
;;; ob-slender.el ends here
