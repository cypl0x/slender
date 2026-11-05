;;; ob-slender.el --- Org Babel for Lean through slender  -*- lexical-binding: t; -*-

;;; Commentary:

;; Lean source blocks run as `lean --stdin'.  With `:project DIR' they run under `lake env'
;; there, so imports resolve.  `C-c '' opens a block in `slender-mode' with the full client.

;;; Code:

(require 'ob)

(defvar org-babel-default-header-args:lean '((:results . "output")))

(defun org-babel-execute:lean (body params)
  "Run the Lean BODY under PARAMS."
  (let* ((project (cdr (assq :project params)))
         (default-directory (if project (file-name-as-directory (expand-file-name project))
                              default-directory))
         (args (if project '("env" "lean" "--stdin") '("--stdin")))
         (program (if project "lake" "lean")))
    (with-temp-buffer
      (insert body)
      (let ((coding-system-for-read 'utf-8) (coding-system-for-write 'utf-8))
        (apply #'call-process-region (point-min) (point-max) program t t nil args))
      (string-trim (buffer-string)))))

(with-eval-after-load 'org-src
  (add-to-list 'org-src-lang-modes '("lean" . slender)))

(provide 'ob-slender)
;;; ob-slender.el ends here
