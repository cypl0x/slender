;;; lang/lean/doctor.el -*- lexical-binding: t; -*-
;; Copyright (c) 2014-2026 Henrik Lissner, 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

(assert! (or (not (and (modulep! +lsp) (not (modulep! +slender))))
             (modulep! :tools lsp))
         "This module requires (:tools lsp)")

(when (modulep! +v3)
  (unless (executable-find "lean")
    (error! "lean executable is missing. Most lean-* commands won't work")))

(if (not (modulep! +slender))
    (unless (executable-find "lake")
      (error! "lake executable is missing. Lean 4 support will be limited"))
  (unless (fboundp 'json-parse-buffer)
    (error! "This Emacs lacks the native JSON parser, which +slender needs"))
  (when (modulep! +lsp)
    (let ((program (+lean-slender-find-program)))
      (if (not (executable-find program))
          (progn
            (warn! "The slender binary is missing: rich tokens, verified fixes and proof tools are off")
            (explain! "Until then Lean's own server is used. slender offers to download the binary\n"
                      "when a Lean file opens, and `M-x slender-download' does it at any time.\n"
                      "`nix build .#slender' or `lake build' in the slender repository builds it.")
            (unless (or (executable-find "lake") (executable-find "lean"))
              (error! "Neither lake nor lean is available, so there is no language server at all")))
        (with-temp-buffer
          (if (= 0 (call-process program nil t nil "lean-version"))
              (let ((version (string-trim (buffer-string))))
                (when (executable-find "lean")
                  (let ((project (string-trim (shell-command-to-string "lean --short-version"))))
                    (unless (equal version project)
                      (warn! "slender is built for Lean %s, but `lean' here is %s" version project)
                      (explain! "For a project pinned to another version slender builds itself in the\n"
                                "background; until that is done the project's own server is used.")))))
            (warn! "%s does not answer `lean-version'" program))))))
  (unless (modulep! :completion vertico)
    (warn! "Without :completion vertico, theorem search has no live results"))
  (when (and (modulep! :checkers syntax)
             (not (modulep! :checkers syntax +flymake))
             (not (locate-library "flycheck")))
    (error! "flycheck is missing, but :checkers syntax selects it")))
