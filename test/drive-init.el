;;; drive-init.el --- plain Emacs setup for real-frame verification  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

(let ((root (file-name-directory (directory-file-name
                                  (file-name-directory load-file-name)))))
  (add-to-list 'load-path (expand-file-name "lisp" root))
  (if (getenv "SLENDER_FIND_SERVER")
      (setq slender-program (expand-file-name "result/bin/slender" root))
    (setq slender-server-command
          (if (getenv "SLENDER_STOCK")
              (list "lean" "--server")
            (list (expand-file-name ".lake/build/bin/slender" root) "serve")))))
;; A machine with no server, and a release that has one: its program only starts this checkout's.
(when (getenv "SLENDER_OFFER")
  (require 'slender)
  (let* ((real (car slender-server-command))
         (root (make-temp-file "slender-offer" t))
         (name (slender-download--name))
         (program (expand-file-name (concat name "/bin/slender") root))
         (archive (expand-file-name "it.tar.xz" root)))
    (setenv "XDG_DATA_HOME" (expand-file-name "data" root))
    (make-directory (file-name-directory program) t)
    (with-temp-file program (insert "#!/bin/sh\nexec " real " \"$@\"\n"))
    (set-file-modes program #o755)
    (call-process "tar" nil nil nil "-cJf" archive "-C" root name)
    (setq slender-server-command nil slender-program "no-such-slender")
    ;; The Lean of the development shell is not the official one.
    (advice-add 'slender--lean-commit :override (lambda (_) (cdr slender-release-lean)))
    (advice-add 'slender-download--fetch :override
                (lambda (url then)
                  (let ((bytes (with-temp-buffer
                                 (set-buffer-multibyte nil)
                                 (insert-file-contents-literally archive)
                                 (buffer-string))))
                    (funcall then (if (string-suffix-p ".sha256" url)
                                      (secure-hash 'sha256 bytes)
                                    bytes)))))))
(setq slender-koans-directory (make-temp-file "slender-koans" t))
(setq inhibit-startup-screen t debug-on-error nil)
(tool-bar-mode -1)
(menu-bar-mode -1)
(load-theme 'modus-vivendi t)
(set-face-attribute 'default nil :height 130)
;; For the pictures of the documentation: the theme and font of a real setup, with nothing
;; that moves by itself, so that frames differ only by what the user did.
(when (getenv "SLENDER_SHOTS")
  (dolist (dir (directory-files-recursively (getenv "SLENDER_DOOM_THEMES") "\\`doom-themes\\.el\\'"))
    (add-to-list 'load-path (file-name-directory dir)))
  (add-to-list 'custom-theme-load-path
               (file-name-as-directory
                (expand-file-name "themes" (file-name-directory (locate-library "doom-themes")))))
  (add-to-list 'custom-theme-load-path
               (file-name-directory (locate-library "doom-themes")))
  (disable-theme 'modus-vivendi)
  (load-theme 'doom-vibrant t)
  (when (find-font (font-spec :family "Maple Mono NF"))
    (set-face-attribute 'default nil :family "Maple Mono NF" :height 120))
  (blink-cursor-mode -1)
  ;; Nothing of the machine it was made on belongs in a picture.
  (setq save-silently t)
  (setq-default cursor-in-non-selected-windows nil)
  (defun slender-film-caption (text)
    "Show TEXT above the first window."
    (with-current-buffer (window-buffer (frame-first-window))
      (setq header-line-format
            (and text (propertize (concat " " text " ")
                                  'face '(:weight bold :inherit highlight)))))
    (force-mode-line-update t)))
;; The speller of the `prose' scenario, from the devShell.
(when (executable-find "hunspell")
  (setq ispell-program-name "hunspell" ispell-dictionary "en_US"))
(require 'slender)
(require 'server)
(setq server-name "drive")
(server-start)
