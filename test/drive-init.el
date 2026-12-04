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
