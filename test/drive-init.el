;;; drive-init.el --- plain Emacs setup for real-frame verification  -*- lexical-binding: t; -*-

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
(require 'slender)
(require 'server)
(setq server-name "drive")
(server-start)
