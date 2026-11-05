;;; doom-init.el --- load slender on top of the user's real Doom config  -*- lexical-binding: t; -*-

(let ((root (file-name-directory (directory-file-name
                                  (file-name-directory load-file-name)))))
  (add-to-list 'load-path (expand-file-name "lisp" root))
  (setq slender-server-command
        (list (expand-file-name ".lake/build/bin/slender" root) "serve"))
  (require 'slender)
  (setq auto-mode-alist (cons '("\\.lean\\'" . slender-mode)
                              (cl-remove "\\.lean\\'" auto-mode-alist :key #'car :test #'equal)))
  (load (expand-file-name "integrations/doom/lean-slender/config.el" root)))
(require 'server)
(setq server-name "drive")
(server-start)
