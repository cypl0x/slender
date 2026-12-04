;;; init.el --- a plain Doom for testing slender's module  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

;; The module under test, from this repository.
(add-to-list 'doom-module-load-path (expand-file-name "../../doom" doom-user-dir))

(doom! :completion
       (vertico +icons)
       (corfu +orderless)

       :ui
       doom
       modeline
       hl-todo
       (popup +defaults)
       workspaces

       :editor
       (evil +everywhere)
       file-templates
       fold
       snippets

       :emacs
       dired
       undo

       :checkers
       syntax

       :tools
       (eval +overlay)
       lookup
       lsp
       magit

       :lang
       emacs-lisp
       org
       (lean +slender +lsp)

       :config
       (default +bindings +smartparens))
