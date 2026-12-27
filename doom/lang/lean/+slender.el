;;; lang/lean/+slender.el -*- lexical-binding: t; -*-
;; Copyright (c) 2014-2026 Henrik Lissner, 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

(defvar +lean-slender-program nil
  "The `slender' binary.  Nil finds it by `+lean-slender-find-program'.")

(defun +lean-slender-find-program ()
  "Return the `slender' binary: on the PATH, or built in the repository of this module."
  (or +lean-slender-program
      (executable-find "slender")
      (cl-loop with root = (expand-file-name "../../.." (dir!))
               for rel in '("result/bin/slender" ".lake/build/bin/slender")
               for file = (expand-file-name rel root)
               if (file-executable-p file) return file)
      "slender"))

(use-package! slender
  :defer t
  :mode ("\\.lean\\'" . slender-mode)
  :init
  ;; Nothing here loads the package: Lean costs nothing until a Lean file opens.
  (setq slender-start-server (modulep! +lsp)
        slender-program (+lean-slender-find-program)
        slender-diagnostics-ui (if (modulep! :checkers syntax -flymake) 'flycheck 'flymake))

  (after! org-src
    (add-to-list 'org-src-lang-modes '("lean" . slender)))
  (after! markdown-mode
    (add-to-list 'markdown-code-lang-modes '("lean" . slender-mode)))
  (after! ob
    (require 'ob-slender))

  (after! projectile
    (dolist (file '("lakefile.lean" "lakefile.toml" "lean-toolchain"))
      (add-to-list 'projectile-project-root-files file)))
  (after! project
    (dolist (file '("lakefile.lean" "lakefile.toml" "lean-toolchain"))
      (add-to-list 'project-vc-extra-root-markers file)))

  ;; Some versions of Doom define this list late, or not at all without :tools lookup.
  (defun +lean--add-lookup-providers-h ()
    (when (boundp '+lookup-provider-url-alist)
      (add-to-list '+lookup-provider-url-alist '("Loogle" "https://loogle.lean-lang.org/?q=%s"))
      (add-to-list '+lookup-provider-url-alist
                   '("Lean docs" "https://leanprover-community.github.io/mathlib4_docs/find/?pattern=%s"))))
  (+lean--add-lookup-providers-h)
  (add-hook 'doom-after-init-hook #'+lean--add-lookup-providers-h)

  (set-file-template! "\\.lean\\'" :trigger #'+lean/insert-header :mode 'slender-mode)

  ;; All other Emacs Lean modes are the same language: keep them off these files.
  (setq auto-mode-alist (cons '("\\.lean\\'" . slender-mode)
                              (rassq-delete-all 'nael-mode auto-mode-alist)))

  ;; The templates of `slender-snippet', so that each also expands from its key.
  (after! yasnippet
    (require 'slender-snippet)
    (yas-define-snippets 'slender-mode (slender-snippet-yas-definitions)))

  :config
  (require 'slender-consult)

  (set-popup-rule! "^\\*slender-goal" :side 'right :size 0.42 :select nil :quit nil :ttl nil)
  (set-popup-rule! "^\\*slender-\\(timing\\|calls\\|tree\\|audit\\|preview\\|log\\|trust\\|graph\\|doctor\\|explain\\)\\*"
    :side 'bottom :size 0.3 :select t :quit t)
  (set-popup-rule! "^\\*eldoc" :side 'bottom :size 0.25 :select nil :quit t)
  (set-popup-rule! "^\\*slender-repl " :side 'bottom :size 0.3 :select t :quit nil :ttl nil)

  (set-lookup-handlers! 'slender-mode
    :definition #'+lean/definition
    :references #'+lean/references
    :documentation #'+lean/documentation
    :type-definition #'slender-goto-type-definition)

  (set-eval-handler! 'slender-mode #'+lean/eval-region)
  (set-repl-handler! 'slender-mode #'slender-repl)
  (set-electric! 'slender-mode :chars '(?| ?\n) :words '("where" "by" "then" "else"))
  (set-flyspell-predicate! 'slender-mode #'slender--spell-word-p)
  (set-evil-initial-state! '(slender-panel-mode slender-timing-mode slender-audit-mode slender-spec-mode) 'normal)

  (when (modulep! :editor rotate-text)
    (set-rotate-patterns! 'slender-mode
      :symbols '(("theorem" "lemma" "example") ("true" "false") ("have" "show" "suffices"))))

  (sp-with-modes 'slender-mode
    (sp-local-pair "/-" "-/")
    (sp-local-pair "`" "`")
    (sp-local-pair "{" "}")
    (sp-local-pair "«" "»")
    (sp-local-pair "⟨" "⟩")
    (sp-local-pair "⟪" "⟫")
    (sp-local-pair "'" nil :actions nil))

  (after! nerd-icons
    (add-to-list 'nerd-icons-mode-icon-alist
                 '(slender-mode nerd-icons-mdicon "nf-md-sigma" :face nerd-icons-blue))
    (add-to-list 'nerd-icons-extension-icon-alist
                 '("lean" nerd-icons-mdicon "nf-md-sigma" :face nerd-icons-blue)))

  (after! orderless
    (add-to-list 'completion-category-overrides
                 '(lean-symbol (styles orderless))))

  (after! evil
    ;; Replay keys go over normal state, as the buffer is read-only then anyway.
    (after! slender-trace
      (evil-make-overriding-map slender-trace-mode-map 'normal)
      (add-hook 'slender-trace-mode-hook #'evil-normalize-keymaps))
    (evil-define-text-object +lean:inner-declaration (count &optional _beg _end _type)
      "The body of the declaration at point."
      (+lean--declaration-bounds t))
    (evil-define-text-object +lean:outer-declaration (count &optional _beg _end _type)
      "The declaration at point, with its docstring and attributes."
      (+lean--declaration-bounds nil)))

  (map! :map slender-mode-map
        ;; Doom's own keys for this mean the same thing here.
        [remap eglot-code-actions] #'slender-code-action
        [remap eglot-rename]       #'slender-rename
        [remap lsp-execute-code-action] #'slender-code-action
        [remap lsp-rename]         #'slender-rename
        [remap +lookup/file]       #'slender-preview
        :textobj "d" #'+lean:inner-declaration #'+lean:outer-declaration
        :n "RET" #'+lean/fix-or-return
        :n "za" #'slender-fold-toggle
        :n "zc" #'slender-fold-toggle
        :n "zo" #'slender-fold-toggle
        :n "]g" #'slender-step-forward
        :n "[g" #'slender-step-backward
        :n "]o" #'slender-next-hole
        :n "[o" #'slender-previous-hole
        :localleader
        :desc "Menu"              "m" #'slender-menu
        :desc "Explain error"     "?" #'slender-explain
        :desc "Doctor"            "d" #'slender-doctor
        :desc "Manual"            "M" #'slender-info
        :desc "Learn Lean: koans" "L" #'slender-koans
        :desc "Goal panel"        "i" #'slender-panel-toggle
        :desc "Code action"       "a" #'slender-code-action
        :desc "Fix this line"     "f" #'slender-fix
        :desc "Next step"         "n" #'slender-next-step
        :desc "Evaluate"          "e" #'slender-eval
        :desc "Find theorem"      "/" #'+lean/search
        :desc "Lake build"        "b" #'slender-lake-build
        :desc "Project overview"  "O" #'slender-overview
        :desc "Rename"            "r" #'slender-rename
        :desc "Document preview"  "o" #'slender-preview
        :desc "How to type this"  "k" #'slender-input-show
        :desc "Expand macro"      "X" #'slender-macro-expand
        :desc "Describe constant" "K" #'slender-describe
        :desc "Peek at definition" "P" #'slender-peek
        :desc "Browse a namespace" "N" #'slender-browse
        :desc "Why in scope"      "y" #'slender-why-in-scope
        :desc "Raise term"        "^" #'slender-raise
        :desc "Run main or target" "x" #'slender-run
        :desc "Run again"         "R" #'slender-rerun
        :desc "Inspect a value"   "j" #'slender-inspect
        :desc "Template"          "&" #'slender-snippet
        (:prefix ("p" . "proof")
         :desc "Tree"             "t" #'slender-proof-tree
         :desc "Split on"         "s" #'slender-case-split
         :desc "Steps from lemma" "u" #'slender-lemma-steps
         :desc "Minimize"         "m" #'slender-minimize
         :desc "Lemma from goal"  "l" #'slender-extract-lemma
         :desc "Fix all"          "f" #'slender-fix-all
         :desc "Lens"             "v" #'slender-lens-mode
         :desc "Goals of the file" "g" #'slender-document-goals
         :desc "Holes of the file" "h" #'slender-holes
         :desc "Give for the hole" "i" #'slender-give
         :desc "Normal forms"     "n" #'slender-normalize
         :desc "Add a clause"     "c" #'slender-add-clause)
        (:prefix ("c" . "check")
         :desc "Audit axioms"     "a" #'slender-audit
         :desc "Trust diff"       "d" #'slender-trust-diff
         :desc "Graph"            "g" #'slender-graph
         :desc "Timing"           "t" #'slender-timing
         :desc "Call hierarchy"   "h" #'slender-call-hierarchy
         :desc "Logpoint"         "l" #'slender-logpoint-toggle
         :desc "Restart file"     "r" #'slender-restart-file
         :desc "Restart server"   "s" #'slender-restart-server
         :desc "Stop or resume"   "x" #'slender-abort
         :desc "Record a run"     "D" #'slender-trace
         :desc "Test statements"  "S" #'slender-spec-check
         :desc "Pin simp, grind"  "H" #'slender-harden
         :desc "Watch expression" "w" #'slender-watch-add
         :desc "Clear watches"    "W" #'slender-watch-clear
         :desc "Semantic diff"    "=" #'slender-semantic-diff
         :desc "Imports and their use" "i" #'slender-imports
         :desc "Tests of the file" "T" #'slender-tests
         :desc "Map of the file" "m" #'slender-map-mode
         :desc "Lint declarations" "L" #'slender-lint
         :desc "Replace by syntax" "q" #'slender-replace-structurally
         :desc "Search by syntax" "Q" #'slender-search-structurally
         :desc "Search project by syntax" "P" #'slender-search-project
         :desc "Replace in project by syntax" "R" #'slender-replace-project
         :desc "Time tactics"     "%" #'slender-profile))

  (map! :map slender-tests-mode-map
        :n "RET" #'slender-tests-goto
        :n "a"   #'slender-tests-accept
        :n "A"   #'slender-tests-accept-all
        :n "gr"  #'slender-tests-refresh
        :n "q"   #'quit-window)

  (map! :map slender-inspect-mode-map
        :n "RET" #'slender-inspect-into
        :n "TAB" #'slender-inspect-into
        :n "u"   #'slender-inspect-up
        :n "^"   #'slender-inspect-up
        :n "gr"  #'slender-inspect-refresh
        :n "q"   #'quit-window)

  (map! :map slender-overview-mode-map
        :n "RET" #'slender-overview-visit
        :n "c"   #'slender-overview-check
        :n "C"   #'slender-overview-check-all
        :n "b"   #'slender-overview-build
        :n "f"   #'slender-overview-filter
        :n "gr"  #'revert-buffer
        :n "q"   #'quit-window)

  (map! :map slender-imports-mode-map
        :n "RET" #'slender-imports-goto
        :n "d"   #'slender-imports-remove
        :n "gr"  #'slender-imports-refresh
        :n "q"   #'quit-window)

  (map! :map slender-holes-mode-map
        :n "RET" #'slender-holes-goto
        :n "gr"  #'slender-holes-refresh
        :n "q"   #'quit-window)

  (map! :map slender-describe-mode-map
        :n "TAB" #'forward-button
        :n "<backtab>" #'backward-button
        :n "s"   #'slender-describe-source
        :n "l"   #'slender-describe-back
        :n "q"   #'quit-window)

  (map! :map slender-panel-mode-map
        :n "RET" #'slender-panel-describe
        :n "gd"  #'slender-panel-goto
        :n "e"   #'slender-panel-explicit
        :n "p"   #'slender-panel-pin
        :n "gr"  #'slender-panel-refresh
        :n "i"   #'slender-panel-toggle-instances
        :n "t"   #'slender-panel-toggle-types
        :n "l"   #'slender-panel-toggle-values
        :n "q"   #'quit-window))
