;; -*- no-byte-compile: t; -*-
;; Copyright (c) 2014-2026 Henrik Lissner, 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT
;;; lang/lean/packages.el

(when (modulep! +v3)
  (package! lean-mode :pin "99d6a34dc5b12f6e996e9217fa9f6fe4a6af037a"))

(if (modulep! +slender)
    ;; The module and the client are one repository, so they cannot drift apart. In
    ;; Doom proper this recipe becomes a :host and a :pin, like the ones below.
    (package! slender
      :recipe (:local-repo "../../.."
               :files ("lisp/*.el" "lisp/abbreviations.json")))
  (package! nael :pin "c1d349746731bbff6bf1887c51eb7a1f3bea5c4c")
  (when (and (modulep! +lsp)
             (modulep! :tools lsp -eglot))
    (package! nael-lsp
      ;; HACK: Upstream autoloads a `keymap-set' call on `nael-mode-map' but it's
      ;;   unlikely `nael' will be loaded at that point.
      ;; REVIEW: Address this upstream!
      :recipe (:build (:not autoloads))
      :pin "c1d349746731bbff6bf1887c51eb7a1f3bea5c4c")))
