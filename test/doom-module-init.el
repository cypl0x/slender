;;; doom-module-init.el --- observation socket for the real Doom module  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;; Loaded after Doom's own init.  It adds nothing to the configuration under test.
(setq slender-koans-directory (make-temp-file "slender-koans" t))
(require 'server)
(setq server-name "drive")
(server-start)
