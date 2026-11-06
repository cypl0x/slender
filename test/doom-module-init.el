;;; doom-module-init.el --- observation socket for the real Doom module  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Loaded after Doom's own init.  It adds nothing to the configuration under test.
(require 'server)
(setq server-name "drive")
(server-start)
