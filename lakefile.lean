-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
import Lake
open Lake DSL

package slender where
  leanOptions := #[⟨`autoImplicit, false⟩]

lean_lib Slender

lean_exe tasks where
  root := `Tasks

@[default_target]
lean_exe slender where
  root := `Main
  supportInterpreter := true
