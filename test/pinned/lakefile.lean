-- SPDX-License-Identifier: MIT
import Lake
open Lake DSL

-- A project pinned to another Lean than the slender binary, for the `pinned` scenario.
package pinned

@[default_target]
lean_exe pinned where
  root := `Main
