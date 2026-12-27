-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Which slender this is, for `slender version`, and what it can be asked, for `slender help`.

Between two releases the number stays the same, so the package of the flake says which commit it
is of: `SLENDER_BUILD` holds the path of the binary and the commit. The path is there because
whatever slender starts inherits the variable, and another slender must not take it for its own.
-/
namespace Slender

/-- Held to the version of the Emacs package by `lake exe tasks check`. -/
def version : String := "0.2.1"

/-- The number, and where this build comes from as far as that is known. -/
def describeVersion : IO String := do
  let path := (← IO.appPath).toString
  let origin := match ((← IO.getEnv "SLENDER_BUILD").getD "").splitOn " " with
    | [of, commit] => if of == path then some s!"commit {commit}" else none
    | _ => none
  let origin := origin <|> if path.contains "/.lake/build/bin/" then some "built in a checkout" else none
  let shown := (origin.map (s!" ({·})")).getD ""
  return s!"slender {version}{shown}\nLean {Lean.versionString}\n{path}"

def usage : String := "\
The Lean 4 language server of slender-mode for Emacs.

usage: slender <command>

commands:
  serve               the language server, over stdin and stdout; Emacs starts it
  mcp                 an MCP server for AI agents, for the project in this directory
  audit FILE          what each declaration rests on: axioms and sorry
  lake ARGS           the Lake this slender belongs to
  lean ARGS           the Lean this slender belongs to
  keywords            the keywords and tactics of Lean, for highlighting
  lean-version        the version of its Lean
  lean-commit         the commit of its Lean
  version, --version  which slender this is
  help, --help        this text

M-x slender-doctor in Emacs says which slender runs there."

end Slender
