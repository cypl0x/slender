-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Unsaved edits flow through imports.

A worker asks `lake setup-file` where the artifacts of its imports are. The watchdog points
`LAKE` at this binary, which calls the real Lake and then substitutes any module that has an
olean under `.lake/slender-shadow`, built by the client from unsaved text. Without shadows
this is the identity.
-/
import Lean.Data.Json
import Lean.Setup

namespace Slender.Server.Shim
open Lean

def shadowRoot : System.FilePath := ".lake" / "slender-shadow"

/-- The olean a shadow would have for `module`, a dotted name. -/
def shadowOlean (module : String) : System.FilePath :=
  (shadowRoot / (module.replace "." "/")).addExtension "olean"

/-- Replaces the olean in one `ImportArtifacts` value. -/
private def replaceOlean (arts : Json) (path : String) : Json :=
  match arts with
  | .arr groups =>
    match (groups[0]? : Option Json) with
    | some (Json.arr files) =>
      if files.isEmpty then arts
      else .arr (groups.set! 0 (.arr (files.set! 0 (.str path))))
    | _ => arts
  | _ => arts

/-- Repoints shadowed modules in the JSON output of `lake setup-file`. -/
def patch (setup : Json) : IO Json := do
  let .ok (.obj arts) := setup.getObjVal? "importArts" | return setup
  let mut out := arts
  for (module, value) in arts.toArray do
    let shadow := shadowOlean module
    if ← shadow.pathExists then
      out := out.insert module (replaceOlean value shadow.toString)
  return setup.setObjVal! "importArts" (.obj out)

/-- Stands in for `lake setup-file`. -/
def run (args : List String) : IO UInt32 := do
  let real := (← IO.getEnv "SLENDER_REAL_LAKE").getD "lake"
  let input ← (← IO.getStdin).readToEnd
  -- A source file of the toolchain is no part of the project that jumped to it, and the
  -- options of that project would not compile it. It is standalone.
  let toolchain := (System.FilePath.mk real).parent.bind (·.parent) |>.map (· / "src" / "lean")
  if let some src := toolchain then
    if args.any (·.startsWith src.toString) then return 2
  -- No Lake means no project: exit code 2 is how Lake itself reports that, and the
  -- worker then treats the file as standalone.
  let spawned ← (IO.Process.spawn {
      cmd := real, args := args.toArray, stdin := .piped, stdout := .piped, stderr := .inherit }).toBaseIO
  let .ok child := spawned | return (2 : UInt32)
  let (stdin, child) ← child.takeStdin
  stdin.putStr input
  stdin.flush
  -- `stdin` is not used again, so it closes here and Lake sees the end of its input.
  let stdoutTask ← IO.asTask child.stdout.readToEnd
  let code ← child.wait
  let out ← IO.ofExcept stdoutTask.get
  if code == 0 then
    if let .ok j := Json.parse out then
      IO.print (← patch j).compress
      return code
  IO.print out
  return code

end Slender.Server.Shim
