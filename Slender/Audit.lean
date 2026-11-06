/-
`slender audit FILE`: what the declarations of a file rest on, from the command line.

The same answer as the audit in Emacs, without a server, so it can run on an old revision of a
file or in CI. One tab-separated line per declaration: name, kind, axioms.
-/
import Lean.Elab.Frontend
import Lean.Util.CollectAxioms
import Lean.Util.Path
import Lean.DeclarationRange

namespace Slender.Audit
open Lean Elab

private def kindOf : ConstantInfo → Option String
  | .thmInfo _ => some "theorem"
  | .defnInfo _ => some "def"
  | .opaqueInfo _ => some "opaque"
  | .axiomInfo _ => some "axiom"
  | .inductInfo _ => some "inductive"
  | _ => none

/-- Prints the audit of `file` and returns 0 unless it failed to parse its header. -/
unsafe def run (file : String) : IO UInt32 := do
  initSearchPath (← findSysroot)
  enableInitializersExecution
  let text ← IO.FS.readFile file
  let inputCtx := Parser.mkInputContext text file
  let (header, parserState, messages) ← Parser.parseHeader inputCtx
  let (env, messages) ← processHeader header {} messages inputCtx
  if messages.hasErrors then
    for m in messages.toList do IO.eprintln (← m.toString)
    return 1
  let commandState := Command.mkState env messages {}
  let state ← IO.processCommands inputCtx parserState commandState
  let env := state.commandState.env
  let ctx : Core.Context := { fileName := file, fileMap := inputCtx.fileMap }
  let rows ← (do
    let mut rows := #[]
    for (n, c) in env.constants.map₂.toList do
      if n.isInternalDetail || isPrivateName n || isAuxRecursor env n || isNoConfusion env n then
        continue
      let some kind := kindOf c | continue
      -- Compiler-generated names borrow the range of their parent.
      let some ranges ← findDeclarationRanges? n | continue
      let sel := ranges.selectionRange
      let written := String.Pos.Raw.extract text
        (inputCtx.fileMap.ofPosition sel.pos) (inputCtx.fileMap.ofPosition sel.endPos)
      unless n.toString.endsWith written do continue
      let axioms ← collectAxioms n
      rows := rows.push s!"{n}\t{kind}\t{",".intercalate (axioms.map toString).toList}"
    return rows : CoreM (Array String)).toIO' ctx { env }
  for r in rows.qsort (· < ·) do IO.println r
  return 0

end Slender.Audit
