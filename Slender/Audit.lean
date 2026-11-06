-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
`slender audit FILE`: what the declarations of a file rest on, from the command line.

The same answer as the audit in Emacs, without a server, so it can run on an old revision of a
file or in CI. One tab-separated line per declaration: name, kind, axioms, then what a semantic
diff compares: hashes of the statement and of the body, the declarations of this file it mentions,
and the statement as text.
-/
import Lean.Elab.Frontend
import Lean.Util.CollectAxioms
import Lean.Util.Path
import Lean.DeclarationRange
import Lean.PrettyPrinter
import Lean.Util.FoldConsts

namespace Slender.Audit
open Lean Elab

private def kindOf : ConstantInfo → Option String
  | .thmInfo _ => some "theorem"
  | .defnInfo _ => some "def"
  | .opaqueInfo _ => some "opaque"
  | .axiomInfo _ => some "axiom"
  | .inductInfo _ => some "inductive"
  | _ => none

/-- What a declaration claims, and what fulfils it. A type's constructors are part of its claim. -/
private def statementAndBody (env : Environment) (c : ConstantInfo) : Array Expr × Array Expr :=
  match c with
  | .inductInfo i =>
    (#[c.type] ++ (i.ctors.toArray.filterMap fun n => (env.find? n).map (·.type)), #[])
  | .thmInfo i => (#[c.type], #[i.value])
  | .defnInfo i => (#[c.type], #[i.value])
  | .opaqueInfo i => (#[c.type], #[i.value])
  | _ => (#[c.type], #[])

/--
What elaboration put into auxiliary declarations of `name`. The value of a recursive definition
is just a call of `name._f`, and its body is there, so a comparison has to follow these.
-/
private def auxiliaries (env : Environment) (name : Name) (es : Array Expr) : Array Expr := Id.run do
  let mut out := #[]
  let mut seen : NameSet := {}
  let mut todo := (es.foldl (fun acc e => acc ++ e.getUsedConstants) #[]).toList
  for _ in [:10000] do
    match todo with
    | [] => break
    | u :: rest =>
      todo := rest
      if u == name || seen.contains u || !name.isPrefixOf u then continue
      seen := seen.insert u
      let some c := env.find? u | continue
      let parts := #[c.type] ++ (c.value?.map (#[·])).getD #[]
      out := out ++ parts
      todo := (parts.foldl (fun acc e => acc ++ e.getUsedConstants) #[]).toList ++ todo
  return out

/-- Without what depends on where the term came from: annotations, and the place of a `sorry`. -/
private partial def normal (e : Expr) : Expr :=
  e.replace fun x =>
    if x.isSorry then some (mkConst ``sorryAx)
    else if let .mdata _ b := x then some (normal b)
    else none

private def hashOf (es : Array Expr) : UInt64 :=
  es.foldl (fun h e => mixHash h (hash (normal e))) 7

/-- One line, whatever the pretty printer did. -/
private def oneLine (s : String) : String :=
  " ".intercalate ((s.split Char.isWhitespace).toList.map (·.toString) |>.filter (!·.isEmpty))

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
      let (statement, body) := statementAndBody env c
      let body := body ++ auxiliaries env n body
      -- What this file declares: nothing else can change between two versions of it.
      let local_ := ((statement ++ body).foldl (fun acc e => acc ++ e.getUsedConstants) #[]).filter
        fun u => u != n && (env.constants.map₂.contains u)
      let uses := ",".intercalate (local_.map toString |>.toList.eraseDups)
      let shown := oneLine (toString (← (Meta.ppExpr c.type).run'))
      rows := rows.push <| "\t".intercalate [n.toString, kind,
        ",".intercalate (axioms.map toString).toList,
        toString (hashOf statement), toString (hashOf body), uses, shown]
    return rows : CoreM (Array String)).toIO' ctx { env }
  for r in rows.qsort (· < ·) do IO.println r
  return 0

end Slender.Audit
