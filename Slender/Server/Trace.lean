/-
Where a run can be recorded.

Lean's interpreter has no hook for stopping, so the debugger records instead: a print goes
before each statement of a `do` block, in the private copy `Slender.eval` runs, and the client
replays the recording in both directions.

What each print shows comes from the elaborator, not from reading the source. A statement's
first term carries its local context, so the variables are exactly those in scope there, and
only those Lean can print.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Elab.InfoTree.Util
import Lean.Meta.SynthInstance
import Lean.Meta.AppBuilder

namespace Slender.Server.Trace
open Lean Elab Server RequestM

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Point where
  line : Nat
  indent : Nat
  /-- Names in scope with a way to print them. -/
  vars : Array String
  /-- The same number of Lean expressions that print them. -/
  shows : Array String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- The start of each statement that opens its line, the only place a line can go before. -/
def statementStarts (text : FileMap) (stx : Syntax) :
    Array (String.Pos.Raw × String.Pos.Raw × Lsp.Position) := Id.run do
  let mut out := #[]
  for s in stx.topDown do
    if s.getKind != `Lean.Parser.Term.doSeqItem then continue
    let (some a, some b) := (s.getPos?, s.getTailPos?) | continue
    let p := text.utf8PosToLspPos a
    let before := String.Pos.Raw.extract text.source (text.lspPosToUtf8Pos ⟨p.line, 0⟩) a
    if before.all (· == ' ') then out := out.push (a, b, p)
  return out

/-- How to print a value of `type`, if Lean knows one. -/
def showOf (name : String) (type : Expr) : MetaM (Option String) := do
  let usable (cls : Name) : MetaM Bool := do
    try
      return (← Meta.synthInstance? (← Meta.mkAppM cls #[type])).isSome
    catch _ => return false
  if ← usable ``Repr then return some s!"repr {name}"
  if ← usable ``ToString then return some s!"toString {name}"
  return none

/-- The variables a term sees, the latest binding of each name. -/
def variables (ci : ContextInfo) (ti : TermInfo) : IO (Array (String × String)) :=
  ci.runMetaM ti.lctx do
    let mut seen : NameSet := {}
    let mut out := #[]
    for decl in ti.lctx.decls.toList.reverse do
      let some decl := decl | continue
      if decl.isAuxDecl || decl.isImplementationDetail || decl.userName.hasMacroScopes then continue
      if seen.contains decl.userName then continue
      seen := seen.insert decl.userName
      let name := decl.userName.toString
      if let some show_ ← showOf name (← instantiateMVars decl.type) then
        out := out.push (name, show_)
    return out.reverse

def handle (p : Params) : RequestM (RequestTask (Array Point)) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let terms := snap.infoTree.foldInfo (init := #[]) fun ci info acc =>
      match info with
      | .ofTermInfo ti =>
        match ti.stx.getPos? with
        | some pos => acc.push (pos, ci, ti)
        | none => acc
      | _ => acc
    let mut out := #[]
    for (start, stop, at_) in statementStarts text snap.stx do
      let inside := terms.filter fun (pos, _, _) => start ≤ pos && pos < stop
      let some (_, ci, ti) := inside.foldl (init := none) (fun best t =>
        match best with
        | some b => if t.1 < b.1 then some t else some b
        | none => some t) | continue
      let vars ← variables ci ti
      out := out.push { line := at_.line, indent := at_.character,
                        vars := vars.map (·.1), shows := vars.map (·.2) }
    return out.qsort (·.line < ·.line)

builtin_initialize
  registerBuiltinRpcProcedure `Slender.tracePoints Params (Array Point) handle

end Slender.Server.Trace
