-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
What a document is made of: syntax for selection, tactics for the proof lens, and trust.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Util.CollectAxioms
import Lean.DeclarationRange
import Lean.PrettyPrinter
import Lean.Meta.Basic
import Slender.Server.Tree

namespace Slender.Server.Structure
open Lean Server RequestM Elab

/-! ## Selection ranges: LSP asks for them, Lean core has none -/

structure SelectionParams where
  textDocument : Lsp.TextDocumentIdentifier
  positions : Array Lsp.Position
  deriving FromJson, ToJson

instance : Lsp.FileSource SelectionParams where
  fileSource p := p.textDocument.uri

/-- Ranges of syntax around `pos`, outermost first. -/
partial def enclosing (stx : Syntax) (pos : String.Pos.Raw) (acc : Array Syntax.Range := #[]) :
    Array Syntax.Range :=
  let acc :=
    match stx.getRange? with
    | some r => if r.start <= pos && pos <= r.stop then
        if acc.back? == some r then acc else acc.push r
      else acc
    | none => acc
  stx.getArgs.foldl (fun acc a =>
    match a.getRange? with
    | some r => if r.start <= pos && pos <= r.stop then enclosing a pos acc else acc
    | none => acc) acc

private def toJsonChain (text : FileMap) (ranges : Array Syntax.Range) : Json :=
  ranges.foldl (init := Json.null) fun parent r =>
    let range := toJson (text.utf8RangeToLspRange r)
    if parent.isNull then Json.mkObj [("range", range)]
    else Json.mkObj [("range", range), ("parent", parent)]

def handleSelection (p : SelectionParams) : RequestM (RequestTask (Array Json)) := do
  let doc ← readDoc
  let text := doc.meta.text
  let some pos := p.positions[0]? | return .pure #[]
  withWaitFindSnapAtPos pos fun snap =>
    return p.positions.map fun q =>
      toJsonChain text (enclosing snap.stx (text.lspPosToUtf8Pos q))

/-! ## Proof lens: the goal after each tactic -/

structure LensParams where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure LensItem where
  line : Nat
  goals : Nat
  target : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

private def targetAfter (ci : ContextInfo) (ti : TacticInfo) : IO String :=
  match ti.goalsAfter.head? with
  | none => pure ""
  | some g => ci.runMetaM {} <| Meta.withMCtx ti.mctxAfter <| g.withContext do
    let target ← instantiateMVars (← g.getType)
    return (← Meta.ppExpr target).pretty 100000

private partial def collectTactics (text : FileMap) (t : InfoTree) (ctx? : Option ContextInfo)
    (acc : Array (ContextInfo × TacticInfo)) : Array (ContextInfo × TacticInfo) :=
  match t with
  | .context c t => collectTactics text t (c.mergeIntoOuter? ctx?) acc
  | .hole _ => acc
  | .node i cs =>
    let acc := match i, ctx? with
      | .ofTacticInfo ti, some ci =>
        if ti.stx.getRange? (canonicalOnly := true) |>.isSome then
          acc.push ({ ci with mctx := ti.mctxAfter }, ti)
        else acc
      | _, _ => acc
    let ctx? := i.updateContext? ctx?
    cs.foldl (fun acc c => collectTactics text c ctx? acc) acc

private def lastPerLine (text : FileMap) (items : Array (ContextInfo × TacticInfo)) :
    Array (Nat × ContextInfo × TacticInfo) := Id.run do
  let mut byLine : Std.HashMap Nat (ContextInfo × TacticInfo) := {}
  for (ci, ti) in items do
    if let some r := ti.stx.getRange? (canonicalOnly := true) then
      let line := (text.utf8PosToLspPos r.stop).line
      -- Larger syntax comes first in the tree, so the last write is the innermost tactic.
      byLine := byLine.insert line (ci, ti)
  return byLine.toArray.map fun (l, v) => (l, v.1, v.2)

def handleLens (p : LensParams) : RequestM (RequestTask (Array LensItem)) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let items := collectTactics text snap.infoTree none #[]
    (lastPerLine text items).mapM fun (line, ci, ti) => do
      let target ← targetAfter ci ti
      return { line, goals := ti.goalsAfter.length, target }

/-- Syntax kinds that only group tactics. -/
private def blocks : List SyntaxNodeKind :=
  [`by, ``Lean.Parser.Term.byTactic, ``Lean.Parser.Tactic.tacticSeq,
   ``Lean.Parser.Tactic.tacticSeq1Indented, ``Lean.Parser.Tactic.tacticSeqBracketed]

/-- The goal after the last tactic of every line of the whole file, in order, as rocq-lsp shows
the goals of a whole document. Waits for the file to be checked to its end. -/
def handleDocumentLens (_ : LensParams) : RequestM (RequestTask (Array LensItem)) := do
  let doc ← readDoc
  let text := doc.meta.text
  RequestM.mapTaskCostly doc.cmdSnaps.waitAll fun (snaps, _) => do
    let mut out := #[]
    for snap in snaps do
      -- A whole tactic block ends where its last tactic does, and says nothing of its own.
      let tactics := (collectTactics text snap.infoTree none #[]).filter fun (_, ti) =>
        !blocks.contains ti.stx.getKind
      for (line, ci, ti) in lastPerLine text tactics do
        out := out.push { line, goals := ti.goalsAfter.length, target := ← targetAfter ci ti }
    return out.qsort (·.line < ·.line)


/-! ## Trust: what each declaration of this file rests on -/

structure AuditParams where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure AuditItem where
  name : String
  kind : String
  line : Nat
  axioms : Array String
  sorry_ : Bool
  deriving FromJson, ToJson, RpcEncodable, Inhabited

private def kindOf : ConstantInfo → Option String
  | .thmInfo _ => some "theorem"
  | .defnInfo _ => some "def"
  | .opaqueInfo _ => some "opaque"
  | .axiomInfo _ => some "axiom"
  | .inductInfo _ => some "inductive"
  | _ => none

def handleAudit (p : AuditParams) : RequestM (RequestTask (Array AuditItem)) := do
  withWaitFindSnapAtPos p.position fun snap => do
    let env := snap.env
    let text := (← readDoc).meta.text
    let locals := env.constants.map₂.toList.filter fun (n, c) =>
      !n.isInternalDetail && !isPrivateName n && (kindOf c).isSome
    let items ← RequestM.runCoreM snap do
      locals.toArray.filterMapM fun (n, c) => do
        let some kind := kindOf c | return none
        let some ranges ← findDeclarationRanges? n | return none
        -- Compiler-generated names borrow the range of their parent, whose name is
        -- what stands in the source.
        let sel := ranges.selectionRange
        let written := String.Pos.Raw.extract text.source
          (text.ofPosition sel.pos) (text.ofPosition sel.endPos)
        unless n.toString.endsWith written do return none
        let ax ← collectAxioms n
        return some {
          name := n.toString, kind, line := ranges.range.pos.line - 1
          axioms := ax.map toString, sorry_ := ax.contains ``sorryAx : AuditItem }
    return items.qsort (·.line < ·.line)

/-! ## Graph: who uses whom within this file -/

structure GraphNode where
  name : String
  kind : String
  line : Nat
  sorry_ : Bool
  custom : Bool
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure GraphEdge where
  user : String
  used : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure GraphResult where
  nodes : Array GraphNode
  edges : Array GraphEdge
  deriving FromJson, ToJson, RpcEncodable, Inhabited

def handleGraph (p : AuditParams) : RequestM (RequestTask GraphResult) := do
  let audit ← handleAudit p
  withWaitFindSnapAtPos p.position fun snap => do
    let items ← match audit.get with
      | .ok items => pure items
      | .error e => throw e
    let env := snap.env
    let names := items.map (·.name)
    let standard := #["propext", "Classical.choice", "Quot.sound", toString ``sorryAx]
    let nodes := items.map fun i =>
      { name := i.name, kind := i.kind, line := i.line, sorry_ := i.sorry_
        custom := i.kind == "axiom" || i.axioms.any (!standard.contains ·) : GraphNode }
    let mut edges := #[]
    for i in items do
      if let some c := env.find? i.name.toName then
        for u in c.getUsedConstantsAsSet.toList do
          let used := u.toString
          if used != i.name && names.contains used then
            edges := edges.push { user := i.name, used }
    return { nodes, edges }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.graph AuditParams GraphResult handleGraph
  registerLspRequestHandler "textDocument/selectionRange" SelectionParams (Array Json) handleSelection
  registerBuiltinRpcProcedure `Slender.proofLens LensParams (Array LensItem) handleLens
  registerBuiltinRpcProcedure `Slender.documentLens LensParams (Array LensItem) handleDocumentLens
  registerBuiltinRpcProcedure `Slender.audit AuditParams (Array AuditItem) handleAudit

end Slender.Server.Structure
