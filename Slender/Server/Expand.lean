-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Macro and notation expansion at point, one step at a time, as Emacs Lisp's macrostep shows it.

Lean records every expansion in the info tree: the syntax a macro saw and the syntax it made.
The steps at a position are those whose syntax covers it, in the order Lean took them.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.PrettyPrinter
import Lean.Meta.InferType

namespace Slender.Server.Expand
open Lean Server RequestM Elab

structure ExpandParams where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure ExpandStep where
  /-- The syntax kind of the macro that fired, such as `term_+_` or `Lean.Parser.Tactic.tacticRfl`. -/
  kind : String
  before : String
  after : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

private partial def collect (t : InfoTree) (ctx? : Option ContextInfo) (pos : String.Pos.Raw)
    (acc : Array (ContextInfo × MacroExpansionInfo)) : Array (ContextInfo × MacroExpansionInfo) :=
  match t with
  | .context c t => collect t (c.mergeIntoOuter? ctx?) pos acc
  | .hole _ => acc
  | .node i cs =>
    let acc := match i, ctx? with
      | .ofMacroExpansionInfo m, some ci =>
        -- Synthetic ranges count: what a macro made points back at the text it came from.
        match m.stx.getRange? with
        | some r => if r.start <= pos && pos <= r.stop then acc.push (ci, m) else acc
        | none => acc
      | _, _ => acc
    let ctx? := i.updateContext? ctx?
    cs.foldl (fun acc c => collect c ctx? pos acc) acc

/-- Prints syntax in the first category that takes it, so a term reads as a term. -/
private def render (ci : ContextInfo) (lctx : LocalContext) (stx : Syntax) : IO String := do
  let attempt (cat : Name) : IO (Option String) := do
    try
      let f ← ci.runMetaM lctx (PrettyPrinter.ppCategory cat stx)
      return some (f.pretty 100)
    catch _ => return none
  for cat in [`term, `tactic, `command, `doElem] do
    if let some s ← attempt cat then return s
  return stx.prettyPrint.pretty 100

def handleExpand (p : ExpandParams) : RequestM (RequestTask (Array ExpandStep)) := do
  let doc ← readDoc
  let pos := doc.meta.text.lspPosToUtf8Pos p.position
  withWaitFindSnapAtPos p.position fun snap => do
    let mut out : Array ExpandStep := #[]
    for (ci, m) in collect snap.infoTree none pos #[] do
      let before ← render ci m.lctx m.stx
      let after ← render ci m.lctx m.output
      -- A step that prints the same on both sides tells the reader nothing.
      if before != after && !out.any (fun s => s.before == before && s.after == after) then
        out := out.push { kind := m.stx.getKind.toString, before, after }
    return out

/-! ## The type of a selection, as merlin shows it while the selection grows -/

structure RangeParams where
  range : Lsp.Range
  deriving FromJson, ToJson, RpcEncodable

private partial def termsAt (t : InfoTree) (ctx? : Option ContextInfo) (r : Syntax.Range)
    (acc : Array (ContextInfo × TermInfo)) : Array (ContextInfo × TermInfo) :=
  match t with
  | .context c t => termsAt t (c.mergeIntoOuter? ctx?) r acc
  | .hole _ => acc
  | .node i cs =>
    let acc := match i, ctx? with
      | .ofTermInfo ti, some ci =>
        if ti.stx.getRange? (canonicalOnly := true) == some r then acc.push (ci, ti) else acc
      | _, _ => acc
    let ctx? := i.updateContext? ctx?
    cs.foldl (fun acc c => termsAt c ctx? r acc) acc

/-- The type of the term whose syntax spans exactly `range`, or the empty string. -/
def handleRangeType (p : RangeParams) : RequestM (RequestTask String) := do
  let doc ← readDoc
  let text := doc.meta.text
  let r : Syntax.Range := ⟨text.lspPosToUtf8Pos p.range.start, text.lspPosToUtf8Pos p.range.end⟩
  withWaitFindSnapAtPos p.range.start fun snap => do
    -- The outermost node spanning the range is the term as written; inner ones with the same
    -- span are what elaboration made of it on the way.
    let some (ci, ti) := (termsAt snap.infoTree none r #[])[0]? | return ""
    ci.runMetaM ti.lctx do
      let ty ← instantiateMVars (← Meta.inferType ti.expr)
      return (← Meta.ppExpr ty).pretty 100

builtin_initialize
  registerBuiltinRpcProcedure `Slender.expand ExpandParams (Array ExpandStep) handleExpand
  registerBuiltinRpcProcedure `Slender.rangeType RangeParams String handleRangeType

end Slender.Server.Expand
