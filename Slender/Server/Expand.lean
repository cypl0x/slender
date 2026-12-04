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

builtin_initialize
  registerBuiltinRpcProcedure `Slender.expand ExpandParams (Array ExpandStep) handleExpand

end Slender.Server.Expand
