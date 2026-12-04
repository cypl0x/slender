-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
An expression normalised, at every strength side by side, as agda2-mode offers its normal
forms one at a time.

In a proof the expression is read in the goal at the position, with its hypotheses, and
without an expression the goal itself is what is normalised. Each form has a budget of
heartbeats of its own, so one that runs away does not take the others with it.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.InfoUtils
import Lean.Elab.SyntheticMVars
import Lean.Meta.Reduce
import Lean.Meta.Tactic.Simp
import Lean.Meta.Tactic.Delta
import Lean.Parser

namespace Slender.Server.Normal
open Lean Server RequestM Elab Meta

structure Params where
  position : Lsp.Position
  /-- The expression; empty for the goal at the position. -/
  text : String
  deriving FromJson, ToJson, RpcEncodable

structure Form where
  name : String
  /-- The form, or why there is none when `ok` is false. -/
  text : String
  ok : Bool
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure Result where
  ok : Bool
  message : String
  type : String
  /-- Whether the expression was read in a goal, with its hypotheses. -/
  inGoal : Bool
  forms : Array Form
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- How far one form may go, in heartbeats. -/
private def budget := 20000 * 1000

private def form (name : String) (x : MetaM Expr) : MetaM Form := do
  try
    let e ← withTheReader Core.Context (fun c => { c with maxHeartbeats := budget })
      (withCurrHeartbeats x)
    return { name, text := (← ppExpr e).pretty 100, ok := true }
  catch ex =>
    return { name, text := (← ex.toMessageData.toString), ok := false }

private def forms (e : Expr) : MetaM (Array Form) := do
  let simplified : MetaM Expr := do
    let ctx ← Simp.mkContext (simpTheorems := #[← getSimpTheorems])
      (congrTheorems := ← getSimpCongrTheorems)
    let (r, _) ← simp e ctx (simprocs := #[← Simp.getSimprocs])
    return r.expr
  let once : MetaM Expr := do
    if let some r ← unfoldDefinition? e then return r
    if let some r ← delta? e then return r
    throwError "nothing to unfold at the head"
  return #[
    ← form "as written" (pure e),
    ← form "unfolded once" once,
    ← form "head, reducible only" (withReducible (whnf e)),
    ← form "head" (whnf e),
    ← form "simp" simplified,
    ← form "full" (reduce e)]

private def work (text : String) (goal? : Option MVarId) : TermElabM Result := do
  try
    let e ← if text.trimAscii.isEmpty then
        match goal? with
        | some g => instantiateMVars (← g.getType)
        | none => throwError "Give an expression: there is no goal here to normalise"
      else
        let stx ← match Parser.runParserCategory (← getEnv) `term text with
          | .ok s => pure s
          | .error m => throwError m
        let e ← Term.elabTerm stx none
        Term.synthesizeSyntheticMVarsNoPostponing
        let errors := (← Core.getMessageLog).toList.filter (·.severity == .error)
        if let some m := errors.head? then throwError (← m.data.toString)
        instantiateMVars e
    return { ok := true, message := "", type := (← ppExpr (← inferType e)).pretty 100
             inGoal := goal?.isSome, forms := ← forms e }
  catch ex =>
    return { ok := false, message := ← ex.toMessageData.toString, type := "", inGoal := false
             forms := #[] }

def handle (p : Params) : RequestM (RequestTask Result) := do
  let doc ← readDoc
  let text := doc.meta.text
  let pos := text.lspPosToUtf8Pos p.position
  withWaitFindSnapAtPos p.position fun snap => do
    let inGoal : Option (IO Result) := do
      let gi ← (snap.infoTree.goalsAt? text pos).head?
      let goals := if gi.useAfter then gi.tacticInfo.goalsAfter else gi.tacticInfo.goalsBefore
      let mctx := if gi.useAfter then gi.tacticInfo.mctxAfter else gi.tacticInfo.mctxBefore
      let g ← goals.head?
      return gi.ctxInfo.runMetaM {} <| withMCtx mctx <| g.withContext <|
        (work p.text (some g)).run'
    match inGoal with
    | some run => run
    | none =>
      -- Outside a proof everything the file defines is in scope, not only what stands above.
      let (snaps, _) := doc.cmdSnaps.waitAll.get
      RequestM.runTermElabM (snaps.getLast?.getD snap) (work p.text none)

builtin_initialize
  registerBuiltinRpcProcedure `Slender.normalize Params Result handle

end Slender.Server.Normal
