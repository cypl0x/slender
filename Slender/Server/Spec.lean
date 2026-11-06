-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Does the theorem say what it should?

Editors check that a proof is correct. Nothing checks that the statement is worth proving, and
a theorem with contradictory hypotheses is proved as easily as a good one. This looks at each
statement in its own context and reports only what it has shown, each finding with the proof
that shows it:

- the hypotheses are contradictory, so the theorem says nothing;
- the proof term never mentions a hypothesis;
- a hypothesis can go, because automation proves the rest without it;
- the conclusion is one of the hypotheses;
- a stronger conclusion is provable as well;
- it follows directly from a theorem that already exists.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.InfoUtils
import Lean.Elab.Tactic.Basic
import Lean.Elab.SyntheticMVars
import Lean.Meta.AppBuilder
import Lean.DeclarationRange

namespace Slender.Server.Spec
open Lean Elab Server RequestM Meta

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Finding where
  theorem_ : String
  line : Nat
  /-- One of vacuous, unused, needless, echo, stronger, known. -/
  kind : String
  message : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- What one attempt may cost. -/
def attemptHeartbeats : Nat := 10000

/-- Tactics that decide what they can without being told how. -/
def automation : String := "first | omega | simp_all | grind"

/-- Runs `tactic` on `goal` and undoes all of it. Returns the proof if it closed the goal. -/
def attempt (goal : MVarId) (tactic : String) (budget := attemptHeartbeats) :
    TermElabM (Option Expr) := do
  let state ← saveState
  let log ← Core.getMessageLog
  let run : TermElabM (Option Expr) :=
    withTheReader Core.Context
      (fun c => { c with maxHeartbeats := budget * 1000, initHeartbeats := 0 }) do
      let .ok stx := Parser.runParserCategory (← getEnv) `tactic tactic | return none
      let remaining ← Term.withoutErrToSorry <| Tactic.run goal do
        Tactic.withoutRecover (Tactic.evalTactic stx)
      unless remaining.isEmpty do return none
      Term.synthesizeSyntheticMVarsNoPostponing
      let proof ← instantiateMVars (mkMVar goal)
      return if proof.hasSorry || proof.hasMVar then none else some proof
  -- Running out of heartbeats is a runtime exception, which a plain `try` lets through.
  let result ← tryCatchRuntimeEx run fun _ => pure none
  state.restore
  Core.setMessageLog log
  return result

/-- A goal with the current local context, optionally without `hyp`. -/
def goalFor (target : Expr) (without : Option FVarId := none) : MetaM (Option MVarId) := do
  let goal := (← mkFreshExprMVar target).mvarId!
  match without with
  | none => return some goal
  | some h => try return some (← goal.clear h) catch _ => return none

/-- Stronger statements that would imply `target`, each with its text. -/
def strengthenings (target : Expr) : MetaM (Array Expr) := do
  let t ← instantiateMVars target
  match t.getAppFnArgs with
  | (``LE.le, #[_, _, a, b]) => return #[← mkAppM ``LT.lt #[a, b]]
  | (``GE.ge, #[_, _, a, b]) => return #[← mkAppM ``GT.gt #[a, b]]
  | (``Or, #[a, b]) => return #[a, b]
  | (``Iff, #[a, b]) => return #[a, b]
  | _ => return #[]

/-- Everything shown about the theorem `name`, whose proof is `value`. -/
def checkTheorem (name : Name) (type value : Expr) (line : Nat) : TermElabM (Array Finding) := do
  let mut out : Array Finding := #[]
  let found (kind message : String) (out : Array Finding) : Array Finding :=
    out.push { theorem_ := name.toString, line, kind, message }
  let result ← forallTelescope type fun xs target => do
    let mut out : Array Finding := out
    let hyps ← xs.filterM fun x => do
      let d ← x.fvarId!.getDecl
      return d.binderInfo.isExplicit && (← isProp d.type)
    -- Contradictory hypotheses make everything else below meaningless.
    if !hyps.isEmpty then
      if let some g ← goalFor (mkConst ``False) then
        if (← attempt g automation).isSome then
          return found "vacuous" "the hypotheses contradict each other, so this says nothing" out
    let mut echoes := false
    if let some g ← goalFor target then
      if (← attempt g "assumption").isSome then
        echoes := true
        out := found "echo" "the conclusion is one of the hypotheses" out
    -- Read the proof with the same variables, to see what it mentions.
    let body := value.beta xs
    for h in hyps do
      let hName := (← h.fvarId!.getDecl).userName
      -- A leading underscore says that the author knows.
      if hName.hasMacroScopes || hName.toString.startsWith "_" then continue
      if !body.containsFVar h.fvarId! then
        out := found "unused" s!"the proof never uses {hName}" out
      else if let some g ← goalFor target h.fvarId! then
        if (← attempt g automation).isSome then
          out := found "needless" s!"{hName} is not needed: `{automation}` proves it without" out
    for stronger in ← strengthenings target do
      if let some g ← goalFor stronger then
        if (← attempt g automation).isSome then
          out := found "stronger" s!"this also holds: {← ppExpr stronger}" out
    -- The first search builds an index of the library, so it gets a larger budget.
    if !echoes then
      if let some g ← goalFor target then
        if let some proof ← attempt g "exact?" (budget := 100000) then
          if let some c := proof.getAppFn.constName? then
            -- Only a theorem is a known result, and only if it needs nothing but the
            -- hypotheses: with other proofs as arguments it is just a step of a proof.
            let direct ← proof.getAppArgs.allM fun a => do
              return a.isFVar || !(← isProof a)
            if c != name && direct && (← getConstInfo c).isTheorem then
              let shown := privateToUserName c
              out := found "known" s!"follows directly from {shown}" out
    return out
  return result

/-- The theorems a command declares, as the names its info tree binds. -/
def declared (snap : Snapshots.Snapshot) : Array (ContextInfo × Name) :=
  snap.infoTree.foldInfo (init := #[]) fun ci info acc =>
    match info with
    | .ofTermInfo ti =>
      if ti.isBinder && ti.expr.isConst then acc.push (ci, ti.expr.constName!) else acc
    | _ => acc

def handle (p : Params) : RequestM (RequestTask (Array Finding)) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun _ => do
    let all := (doc.cmdSnaps.waitAll).get.1.toArray
    let mut out := #[]
    -- The environment before each command, so that `exact?` cannot find the theorem itself.
    let mut before := none
    for snap in all do
      let previous := before.getD snap.env
      before := some snap.env
      for (ci, name) in declared snap do
        RequestM.checkCancelled
        let some (.thmInfo info) := snap.env.find? name | continue
        -- A proof with a hole is still being written.
        if info.value.hasSorry then continue
        -- What a `structure` or an `inductive` generates mentions what the same command
        -- declared. Nobody wrote those statements, and they are out of scope here.
        unless info.type.getUsedConstants.all previous.contains do continue
        let line := (snap.stx.getPos?.map text.utf8PosToLspPos).map (·.line) |>.getD 0
        -- One statement that cannot be examined must not cost the rest of the file.
        let context : ContextInfo := { ci with env := previous }
        let findings ← EIO.toBaseIO <| IO.toEIO (fun e => e) <|
          context.runMetaM {} ((checkTheorem name info.type info.value line).run' {})
        if let .ok found := findings then out := out ++ found
    return out

builtin_initialize
  registerBuiltinRpcProcedure `Slender.specCheck Params (Array Finding) handle

end Slender.Server.Spec
