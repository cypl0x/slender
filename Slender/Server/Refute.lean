-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Statements that are false, found before anyone tries to prove them.

Isabelle runs quickcheck by itself on every goal. Here every theorem whose proof is missing or
broken gets small values for its variables. What counts is only what the kernel accepts: for
each choice it is asked to check, by evaluation, a proof that the statement is false there. So a
counterexample shown is one, and a statement that cannot be evaluated gives none.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.InfoUtils
import Lean.Meta.AppBuilder
import Lean.Meta.SynthInstance

namespace Slender.Server.Refute
open Lean Elab Server RequestM Meta

/-- What one choice of values may cost the kernel, in thousands of heartbeats. -/
def kernelHeartbeats : Nat := 2000

/-- How many choices are tried, and for how long, for one statement. -/
def choices : Nat := 400
def milliseconds : Nat := 500

/-- A closed proof that the decidable `p` holds, or its negation, when evaluation shows it. -/
def evaluated (p inst : Expr) (holds : Bool) : MetaM (Option Expr) := do
  let result := mkConst (if holds then ``Bool.true else ``Bool.false)
  let lemma_ := if holds then ``of_decide_eq_true else ``of_decide_eq_false
  let proof := mkApp3 (mkConst lemma_) p inst
    (mkApp2 (mkConst ``Eq.refl [1]) (mkConst ``Bool) result)
  let type := if holds then p else mkNot p
  let decl := Declaration.thmDecl { name := `_slender_refute, levelParams := [], type, value := proof }
  let options := maxHeartbeats.set {} kernelHeartbeats
  match (← getEnv).toKernelEnv.addDecl options decl with
  | .ok _ => return some proof
  | .error _ => return none

mutual

/-- Small closed values of the closed type `type`, the simplest first. -/
partial def values (type : Expr) (depth : Nat) : MetaM (Array Expr) := do
  let plain ← whnf type
  let found ← plainValues plain depth
  if type == plain then return found
  -- `ZMod 6` is `Fin 6`, but the search for instances does not look: the value has to say it.
  let level ← getLevel type
  return found.map (mkApp2 (mkConst ``id [level]) type ·)

/-- The values of a type in head normal form. -/
partial def plainValues (type : Expr) (depth : Nat) : MetaM (Array Expr) := do
  match type with
  | .sort .zero => return #[mkConst ``True, mkConst ``False]
  | .sort _ => return #[mkConst ``Nat, mkConst ``Bool]
  | .forallE n d b _ =>
    if b.hasLooseBVars || (← isProp d) then return #[]
    let constant := (← values b depth).map fun v => mkLambda n .default d v
    let d ← whnf d
    return if d == (← whnf b) then constant.push (mkLambda n .default d (mkBVar 0)) else constant
  | _ =>
    if type.isConstOf ``Nat then return #[0, 1, 2, 3, 5].map (toExpr (α := Nat))
    if type.isConstOf ``Int then return #[0, 1, -1, 2, -3].map (toExpr (α := Int))
    if type.isConstOf ``Rat then
      let number (n : Nat) := mkNumeral type n
      return #[← number 0, ← number 1, ← number 2, ← mkAppM ``Neg.neg #[← number 1],
        ← mkAppM ``HDiv.hDiv #[← number 1, ← number 2]]
    if type.isConstOf ``String then return #["", "a", "ab"].map toExpr
    if type.isConstOf ``Char then return #['a', 'b'].map toExpr
    let .const ind us := type.getAppFn | return #[]
    let some (.inductInfo info) := (← getEnv).find? ind | return #[]
    if info.numIndices != 0 || (← isProp type) then return #[]
    let params := type.getAppArgs
    let mut out := #[]
    for c in info.ctors do
      let ctor := mkAppN (mkConst c us) params
      let mut partials : Array Expr := #[ctor]
      let arity := (← getConstInfoCtor c).numFields
      if arity > 0 && depth == 0 then continue
      for _ in [0:arity] do
        let mut next := #[]
        for e in partials do
          let .forallE _ d _ _ ← whnf (← inferType e) | continue
          if ← isProp d then
            if let some inst ← synthInstance? (mkApp (mkConst ``Decidable) d) then
              if let some h ← evaluated d inst true then next := next.push (mkApp e h)
          else
            next := next ++ (← values d (depth - 1)).map (mkApp e ·)
        partials := next.extract 0 24
      out := out ++ partials
    return out.extract 0 24

end

/-- A value as it is shown, without what `values` said about its type. -/
partial def bare (v : Expr) : Expr := v.replace fun
  | .app (.app (.app (.const ``Fin.mk _) _) v) _ => some v
  | .app (.app (.const ``id _) _) v => some (bare v)
  | _ => none

/-- Values for the variables of a statement, by name. -/
abbrev Choice := Array (Name × Expr)

/-- Looks for a choice that makes `type` false: those of the simplest values first. -/
partial def refute (type : Expr) (deadline : Nat) : MetaM (Option Choice) := do
  let tried ← IO.mkRef 0
  let cache ← IO.mkRef ({} : Std.HashMap Expr (Array Expr))
  let pool (t : Expr) : MetaM (Array Expr) := do
    if let some vs := (← cache.get)[t]? then return vs
    let vs ← values t 2
    cache.modify (·.insert t vs)
    return vs
  let judge (p : Expr) (left : Nat) (chosen : Choice) : MetaM (Option Choice) := do
    if left > 0 then return none
    tried.modify (· + 1)
    let p ← Core.betaReduce p
    if p.hasFVar || p.hasMVar || p.hasLooseBVars then return none
    let some inst ← synthInstance? (mkApp (mkConst ``Decidable) p) | return none
    return if (← evaluated p inst false).isSome then some chosen else none
  -- `left` is how far from the simplest values this choice still has to go.
  let rec go (t : Expr) (left : Nat) (chosen : Choice) : MetaM (Option Choice) := do
    if (← tried.get) ≥ choices || (← IO.monoMsNow) > deadline then return none
    match t with
    | .mdata _ t => go t left chosen
    | .forallE n d b bi =>
      if ← isProp d then
        if b.hasLooseBVars then return none
        judge t left chosen
      else if bi.isInstImplicit then
        let some inst ← synthInstance? d | return none
        go (b.instantiate1 inst).headBeta left chosen
      else
        let vs ← pool d
        for i in [0:min vs.size (left + 1)] do
          if let some r ← go (b.instantiate1 vs[i]!) (left - i) (chosen.push (n, vs[i]!)) then
            return some r
        return none
    | _ => judge t left chosen
  for left in [0:9] do
    if let some r ← go type left #[] then return some r
  return none

/-- The statement of a theorem with its universes made concrete: `Type u` becomes `Type`. -/
def concrete (info : ConstantVal) : Expr :=
  info.type.instantiateLevelParams info.levelParams (info.levelParams.map fun _ => 0)

def describe (c : Choice) : MetaM String := do
  let parts ← c.mapM fun (n, v) => return s!"{n.eraseMacroScopes} = {(← ppExpr (bare v)).pretty 1000}"
  return ", ".intercalate parts.toList

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Finding where
  theorem_ : String
  /-- Where its name stands. -/
  position : Lsp.Position
  /-- The choice, such as `a = 0, b = 1`. -/
  values : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

def handle (p : Params) : RequestM (RequestTask (Array Finding)) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun _ => do
    let mut out := #[]
    for snap in doc.cmdSnaps.waitAll.get.1 do
      for (ci, name, pos?) in declared snap do
        RequestM.checkCancelled
        let some (.thmInfo info) := snap.env.find? name | continue
        let some pos := pos? | continue
        -- What is proved is true, and a proof with an error in it has a hole too.
        unless info.value.hasSorry do continue
        let context : ContextInfo := { ci with env := snap.env }
        let found ← EIO.toBaseIO <| context.runMetaM {} do
          let deadline := (← IO.monoMsNow) + milliseconds
          (← refute (concrete info.toConstantVal) deadline).mapM (describe ·)
        if let .ok (some values) := found then
          out := out.push { theorem_ := name.toString, position := text.utf8PosToLspPos pos, values }
    return out
where
  /-- The theorems a command declares, with where their names stand. -/
  declared (snap : Snapshots.Snapshot) : Array (ContextInfo × Name × Option String.Pos.Raw) :=
    snap.infoTree.foldInfo (init := #[]) fun ci info acc =>
      match info with
      | .ofTermInfo ti =>
        if ti.isBinder && ti.expr.isConst then
          acc.push (ci, ti.expr.constName!, ti.stx.getPos? true) else acc
      | _ => acc

builtin_initialize
  registerBuiltinRpcProcedure `Slender.refute Params (Array Finding) handle

end Slender.Server.Refute
