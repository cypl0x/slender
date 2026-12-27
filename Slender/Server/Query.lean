-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Search over the constants of the document's environment, needing no index and no network.

A query is a list of terms separated by commas, all of which a hit must meet; `-` before a term
excludes what meets it.

* `Nat.add`, the name of a constant: it occurs in the type or the name. Notation hides
  constants: the type of `Nat.add_comm` mentions `HAdd.hAdd`, not `Nat.add`, so the name has to
  count as well.
* `comm`, any other word: it occurs in the name.
* `_ * (_ + _)`, a pattern: it matches some part of the type. `?a` is a hole with a name, the
  same wherever it occurs.
* `⊢ _ < _` (or `|- `): the pattern matches the conclusion.
* `: Nat → Nat → Bool`: it is the type, implicit arguments aside.
* `:simp`: a simp lemma. `:intro` applies to the goal, `:solves` leaves nothing but hypotheses
  at hand, `:elim` takes a hypothesis apart whatever the goal, `:dest` draws a consequence
  from one.

What a term asks of the text of a type is decided first, for every constant. What needs
unification is tried on the rest, shortest name first, until there are enough hits or the time
is up.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.InfoUtils
import Lean.PrettyPrinter
import Lean.Elab.SyntheticMVars
import Lean.Meta.AbstractMVars
import Lean.Meta.Tactic.Apply
import Lean.Meta.Tactic.Simp.Attr
import Lean.Meta.Transform
import Lean.Parser

namespace Slender.Server.Query
open Lean Server RequestM Elab Meta

structure Params where
  query : String
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Hit where
  name : String
  type : String
  kind : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Where a pattern has to match. -/
inductive Place where
  | anywhere | conclusion | whole
  deriving BEq

/-- What a theorem can do for the goal at hand. -/
inductive Role where
  | simp | intro | solves | elim | dest
  deriving BEq

inductive Term where
  | inType (n : Name)
  | inName (s : String)
  | pattern (place : Place) (text : String)
  | role (r : Role)

/-- The query cut at the commas that are not within brackets. -/
def pieces (q : String) : List String := Id.run do
  let mut out := []
  let mut piece := ""
  let mut depth := 0
  for c in q.toList do
    if c == ',' && depth == 0 then
      out := piece :: out
      piece := ""
    else
      if "([{⟨".toList.contains c then depth := depth + 1
      if ")]}⟩".toList.contains c then depth := depth - 1
      piece := piece.push c
  return (piece :: out).reverse.map (·.trimAscii.toString) |>.filter (!·.isEmpty)

private def dropped (s : String) (n : Nat) : String := (s.drop n).trimAscii.toString

/-- One term of a query, and whether it excludes. -/
def parseTerm (env : Environment) (t : String) : Except String (Bool × Term) := do
  let (no, t) := if t.length > 1 && t.startsWith "-" then (true, dropped t 1) else (false, t)
  let term ← match t with
    | ":simp" => pure (.role .simp)
    | ":intro" => pure (.role .intro)
    | ":solves" => pure (.role .solves)
    | ":elim" => pure (.role .elim)
    | ":dest" => pure (.role .dest)
    | _ =>
      if t.startsWith "⊢" then pure (.pattern .conclusion (dropped t 1))
      else if t.startsWith "|-" then pure (.pattern .conclusion (dropped t 2))
      else if t.startsWith ": " then pure (.pattern .whole (dropped t 2))
      else if t.startsWith ":" then
        throw s!"no role {t}: there are :intro, :elim, :dest, :solves and :simp"
      else if env.contains t.toName then pure (.inType t.toName)
      else if t.any (·.isWhitespace) || t.startsWith "?" then pure (.pattern .anywhere t)
      else pure (.inName t.toLower)
  return (no, term)

/-- An elaborated pattern, its holes abstracted, with the constants any match has to mention. -/
structure Pattern where
  place : Place
  holes : AbstractMVarsResult
  consts : Array Name

/-- Reads a pattern. Instances become holes, so `_ + _` is the addition of any type. -/
def readPattern (place : Place) (text : String) : TermElabM Pattern := do
  let stx ← match Parser.runParserCategory (← getEnv) `term text "<pattern>" with
    | .ok stx => pure stx
    | .error e => throwError "{text}: {e}"
  let e ← Term.withoutErrToSorry <| Term.elabTerm stx none
  Term.synthesizeSyntheticMVars (postpone := .yes)
  let e ← instantiateMVars e
  let e ← Meta.transform e (pre := fun e => do
    if e.isMVar || e.isSort then return .done e
    let type ← inferType e
    if (← isClass? type).isSome then return .done (← mkFreshExprMVar type)
    return .continue)
  if e.getAppFn.isMVar then throwError "{text} matches everything"
  return { place, holes := ← abstractMVars e, consts := e.getUsedConstants }

/-- Whether `e` is the pattern, its holes filled. -/
private def isInstance (p : Pattern) (e : Expr) : MetaM Bool := withoutModifyingState do
  let (_, _, pat) ← openAbstractMVarsResult p.holes
  withReducible (isDefEq pat e)

private def matchesPattern (p : Pattern) (type : Expr) : MetaM Bool := do
  match p.place with
  | .conclusion => withoutModifyingState do
    let (_, _, conclusion) ← forallMetaTelescope type
    isInstance p conclusion
  | .whole => withoutModifyingState do
    let mut type := type
    repeat
      match type with
      | .forallE _ d b bi =>
        if bi.isExplicit then break
        type := b.instantiate1 (← mkFreshExprMVar d)
      | _ => break
    isInstance p type
  | .anywhere =>
    let head := p.holes.expr.getForallBodyMaxDepth 0 |> fun e => Id.run do
      let mut e := e
      while e.isLambda do e := e.bindingBody!
      return e
    let fn := head.getAppFn
    let found ← IO.mkRef false
    Meta.forEachExpr' type fun e => do
      if ← found.get then return false
      let candidate := if head.isForall then e.isForall
        else e.getAppNumArgs == head.getAppNumArgs && (e.getAppFn.constName? == fn.constName?)
      if candidate then if ← isInstance p e then found.set true
      return !(← found.get)
    found.get

/-- The conclusion of a type. -/
private def conclusionOf : Expr → Expr
  | .forallE _ _ b _ => conclusionOf b
  | .mdata _ e => conclusionOf e
  | e => e

/-- Whether something concluding `conclusion` could be applied to a goal with this head. -/
private def headFits (goal : Option Name) (conclusion : Expr) : Bool :=
  match goal, conclusion.getAppFn with
  | some g, .const n _ => g == n
  | none, .const .. => true
  | _, _ => false

/-- Whether the constant plays the role for the goal. -/
private def plays (goal : MVarId) (role : Role) (n : Name) : MetaM Bool :=
  goal.withContext <| withoutModifyingState do
    match role with
    | .simp => return (← getSimpTheorems).isLemma (.decl n)
    | .intro =>
      let g ← mkFreshExprSyntheticOpaqueMVar (← goal.getType)
      return (← observing? (g.mvarId!.apply (← mkConstWithFreshMVarLevels n))).isSome
    | .solves =>
      let g ← mkFreshExprSyntheticOpaqueMVar (← goal.getType)
      let some new ← observing? (g.mvarId!.apply (← mkConstWithFreshMVarLevels n)) | return false
      new.allM fun m => do if ← m.isAssigned then return true else m.assumptionCore
    | .elim | .dest =>
      let e ← mkConstWithFreshMVarLevels n
      let (args, infos, _) ← forallMetaTelescope (← inferType e)
      for a in args, bi in infos do
        if bi.isExplicit then
          let premise ← inferType a
          if premise.getAppFn.isConst && (← isProp premise) then
            for h in ← getLCtx do
              if !h.isImplementationDetail then
                if ← withReducible (isDefEq premise h.type) then return true
      return false

private def mentions (e : Expr) (n : Name) : Bool :=
  (e.find? fun x => x.isConstOf n).isSome

/-- A name as text. Escaping it would take most of the time of a search in Mathlib. -/
private def plain (n : Name) : String := n.toString (escape := false)

private def nameHas (n : Name) (sub : String) : Bool :=
  ((plain n).toLower.find? sub).isSome

private def kindOf : ConstantInfo → String
  | .thmInfo _ => "theorem"
  | .axiomInfo _ => "axiom"
  | .defnInfo _ => "def"
  | .inductInfo _ => "inductive"
  | .ctorInfo _ => "ctor"
  | .opaqueInfo _ => "opaque"
  | _ => "other"

/-- A term that can say no from the type as it is written, and what unification is left with. -/
private structure Check where
  /-- Whether only the name is looked at. -/
  name : Bool := false
  no : Bool
  quick : Name → ConstantInfo → Bool
  /-- `none` when `quick` has decided. -/
  slow : Option (Name → ConstantInfo → MetaM Bool)

private def check (goal? : Option MVarId) (no : Bool) : Term → TermElabM Check
  | .inType t => do
    let lower := (plain t).toLower
    return { no, quick := fun n c => nameHas n lower || mentions c.type t, slow := none }
  | .inName s => return { name := true, no, quick := fun n _ => nameHas n s, slow := none }
  | .pattern place text => do
    let p ← readPattern place text
    return { no, quick := fun _ c => p.consts.all (mentions c.type), slow := some fun _ c => matchesPattern p c.type }
  | .role .simp => do
    let thms ← getSimpTheorems
    return { no, quick := fun n _ => thms.isLemma (.decl n), slow := none }
  | .role r => do
    let some goal := goal? | throwError "there is no goal here, so nothing can be told about its rules"
    let env ← getEnv
    let (head, hyps) ← goal.withContext do
      let target ← instantiateMVars (← goal.getType)
      let mut hyps : NameSet := {}
      for h in ← getLCtx do
        if !h.isImplementationDetail then
          if ← isProp h.type then
            if let some n := (← instantiateMVars h.type).getAppFn.constName? then hyps := hyps.insert n
      return (target.getAppFn.constName?, hyps)
    let rec premise : Expr → Bool
      | .forallE _ d b bi => (bi.isExplicit && (d.getAppFn.constName?.any hyps.contains)) || premise b
      | .mdata _ e => premise e
      | _ => false
    let isProof (c : ConstantInfo) : Bool := match c with
      | .thmInfo _ | .axiomInfo _ | .ctorInfo _ => true
      | _ => false
    let quick (n : Name) (c : ConstantInfo) : Bool := match r with
      | .elim => (isProof c || env.isProjectionFn n) && premise c.type && (conclusionOf c.type).getAppFn.isBVar
      | .dest => isProof c && premise c.type && (conclusionOf c.type).getAppFn.isConst
      | _ => isProof c && headFits head (conclusionOf c.type)
    return { no, quick, slow := some fun n _ => plays goal r n }

/-- How many threads share a search. -/
private def workers := 8

/-- `xs` in `workers` parts. -/
private def split {α : Type} (xs : Array α) : Array (Array α) :=
  let size := xs.size / workers + 1
  (Array.range workers).map fun i => xs.extract (i * size) ((i + 1) * size)

/-- `f` for all of `xs`, on several threads, each from the state as it is here. -/
private def parallel {α : Type} (xs : Array α) (f : α → MetaM Bool) : MetaM (Array Bool) := do
  let metaCtx ← readThe Meta.Context
  let metaState ← getThe Meta.State
  let coreCtx ← readThe Core.Context
  let coreState ← getThe Core.State
  let tasks ← (split xs).mapM fun part =>
    ((part.mapM f).run' metaCtx metaState |>.run' coreCtx coreState).asTask
  let mut out := #[]
  for t in tasks do
    match t.get with
    | .ok part => out := out ++ part
    | .error e => throw e
  return out

/-- Constants meeting the query, shortest name first, at most `limit`, within `ms`. `self` is the
declaration being written, which cannot be used in its own proof. -/
def search (goal? : Option MVarId) (q : String) (self : Option Name := none) (limit := 60) (ms := 3000) :
    TermElabM (Array (Name × ConstantInfo)) := do
  let env ← getEnv
  let mut checks := #[]
  for piece in pieces q do
    match parseTerm env piece with
    | .ok (no, t) => checks := checks.push (← check goal? no t)
    | .error e => throwError e
  if checks.isEmpty then return #[]
  -- Names decide fastest and leave the least.
  checks := checks.filter (·.name) ++ checks.filter (!·.name)
  let quick (n : Name) (c : ConstantInfo) : Bool :=
    !n.isInternal && some n != self && checks.all fun k =>
      match k.no, k.slow with
      | false, _ => k.quick n c
      | true, none => !k.quick n c
      | true, some _ => true
  let all := env.constants.map₂.toList.foldl (·.push ·) <|
    env.constants.map₁.fold (init := Array.mkEmpty env.constants.map₁.size) fun all n c => all.push (n, c)
  let tasks := (split all).map fun part => Task.spawn fun _ =>
    part.filterMap fun (n, c) =>
      if quick n c then let s := plain n; some (s.length, s, n, c) else none
  let found := tasks.flatMap (·.get)
  let sorted := found.qsort fun a b => a.1 < b.1 || (a.1 == b.1 && a.2.1 < b.2.1)
  if checks.all (·.slow.isNone) then
    return sorted.extract 0 limit |>.map (·.2.2)
  let deadline := (← IO.monoMsNow) + ms
  let good := fun ((_, _, n, c) : Nat × String × Name × ConstantInfo) => do
    if (← IO.monoMsNow) > deadline then return false
    checks.allM fun k => do
      let some slow := k.slow | return true
      if k.no && !k.quick n c then return true
      let yes ← try
          withTheReader Core.Context (fun c => { c with maxHeartbeats := 2000 * 1000 })
            (withCurrHeartbeats (slow n c))
        catch _ => pure false
      return yes != k.no
  let mut hits := #[]
  let mut next := 0
  while next < sorted.size && hits.size < limit do
    if (← IO.monoMsNow) > deadline then
      if hits.isEmpty then
        throwError "nothing found in {ms / 1000} s, {sorted.size} constants were candidates: say more"
      break
    let batch := sorted.extract next (next + workers * 32)
    next := next + batch.size
    for x in batch, yes in ← parallel batch good do
      if yes && hits.size < limit then hits := hits.push x.2.2
  return hits

def handle (p : Params) : RequestM (RequestTask (Array Hit)) := do
  let doc ← readDoc
  let text := doc.meta.text
  let pos := text.lspPosToUtf8Pos p.position
  let work (goal? : Option MVarId) (self : Option Name) : TermElabM (Array Hit) := do
    (← search goal? p.query self).mapM fun (n, c) => do
      return { name := n.toString, type := (← ppExpr c.type).pretty, kind := kindOf c }
  withWaitFindSnapAtPos p.position fun snap => do
    -- The goal decides about roles, and its hypotheses may be named in a pattern.
    let inGoal : Option (IO (Array Hit)) := do
      let gi ← (snap.infoTree.goalsAt? text pos).head?
      -- Behind a tactic that leaves nothing, `sorry` above all, its own goal is the one meant.
      let after := gi.useAfter && !gi.tacticInfo.goalsAfter.isEmpty
      let goals := if after then gi.tacticInfo.goalsAfter else gi.tacticInfo.goalsBefore
      let mctx := if after then gi.tacticInfo.mctxAfter else gi.tacticInfo.mctxBefore
      let g ← goals.head?
      return gi.ctxInfo.runMetaM {} <| withMCtx mctx <| g.withContext <| (work (some g) gi.ctxInfo.parentDecl?).run'
    match inGoal with
    | some run => run
    | none => RequestM.runTermElabM snap (work none none)

builtin_initialize
  registerBuiltinRpcProcedure `Slender.query Params (Array Hit) handle

end Slender.Server.Query
