-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
A value taken apart, as the inspectors of SLIME and CIDER do it for a Lisp object: what it is,
its type, and its parts, each of which can be gone into in turn.

Nothing is run. The expression is elaborated where the position is and brought to a
constructor by reduction, so its parts are the arguments of that constructor: the fields of a
structure by their names, the elements of a list or an array by their index. A value needs no
`Repr` for this, and a part is only worked out when someone looks at it. What Lean cannot
reduce, as an opaque or partial definition, stays as it is written.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Elab.SyntheticMVars
import Lean.Meta.Reduce
import Lean.Structure
import Lean.Parser

namespace Slender.Server.Inspect
open Lean Server RequestM Elab Meta

structure Params where
  position : Lsp.Position
  text : String
  /-- Which part of the value to show: the index of a part, then of a part of that one. -/
  path : Array Nat
  deriving FromJson, ToJson, RpcEncodable

structure Part where
  name : String
  type : String
  value : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure Result where
  ok : Bool
  message : String
  type : String
  value : String
  /-- What the value is: its constructor, or `list`, `array`, `literal`, `function`. -/
  kind : String
  parts : Array Part
  /-- Whether there are more parts than are listed. -/
  more : Bool
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- How many elements of a list are listed. -/
private def partLimit := 200

/-- How far reduction may go for one value, in heartbeats. -/
private def budget := 20000 * 1000

private def oneLine (s : String) (width := 110) : String :=
  let flat := " ".intercalate ((s.splitOn "\n").map fun l => l.trimAscii.toString)
  if flat.length > width then (flat.toList.take width |> String.ofList) ++ "…" else flat

/-- The value as far as it reduces within the budget. -/
private def normal (e : Expr) : MetaM Expr := do
  let limited {α} (x : MetaM α) : MetaM α :=
    withTheReader Core.Context (fun c => { c with maxHeartbeats := budget }) (withCurrHeartbeats x)
  try limited (reduce e)
  catch _ => try limited (whnf e) catch _ => pure e

private def fieldNames (env : Environment) (cv : ConstructorVal) : Array String := Id.run do
  if isStructure env cv.induct then return (getStructureFields env cv.induct).map toString
  let mut t := cv.type
  let mut i := 0
  let mut out := #[]
  repeat
    match t with
    | .forallE n _ b _ =>
      if i ≥ cv.numParams then
        out := out.push (if n.hasMacroScopes || n.isInternal then toString (i - cv.numParams)
                         else n.toString)
      t := b
      i := i + 1
    | _ => break
  return out

private partial def elements (e : Expr) (acc : Array Expr) : MetaM (Array Expr × Bool) := do
  if acc.size ≥ partLimit then return (acc, true)
  let e ← whnf e
  if e.isAppOfArity ``List.cons 3 then elements e.appArg! (acc.push e.appFn!.appArg!)
  else return (acc, false)

/-- What `e` is, its parts by name, and whether more parts exist. -/
private def partsOf (e : Expr) : MetaM (String × Array (String × Expr) × Bool) := do
  let e ← whnf e
  let ty ← whnf (← inferType e)
  let indexed (kind : String) (list : Expr) := do
    let (es, more) ← elements list #[]
    return (s!"{kind} of {es.size}{if more then " and more" else ""}",
            es.mapIdx fun i x => (toString i, x), more)
  if ty.isAppOf ``List then return ← indexed "list" e
  if ty.isAppOf ``Array && e.isAppOfArity ``Array.mk 2 then return ← indexed "array" e.appArg!
  if e.isLit then return ("literal", #[], false)
  if e.isLambda then return ("function", #[], false)
  if e.isSort || e.isForall then return ("type", #[], false)
  let env ← getEnv
  let some c := e.getAppFn.constName? | return ("", #[], false)
  let some (.ctorInfo cv) := env.find? c | return ("", #[], false)
  let args := e.getAppArgs.extract cv.numParams e.getAppArgs.size
  let names := fieldNames env cv
  return (c.toString, args.mapIdx fun i a => (names[i]?.getD (toString i), a), false)

def handle (p : Params) : RequestM (RequestTask Result) := do
  withWaitFindSnapAtPos p.position fun snap => do
    RequestM.runTermElabM snap do
      try
        let stx ← match Parser.runParserCategory (← getEnv) `term p.text with
          | .ok s => pure s
          | .error m => throwError m
        let e ← Term.elabTerm stx none
        Term.synthesizeSyntheticMVarsNoPostponing
        -- Elaboration recovers from an error with `sorry` and only logs it.
        let errors := (← Core.getMessageLog).toList.filter (·.severity == .error)
        if let some m := errors.head? then throwError (← m.data.toString)
        let mut e ← instantiateMVars e
        for i in p.path do
          let (_, ps, _) ← partsOf e
          let some (_, part) := ps[i]? | throwError "There is no part {i} here"
          e := part
        let (kind, ps, more) ← partsOf e
        let shown (x : Expr) : MetaM String := do return (← ppExpr (← normal x)).pretty 100
        let parts ← ps.mapM fun (name, x) => do
          return { name, type := oneLine (← ppExpr (← inferType x)).pretty
                   value := oneLine (← shown x) : Part }
        return { ok := true, message := "", type := (← ppExpr (← inferType e)).pretty 100
                 value := ← shown e, kind, parts, more }
      catch ex =>
        return { ok := false, message := ← ex.toMessageData.toString, type := "", value := ""
                 kind := "", parts := #[], more := false }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.inspect Params Result handle

end Slender.Server.Inspect
