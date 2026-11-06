-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Theorem search over the environment of the document, needing no index and no network.

Query terms are separated by commas. A term that names a constant must occur in the type or
the name of a hit, any other term must occur in the name. Notation hides constants: the type
of `Nat.add_comm` mentions `HAdd.hAdd`, not `Nat.add`, so the name has to count as well.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.PrettyPrinter

namespace Slender.Server.Query
open Lean Server RequestM

structure Params where
  query : String
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Hit where
  name : String
  type : String
  kind : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

private inductive Term where
  | inType (n : Name)
  | inName (s : String)

private def parseTerms (env : Environment) (q : String) : Array Term :=
  (q.splitOn ",").toArray.filterMap fun t =>
    let t := t.trimAscii.toString
    if t.isEmpty then none
    else
      let n := t.toName
      if env.contains n then some (.inType n) else some (.inName t.toLower)

private def mentions (e : Expr) (n : Name) : Bool :=
  (e.find? fun x => x.isConstOf n).isSome

private def nameHas (name sub : String) : Bool :=
  (name.toLower.find? sub).isSome

private def kindOf : ConstantInfo → String
  | .thmInfo _ => "theorem"
  | .axiomInfo _ => "axiom"
  | .defnInfo _ => "def"
  | .inductInfo _ => "inductive"
  | .ctorInfo _ => "ctor"
  | .opaqueInfo _ => "opaque"
  | _ => "other"

/-- Names matching all terms, shortest first, at most `limit`. -/
def search (env : Environment) (q : String) (limit := 60) : Array (Name × ConstantInfo) := Id.run do
  let terms := parseTerms env q
  if terms.isEmpty then return #[]
  let matches? (n : Name) (c : ConstantInfo) : Bool :=
    !n.isInternal && terms.all fun
      | .inType t => mentions c.type t || nameHas n.toString t.toString.toLower
      | .inName s => nameHas n.toString s
  let mut hits : Array (Name × ConstantInfo) := #[]
  for (n, c) in env.constants.map₁.toList do
    if matches? n c then hits := hits.push (n, c)
  for (n, c) in env.constants.map₂.toList do
    if matches? n c then hits := hits.push (n, c)
  let sorted := hits.qsort fun a b => a.1.toString.length < b.1.toString.length
  return sorted.extract 0 limit

def handle (p : Params) : RequestM (RequestTask (Array Hit)) := do
  withWaitFindSnapAtPos p.position fun snap => do
    let found := search snap.env p.query
    RequestM.runTermElabM snap do
      found.mapM fun (n, c) => do
        let ty ← Lean.PrettyPrinter.ppExpr c.type
        return { name := n.toString, type := ty.pretty, kind := kindOf c }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.query Params (Array Hit) handle

end Slender.Server.Query
