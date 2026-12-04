-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Everything about one constant in one answer, as helpful.el gives it for Emacs Lisp: what it is,
its signature and documentation, where it is written, its constructors or fields, the instances
of a class, the axioms it rests on, and who uses it in this file.

The client draws a buffer from it, or just the source under the line as a peek.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.Utils
import Lean.PrettyPrinter
import Lean.Meta.Instances
import Lean.Util.CollectAxioms
import Lean.Structure
import Lean.DeclarationRange
import Lean.DocString

namespace Slender.Server.Describe
open Lean Server RequestM Elab Meta

structure Params where
  position : Lsp.Position
  /-- A name to describe instead of what stands at the position; resolved as if written there. -/
  name : String := ""
  deriving FromJson, ToJson, RpcEncodable

structure Result where
  name : String
  kind : String
  signature : String
  doc : String
  /-- The module the constant comes from; empty for this file. -/
  module : String
  /-- The file of its source; empty when there is none to read. -/
  uri : String
  /-- First and last line of the declaration, counted from 0; `endLine < line` when unknown. -/
  line : Nat
  endLine : Nat
  ctors : Array String
  fields : Array String
  instances : Array String
  /-- How many instances there are; `instances` holds the first few. -/
  instanceCount : Nat
  axioms : Array String
  usedBy : Array String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- How many instances of a class are listed. `Add` has hundreds in Mathlib. -/
private def instanceLimit := 40

private def kindOf (env : Environment) (n : Name) (c : ConstantInfo) : String :=
  if isClass env n then "class"
  else if isStructure env n then "structure"
  else if isInstanceCore env n then "instance"
  else match c with
    | .thmInfo _ => "theorem"
    | .defnInfo _ => "def"
    | .opaqueInfo _ => "opaque"
    | .axiomInfo _ => "axiom"
    | .inductInfo _ => "inductive"
    | .ctorInfo _ => "constructor"
    | .recInfo _ => "recursor"
    | .quotInfo _ => "quotient"

/-- The constant an info node stands for, if it stands for one. -/
private def constOf : Info → Option Name
  | .ofTermInfo ti => ti.expr.consumeMData.getAppFn.constName?
  | .ofFieldInfo fi => some fi.projName
  | _ => none

private def signatureOf (n : Name) : MetaM String := do
  try return (← PrettyPrinter.ppSignature n).fmt.pretty 100
  catch _ => return n.toString

private def fieldsOf (env : Environment) (n : Name) : MetaM (Array String) := do
  unless isStructure env n do return #[]
  (getStructureFields env n).filterMapM fun f => do
    let some proj := getProjFnForField? env n f | return none
    let some c := env.find? proj | return none
    let ty ← forallTelescope c.type fun _ body => do return (← ppExpr body).pretty 100
    return some s!"{f} : {ty}"

private def instancesOf (env : Environment) (n : Name) : Array Name :=
  if !isClass env n then #[] else
  (instanceExtension.getState env).instanceNames.foldl (init := #[]) fun (acc : Array Name) name (entry : InstanceEntry) =>
    match entry.keys[0]? with
    | some (DiscrTree.Key.const c _) => if c == n then acc.push name else acc
    | _ => acc

private def describe (uri : Lsp.DocumentUri) (n : Name) : MetaM (Option Result) := do
  let env ← getEnv
  let some c := env.find? n | return none
  let (module, uri) ← match env.getModuleIdxFor? n with
    | some idx =>
      let m := env.header.moduleNames[idx.toNat]!
      pure (m.toString, (← documentUriFromModule? m).getD "")
    | none => pure ("", uri)
  let (line, endLine) ← match ← findDeclarationRanges? n with
    | some r => pure (r.range.pos.line - 1, r.range.endPos.line - 1)
    | none => pure (1, 0)
  let ctors ← match c with
    | .inductInfo i => if isStructure env n then pure #[] else i.ctors.toArray.mapM signatureOf
    | _ => pure #[]
  let insts := (instancesOf env n).qsort (·.toString < ·.toString)
  let axioms ← try collectAxioms n catch _ => pure #[]
  let usedBy := env.constants.map₂.foldl (init := #[]) fun acc m d =>
    if m != n && !m.isInternalDetail && d.getUsedConstantsAsSet.contains n then acc.push m.toString
    else acc
  return some {
    name := n.toString, kind := kindOf env n c, signature := ← signatureOf n
    doc := (← findDocString? env n).getD "", module, uri, line, endLine, ctors
    fields := ← fieldsOf env n
    instances := (insts.extract 0 instanceLimit).map toString, instanceCount := insts.size
    axioms := (axioms.map toString).qsort (· < ·), usedBy := usedBy.qsort (· < ·) }

def handle (p : Params) : RequestM (RequestTask (Option Result)) := do
  let doc ← readDoc
  let pos := doc.meta.text.lspPosToUtf8Pos p.position
  withWaitFindSnapAtPos p.position fun snap => do
    if p.name.isEmpty then
      let some found := snap.infoTree.hoverableInfoAtM? (m := Id) pos (includeStop := true)
        | return none
      let some n := constOf found.info | return none
      found.ctx.runMetaM {} (describe doc.meta.uri n)
    else
      RequestM.runCoreM snap <| MetaM.run' do
        let id := p.name.toName
        let n ← try realizeGlobalConstNoOverloadCore id catch _ => pure id
        describe doc.meta.uri n

builtin_initialize
  registerBuiltinRpcProcedure `Slender.describe Params (Option Result) handle

end Slender.Server.Describe
