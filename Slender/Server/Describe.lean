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
  (instanceExtension.getState env).instanceNames.toList.foldl (init := #[]) fun (acc : Array Name) ((name, entry) : Name × InstanceEntry) =>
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

/-! ## Namespace browser: what a namespace holds, as agda2-mode shows a module's contents -/

structure BrowseParams where
  position : Lsp.Position
  /-- The namespace; empty for the one the position is in. -/
  name : String := ""
  deriving FromJson, ToJson, RpcEncodable

structure Member where
  name : String
  kind : String
  type : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure BrowseResult where
  ns : String
  namespaces : Array String
  members : Array Member
  /-- How many members there are; `members` holds the first few thousand. -/
  total : Nat
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- How many members are sent. `Nat` has thousands with Mathlib; each is printed. -/
private def memberLimit := 3000

private def contents (env : Environment) (ns : Name) : Array Name × Array Name :=
  let (members, spaces) := env.constants.fold (init := (#[], ({} : NameSet))) fun (ms, ss) n _ =>
    if n.isInternalDetail || isPrivateName n || n.hasMacroScopes then (ms, ss) else
    let ms := if n.getPrefix == ns && !n.isAnonymous then ms.push n else ms
    -- Every prefix under `ns` that has something below it is a namespace to go into.
    let ss := Id.run do
      let mut q := n.getPrefix
      let mut ss := ss
      while !q.isAnonymous do
        if q.getPrefix == ns then ss := ss.insert q
        q := q.getPrefix
      return ss
    (ms, ss)
  (members.qsort (·.toString < ·.toString), spaces.toArray.qsort (·.toString < ·.toString))

def handleBrowse (p : BrowseParams) : RequestM (RequestTask BrowseResult) := do
  withWaitFindSnapAtPos p.position fun snap => do
    RequestM.runCoreM snap <| MetaM.run' do
      let env ← getEnv
      let cur ← getCurrNamespace
      let given := p.name.toName
      -- As written, or under the namespace the position is in.
      let candidates :=
        if p.name.isEmpty then [cur]
        else if p.name == "_root_" then [.anonymous]
        else [given, cur ++ given]
      let mut ns := candidates.head!
      let mut found := contents env ns
      for c in candidates do
        let r := contents env c
        if !r.1.isEmpty || !r.2.isEmpty then
          ns := c
          found := r
          break
      let (members, spaces) := found
      let shown ← (members.extract 0 memberLimit).mapM fun n => do
        let some c := env.find? n | return { name := n.toString, kind := "", type := "" : Member }
        let type ← try pure ((← ppExpr c.type).pretty 100) catch _ => pure ""
        return { name := n.toString, kind := kindOf env n c
                 type := (type.splitOn "\n").head!.trimAscii.toString }
      return { ns := ns.toString, namespaces := spaces.map toString, members := shown
               total := members.size }

/-! ## Why a name is in scope: what the written name stands for, and how it got here -/

structure ScopeResult where
  name : String
  /-- The name as written; empty when the position holds no identifier. -/
  written : String
  /-- What lets the written name stand for the full one: `open Nat`, `namespace Nat`, or empty. -/
  via : String
  /-- The module of the constant; empty for this file. -/
  module : String
  /-- The imports from this file down to that module, the file's own import first. -/
  chain : Array String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- The shortest chain of imports from the file to `target`. -/
private def importChain (env : Environment) (target : Name) : Array Name := Id.run do
  let direct := env.header.imports.map (·.module)
  let mut parent : Std.HashMap Name Name := {}
  let mut queue := direct
  let mut seen : NameSet := direct.foldl (·.insert ·) {}
  let mut i := 0
  let mut hit := false
  while i < queue.size do
    let m := queue[i]!
    i := i + 1
    if m == target then
      hit := true
      break
    if let some idx := env.getModuleIdx? m then
      for imp in env.header.moduleData[idx.toNat]!.imports do
        unless seen.contains imp.module do
          seen := seen.insert imp.module
          parent := parent.insert imp.module m
          queue := queue.push imp.module
  if !hit then return #[]
  let mut chain := #[target]
  let mut m := target
  while true do
    match parent[m]? with
    | some up =>
      chain := chain.push up
      m := up
    | none => break
  return chain.reverse

private def viaOf (ci : ContextInfo) (written full : Name) : String := Id.run do
  if written == full then return ""
  -- The namespace the position is in, and each one around it.
  let mut ns := ci.currNamespace
  while !ns.isAnonymous do
    if ns ++ written == full then return s!"namespace {ns}"
    ns := ns.getPrefix
  for d in ci.openDecls do
    match d with
    | .simple o except =>
      if o ++ written == full && !except.contains written then return s!"open {o}"
    | .explicit id decl =>
      if id == written && decl == full then return s!"open {decl.getPrefix} ({id})"
  return ""

def handleScope (p : Params) : RequestM (RequestTask (Option ScopeResult)) := do
  let doc ← readDoc
  let pos := doc.meta.text.lspPosToUtf8Pos p.position
  withWaitFindSnapAtPos p.position fun snap => do
    let some found := snap.infoTree.hoverableInfoAtM? (m := Id) pos (includeStop := true)
      | return none
    let some n := constOf found.info | return none
    let env := found.ctx.env
    let written := match found.info with
      | .ofTermInfo ti => if ti.stx.isIdent then ti.stx.getId.eraseMacroScopes else .anonymous
      | _ => .anonymous
    let module := (env.getModuleIdxFor? n).map fun idx => env.header.moduleNames[idx.toNat]!
    return some {
      name := n.toString
      written := if written.isAnonymous then "" else written.toString
      via := if written.isAnonymous then "" else viaOf found.ctx written n
      module := (module.map toString).getD ""
      chain := match module with
        | some m => (importChain env m).map toString
        | none => #[] }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.describe Params (Option Result) handle
  registerBuiltinRpcProcedure `Slender.browse BrowseParams BrowseResult handleBrowse
  registerBuiltinRpcProcedure `Slender.scope Params (Option ScopeResult) handleScope

end Slender.Server.Describe
