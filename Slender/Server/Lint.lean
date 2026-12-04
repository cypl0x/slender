-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Linters of the environment, as Batteries' `#lint` runs them, without Batteries.

These look at the declarations a file adds, after elaboration, where Lean's own linters look
at syntax: an argument no body or later type uses, a definition that states a proposition and
so should be a theorem, a public definition without documentation, a name that repeats its
namespace. Only what the file itself declares is looked at, and nothing a command generated.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.DeclarationRange
import Lean.DocString
import Lean.Meta.Instances
import Lean.Structure

namespace Slender.Server.Lint
open Lean Server RequestM Meta

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Finding where
  name : String
  /-- The line of the declaration, counted from 0. -/
  line : Nat
  character : Nat
  /-- Which linter speaks: `unused argument`, `definition of a proposition`, `no documentation`,
  `repeated namespace`. -/
  kind : String
  message : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- The arguments of `c` that neither its body nor a later type nor its result mentions. -/
private def unusedArguments (c : ConstantInfo) : MetaM (Array String) := do
  -- The proof of a theorem counts as its body; an opaque definition shows none.
  let some value := (match c with
    | .defnInfo d => some d.value
    | .thmInfo t => some t.value
    | _ => none) | return #[]
  forallTelescope c.type fun args result => do
    let body := (value.beta args).headBeta
    let mut out := #[]
    for h : i in [0:args.size] do
      let arg := args[i].fvarId!
      let decl ← arg.getDecl
      let name := decl.userName
      -- Unnamed and underscored arguments are unused on purpose; instances work unseen.
      if name.hasMacroScopes || name.isInternal || name.toString.startsWith "_"
          || decl.binderInfo.isInstImplicit then continue
      if body.containsFVar arg || result.containsFVar arg then continue
      let mut later := false
      for b in args.extract (i + 1) args.size do
        if (← b.fvarId!.getDecl).type.containsFVar arg then later := true
      unless later do out := out.push name.toString
    return out

private def repeats : Name → Bool
  | .str (.str p a) b => a == b || repeats (.str p a)
  | .str p _ => repeats p
  | .num p _ => repeats p
  | .anonymous => false

private def findings (n : Name) (c : ConstantInfo) : MetaM (Array (String × String)) := do
  let env ← getEnv
  let mut out := #[]
  let unused ← try unusedArguments c catch _ => pure #[]
  for a in unused do
    out := out.push ("unused argument", s!"{a} is used neither in the body nor in a later type")
  let isInst := isInstanceCore env n
  if let .defnInfo _ := c then
    if !isInst && (← try isProp c.type catch _ => pure false) then
      out := out.push ("definition of a proposition",
        "its type is a proposition: a theorem says so, and is not unfolded")
  let documented := (← findDocString? env n).isSome
  let wantsDoc := match c with
    | .defnInfo _ | .inductInfo _ | .opaqueInfo _ | .axiomInfo _ => !isInst
    | _ => false
  if wantsDoc && !documented && !isPrivateName n then
    out := out.push ("no documentation", "a public declaration without a docstring")
  if repeats (privateToUserName n) then
    out := out.push ("repeated namespace", "a part of the name stands twice in a row")
  return out

def handle (p : Params) : RequestM (RequestTask (Array Finding)) := do
  let doc ← readDoc
  withWaitFindSnapAtPos p.position fun snap => do
    let (snaps, _) := doc.cmdSnaps.waitAll.get
    RequestM.runCoreM (snaps.getLast?.getD snap) <| MetaM.run' do
      let env ← getEnv
      let mut out : Array Finding := #[]
      for (n, c) in env.constants.map₂.toList do
        if n.isInternalDetail || n.hasMacroScopes then continue
        -- What a command generated has no place of its own in the file.
        let some ranges ← findDeclarationRanges? n | continue
        if isAuxRecursor env n || isNoConfusion env n || c.isCtor
            || (env.getProjectionFnInfo? n).isSome then continue
        for (kind, message) in ← findings n c do
          out := out.push { name := (privateToUserName n).toString
                            line := ranges.selectionRange.pos.line - 1
                            character := ranges.selectionRange.pos.column, kind, message }
      return out.qsort fun a b => a.line < b.line || (a.line == b.line && a.kind < b.kind)

builtin_initialize
  registerBuiltinRpcProcedure `Slender.lint Params (Array Finding) handle

end Slender.Server.Lint
