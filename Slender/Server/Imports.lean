-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
What each import of a file is there for.

An import is needed when the file uses something a module defines: a constant in a statement or
a proof, an instance elaboration found, the syntax of a notation or a tactic, or the elaborator
behind it. All of that is in what elaboration left: the constants of the file and its info
trees. `lake shake` answers the same from `.olean` files, but only for files of the module
system and only once they are built; this works on the text as it stands in the editor.

What it cannot see is named and not guessed at: an import that only serves an `example`
through an instance, a deriving handler, or an option leaves no trace here. So the verdict is
"no use found", never "unused", and nothing is removed without the reader.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Util.FoldConsts

namespace Slender.Server.Imports
open Lean Server RequestM Elab

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure ImportUse where
  module : String
  /--
  `used`: the file uses what this module defines. `beneath`: it uses only modules this one
  imports, and no other import of the file leads to them. `covered`: other imports of the file
  lead to everything it is used for. `unused`: no use found.
  -/
  status : String
  /-- How many things of the module, or beneath it, the file uses. -/
  uses : Nat
  /-- A few of them. -/
  examples : Array String
  /-- For `beneath` and `covered`: the modules that hold what is used. -/
  beneath : Array String
  /-- For `covered`: the other imports of the file that lead to those modules too. -/
  through : Array String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

private partial def kinds (stx : Syntax) (acc : NameSet) : NameSet :=
  match stx with
  | .node _ k args => args.foldl (fun a s => kinds s a) (acc.insert k)
  | _ => acc

/--
The names an info tree shows in use, in two sets: constants in terms, and syntax with the
elaborators behind it.
-/
private partial def fromTree (t : InfoTree) (acc : NameSet × NameSet) : NameSet × NameSet :=
  match t with
  | .context _ t => fromTree t acc
  | .hole _ => acc
  | .node i cs =>
    let (terms, syn) := acc
    let acc := match i with
      | .ofTermInfo ti =>
        let syn := syn.insert ti.elaborator
        match ti.expr.consumeMData.getAppFn.constName? with
        | some c => (terms.insert c, syn)
        | none => (terms, syn)
      | .ofTacticInfo ti => (terms, syn.insert ti.elaborator)
      | .ofCommandInfo ci => (terms, syn.insert ci.elaborator)
      | .ofMacroExpansionInfo m => (terms, kinds m.output syn)
      | .ofFieldInfo fi => (terms.insert fi.projName, syn)
      | _ => acc
    cs.foldl (fun a c => fromTree c a) acc

/-- The modules reachable from module `start`, itself included. -/
private def closure (env : Environment) (start : Nat) : Array Bool := Id.run do
  let n := env.header.moduleNames.size
  let mut seen := Array.replicate n false
  let mut queue := #[start]
  seen := seen.set! start true
  let mut i := 0
  while i < queue.size do
    let m := queue[i]!
    i := i + 1
    for imp in env.header.moduleData[m]!.imports do
      if let some idx := env.getModuleIdx? imp.module then
        unless seen[idx.toNat]! do
          seen := seen.set! idx.toNat true
          queue := queue.push idx.toNat
  return seen

def handle (p : Params) : RequestM (RequestTask (Array ImportUse)) := do
  let doc ← readDoc
  withWaitFindSnapAtPos p.position fun _ => do
    let (snaps, _) := doc.cmdSnaps.waitAll.get
    let some last := snaps.getLast? | return #[]
    let env := last.env
    -- Everything the file names: in its syntax, in what elaboration recorded, and in the
    -- statements and proofs that came out.
    let mut used : NameSet := {}
    let mut syn : NameSet := {}
    for s in snaps do
      (used, syn) := fromTree s.infoTree (used, kinds s.stx syn)
    used := env.constants.map₂.foldl (init := used) fun acc _ c => acc ++ c.getUsedConstantsAsSet
    -- The syntax and elaborators of Lean itself are built into the binary: `omega` and `def`
    -- work without an import, so using them is no use of one.
    for n in syn do
      let core := match env.getModuleIdxFor? n with
        | some idx => [`Lean, `Init].contains env.header.moduleNames[idx.toNat]!.getRoot
        | none => true
      unless core do used := used.insert n
    -- Per module: how much of it is used, and a few names.
    let mut perModule : Std.HashMap Nat (Nat × Array Name) := {}
    for n in used do
      if let some idx := env.getModuleIdxFor? n then
        let (count, names) := perModule.getD idx.toNat (0, #[])
        perModule := perModule.insert idx.toNat
          (count + 1, if names.size < 3 && !n.isInternalDetail then names.push n else names)
    let direct := env.header.imports.filterMap fun i =>
      (env.getModuleIdx? i.module).map fun idx => (i.module, idx.toNat)
    let reach := direct.map fun (_, idx) => closure env idx
    -- What every file has without asking is no reason for an import.
    let base := match env.getModuleIdx? `Init with
      | some i => closure env i.toNat
      | none => Array.replicate env.header.moduleNames.size false
    let mut out := #[]
    for (name, idx) in direct, mine in reach do
      let beneath := perModule.toArray.filter fun (m, _) =>
        m != idx && mine[m]! && (!base[m]! || base[idx]!)
      -- Modules only this import leads to.
      let only := beneath.filter fun (m, _) => (reach.filter (·[m]!)).size == 1
      let names (ms : Array (Nat × Nat × Array Name)) :=
        ((ms.map fun (m, _) => env.header.moduleNames[m]!.toString).qsort (· < ·)).extract 0 5
      let total (ms : Array (Nat × Nat × Array Name)) := ms.foldl (fun a (_, c, _) => a + c) 0
      let some_ (ms : Array (Nat × Nat × Array Name)) :=
        ((ms.flatMap fun (_, _, ns) => ns).map toString).extract 0 3
      let use : ImportUse := match perModule[idx]? with
        | some (count, ns) =>
          { module := name.toString, status := "used", uses := count
            examples := ns.map toString, beneath := #[], through := #[] }
        | none =>
          if !only.isEmpty then
            { module := name.toString, status := "beneath", uses := total only
              examples := some_ only, beneath := names only, through := #[] }
          else if !beneath.isEmpty then
            { module := name.toString, status := "covered", uses := total beneath
              examples := some_ beneath, beneath := names beneath
              through := (direct.zip reach).filterMap fun ((other, o), r) =>
                if o != idx && beneath.any (fun (m, _) => r[m]!) then some other.toString
                else none }
          else
            { module := name.toString, status := "unused", uses := 0, examples := #[]
              beneath := #[], through := #[] }
      out := out.push use
    return out

builtin_initialize
  registerBuiltinRpcProcedure `Slender.imports Params (Array ImportUse) handle

end Slender.Server.Imports
