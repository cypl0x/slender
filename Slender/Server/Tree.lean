-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
The shape of a proof: every tactic with the goals it found and left, from the info tree.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests

namespace Slender.Server.Tree
open Lean Server RequestM Elab

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Step where
  depth : Nat
  text : String
  line : Nat
  character : Nat
  endLine : Nat
  goalsBefore : Nat
  goalsAfter : Nat
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Tactic blocks and sequences only group other tactics. -/
private def isGrouping (k : SyntaxNodeKind) : Bool :=
  k == nullKind || k == ``Lean.Parser.Tactic.tacticSeq
    || k == ``Lean.Parser.Tactic.tacticSeq1Indented
    || k == ``Lean.Parser.Tactic.tacticSeqBracketed
    || k == ``Lean.Parser.Term.byTactic

private def firstLine (s : String) : String :=
  ((s.splitOn "\n").headD "").trimAscii.toString

partial def walk (text : FileMap) (depth : Nat) (t : InfoTree) (acc : Array Step) :
    Array Step :=
  match t with
  | .context _ t => walk text depth t acc
  | .hole _ => acc
  | .node i cs =>
    let shown? : Option Step := do
      let .ofTacticInfo ti := i | none
      if isGrouping ti.stx.getKind then none
      let r ← ti.stx.getRange? (canonicalOnly := true)
      let pos := text.utf8PosToLspPos r.start
      -- The bullet alone is reported as a step of its own.
      if r.start.extract text.source r.stop == "·" then none
      return { depth, line := pos.line, character := pos.character
               endLine := (text.utf8PosToLspPos r.stop).line
               text := firstLine (r.start.extract text.source r.stop)
               goalsBefore := ti.goalsBefore.length, goalsAfter := ti.goalsAfter.length }
    match shown? with
    | some s => cs.foldl (fun acc c => walk text (depth + 1) c acc) (acc.push s)
    | none => cs.foldl (fun acc c => walk text depth c acc) acc

def handle (p : Params) : RequestM (RequestTask (Array Step)) := do
  let doc ← readDoc
  withWaitFindSnapAtPos p.position fun snap =>
    return walk doc.meta.text 0 snap.infoTree #[]

builtin_initialize
  registerBuiltinRpcProcedure `Slender.proofTree Params (Array Step) handle

end Slender.Server.Tree
