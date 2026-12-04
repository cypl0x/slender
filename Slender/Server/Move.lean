-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
The neighbours of the piece of syntax at a position, for moving it among them.

A piece that can move is one of several in a row: a tactic among the tactics of a block, an
alternative of a match, an argument, a field, a declaration among the commands of the file.
Lean's parser keeps such rows as lists, so the piece at a position is the innermost list
element around it, and its neighbours are the elements beside it. Separators stay where they
are: only the elements change places.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests

namespace Slender.Server.Move
open Lean Server RequestM

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Result where
  current : Lsp.Range
  previous : Option Lsp.Range
  next : Option Lsp.Range
  deriving FromJson, ToJson, RpcEncodable

private def covers (pos : String.Pos.Raw) (s : Syntax) : Bool :=
  s.getRange?.any fun r => r.start ≤ pos && pos ≤ r.stop

/-- The elements of a list node: what is not a separator and stands in the text. -/
private def elements (list : Syntax) : Array Syntax :=
  list.getArgs.filter fun s => !s.isAtom && s.getRange?.isSome

/-- The innermost row of two or more around `pos`, with the index of the element there. -/
private def row (stx : Syntax) (pos : String.Pos.Raw) : Option (Array Syntax × Nat) := do
  let stack ← stx.findStack? (covers pos)
  stack.findSome? fun (node, _) => do
    guard (node.isOfKind nullKind)
    let es := elements node
    guard (es.size ≥ 2)
    let i ← es.findIdx? (covers pos)
    return (es, i)

def handle (p : Params) : RequestM (RequestTask (Option Result)) := do
  let doc ← readDoc
  let text := doc.meta.text
  let pos := text.lspPosToUtf8Pos p.position
  withWaitFindSnapAtPos p.position fun snap => do
    let range (s : Syntax) : Option Lsp.Range :=
      s.getRange?.map fun r => ⟨text.utf8PosToLspPos r.start, text.utf8PosToLspPos r.stop⟩
    let answer (es : Array Syntax) (i : Nat) : Option Result := do
      let current ← range (← es[i]?)
      return { current, previous := if i == 0 then none else es[i - 1]?.bind range
               next := es[i + 1]?.bind range }
    if let some (es, i) := row snap.stx pos then
      return answer es i
    -- No row inside the command: the command itself moves among the commands of the file.
    let (snaps, _) := doc.cmdSnaps.waitAll.get
    let commands := (snaps.toArray.map (·.stx)).filter (·.getRange?.isSome)
    let some i := commands.findIdx? (covers pos) | return none
    return answer commands i

builtin_initialize
  registerBuiltinRpcProcedure `Slender.siblings Params (Option Result) handle

end Slender.Server.Move
