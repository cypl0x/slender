-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Speculative elaboration: what happens to a command if the text were edited?

The state before each command is stored in its snapshot, so a candidate edit is checked by
parsing and elaborating only the commands it touches, from that state, on a patched copy
of the text. Nothing leaks into the real document.
-/
import Lean.Server.Snapshots
import Lean.Elab.Frontend

namespace Slender.Server.Verify
open Lean Elab Server

structure Verdict where
  errors : Nat := 0
  sorries : Nat := 0
  infos : Array String := #[]
  errorTexts : Array String := #[]

def Verdict.clean (v : Verdict) : Bool := v.errors == 0 && v.sorries == 0

/--
What a tactic suggests in an info message, in one line. In text Lean marks a suggestion with
`[apply]`, which is meant for the reader and is not Lean.
-/
def Verdict.suggestion? (v : Verdict) : Option String :=
  v.infos.findSome? fun i =>
    (i.splitOn "Try this:")[1]? |>.map fun s =>
      let words := (s.split Char.isWhitespace).toList.map (·.toString) |>.filter (!·.isEmpty)
      " ".intercalate (words.filter (· != "[apply]"))

/--
Runs commands until parsing passes `stop`, gathering the messages of each. The log of the final
state is not enough: it holds what the last command said, and a parse error makes the parser
recover into a following command, which would hide the error of the text under test.
-/
private partial def loop (stop : String.Pos.Raw) (gathered : IO.Ref (Array Message)) :
    Frontend.FrontendM Unit := do
  let done ← Frontend.processCommand
  let log := (← Frontend.getCommandState).messages
  gathered.modify (· ++ log.toArray)
  Frontend.setMessages {}
  let pos := (← get).parserState.pos
  if !done && pos < stop then loop stop gathered

private def tally (log : Array Message) : IO Verdict := do
  let mut v : Verdict := {}
  for m in log do
    let text ← m.data.toString
    match m.severity with
    | .error => v := { v with errors := v.errors + 1, errorTexts := v.errorTexts.push text }
    | .warning =>
      if text.contains "sorry" then v := { v with sorries := v.sorries + 1 }
    | .information => v := { v with infos := v.infos.push text }
  return v

/-- The messages of elaborating `text` from `before` until parsing passes `stop`. -/
def messages (before : Snapshots.Snapshot) (text fileName : String) (stop : String.Pos.Raw)
    (options : Options → Options := id) : IO (Array Message) := do
  let inputCtx := Parser.mkInputContext text fileName
  -- Theorem bodies must finish here, not in a background task, for errors to count.
  -- The heartbeat limit bounds what a speculative search may cost.
  let scopes := before.cmdState.scopes.modifyHead fun s =>
    { s with opts := options <| (Elab.async.set s.opts false).insert `maxHeartbeats (.ofNat 20000) }
  let commandState := { before.cmdState with messages := {}, scopes, infoState := { enabled := false } }
  let state : Frontend.State :=
    { commandState, parserState := before.mpState, cmdPos := before.mpState.pos }
  let gathered ← IO.mkRef #[]
  discard <| ((loop stop gathered).run { inputCtx }).run state
  gathered.get

/-- Elaborates `text` from the state in `before` until parsing passes `stop`. -/
def check (before : Snapshots.Snapshot) (text fileName : String) (stop : String.Pos.Raw) :
    IO Verdict := do
  tally (← messages before text fileName stop)

end Slender.Server.Verify
