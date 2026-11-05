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

private partial def loop (stop : String.Pos.Raw) : Frontend.FrontendM Unit := do
  let done ← Frontend.processCommand
  let pos := (← get).parserState.pos
  if !done && pos < stop then loop stop

private def tally (log : MessageLog) : IO Verdict := do
  let mut v : Verdict := {}
  for m in log.toList do
    let text ← m.data.toString
    match m.severity with
    | .error => v := { v with errors := v.errors + 1, errorTexts := v.errorTexts.push text }
    | .warning =>
      if text.contains "sorry" then v := { v with sorries := v.sorries + 1 }
    | .information => v := { v with infos := v.infos.push text }
  return v

/-- Elaborates `text` from the state in `before` until parsing passes `stop`. -/
def check (before : Snapshots.Snapshot) (text fileName : String) (stop : String.Pos.Raw) :
    IO Verdict := do
  let inputCtx := Parser.mkInputContext text fileName
  -- Theorem bodies must finish here, not in a background task, for errors to count.
  -- The heartbeat limit bounds what a speculative search may cost.
  let scopes := before.cmdState.scopes.modifyHead fun s =>
    { s with opts := (Elab.async.set s.opts false).insert `maxHeartbeats (.ofNat 20000) }
  let commandState := { before.cmdState with messages := {}, scopes, infoState := { enabled := false } }
  let state : Frontend.State :=
    { commandState, parserState := before.mpState, cmdPos := before.mpState.pos }
  let (_, final) ← ((loop stop).run { inputCtx }).run state
  tally final.commandState.messages

end Slender.Server.Verify
