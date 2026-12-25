-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Proofs are checked in parallel, and an edit checks again only what it touches.

Each proof here sleeps, so that its time does not depend on how busy the machine is: what ran one
after the other takes at least the sum, and what was kept from before an edit takes none.
-/
import Slender.Mcp
open Slender.Mcp

/-- Four proofs with two steps each, the first of which takes `ms`; `last` ends the fourth. -/
def source (ms : Nat) (last : String) : String :=
  let proof (i : Nat) (final : String) :=
    s!"theorem t{i} : {i} = {i} ∧ True := by\n  nap {ms}\n  {final}\n\n"
  "import Lean\n\nelab \"nap \" n:num : tactic => IO.sleep n.getNat.toUInt32\n\n"
    ++ String.join ((List.range 3).map (proof · "exact ⟨rfl, trivial⟩")) ++ proof 3 last

def main : IO UInt32 := do
  IO.FS.createDirAll "build"
  let file := "build/parallel.lean"
  let nap := 1500
  let c ← connect ".lake/build/bin/slender"
  let failures ← IO.mkRef 0
  let errors : IO Nat := do
    let ds := (← c.diagnostics.get)[← uriOf file]?.getD #[]
    return (ds.filter fun d => (d.getObjValAs? Nat "severity").toOption == some 1).size
  -- Checks `text` and wants it done in `least` to `most` ms, with so many `errs`.
  let timed (label text : String) (least most errs : Nat) : IO Unit := do
    IO.FS.writeFile file text
    let start ← IO.monoMsNow
    discard <| c.sync file
    let took := (← IO.monoMsNow) - start
    let found ← errors
    let ok := least ≤ took && took < most && found == errs
    IO.println s!"{if ok then "✓" else "✗"} {label}: {took} ms (wanted {least} to {most}), {found} error(s)"
    unless ok do failures.modify (· + 1)
  -- Lean itself and its imports are loaded first, and that is not what is measured.
  timed "start" (source 0 "exact ⟨rfl, trivial⟩") 0 60000 0
  let all := 4 * nap
  timed "four proofs at once" (source nap "exact ⟨rfl, trivial⟩") nap (all * 2 / 3) 0
  timed "an edit after the nap of the last" (source nap "exact ⟨rfl, True.intro⟩") 0 nap 0
  timed "an error there" (source nap "exact ⟨rfl, 1⟩") 0 nap 1
  timed "and its repair" (source nap "exact ⟨rfl, trivial⟩") 0 nap 0
  -- The control: the same proofs, with Lean told to take one after the other.
  timed "one at a time" ((source nap "exact ⟨rfl, trivial⟩").replace "elab" "set_option Elab.async false\nelab")
    all 60000 0
  discard <| c.request "shutdown" .null
  c.notify "exit" .null
  return if (← failures.get) == 0 then 0 else 1
