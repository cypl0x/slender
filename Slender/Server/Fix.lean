-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Fixes that were proven to work before anyone sees them.

Candidates come from the diagnostics at the cursor. Each one is applied to a copy of the
text and elaborated with `Verify.check`. Only candidates leaving the command free of errors
and of `sorry` become code actions.
-/
import Lean.Server.CodeActions.Basic
import Slender.Server.Verify
import Slender.Server.Distance

namespace Slender.Server.Fix
open Lean Lsp Server RequestM

/-- Tactics tried in place of `sorry` or after unsolved goals. Cheap ones first. -/
def tactics : Array String :=
  #["rfl", "trivial", "simp", "omega", "decide", "simp_all", "grind", "exact?"]

structure Candidate where
  title : String
  start : String.Pos.Raw
  stop : String.Pos.Raw
  newText : String
  /-- A repair of a name or of syntax may leave the `sorry`s the text already had: it is not
  there to finish the proof. Tactics that stand for a proof must leave none. -/
  repair : Bool := false

private def splice (src : String) (c : Candidate) : String :=
  (String.Pos.Raw.extract src 0 c.start) ++ c.newText ++
    (String.Pos.Raw.extract src c.stop ⟨src.utf8ByteSize⟩)

export Slender.Server.Distance (distance)

/-- Constants whose last name component is close to `name`, closest first. -/
def similarConstants (env : Environment) (name : String) (max := 6) : Array String := Id.run do
  let last := (name.splitOn ".").getLast!
  let limit := if last.length ≤ 3 then 1 else 2
  let mut hits : Array (Nat × String) := #[]
  for (n, _) in env.constants.map₁.toList do
    if n.isInternal then continue
    if let .str _ s := n then
      let d := distance last s limit
      -- Distance 0 is the right name in a namespace the file has not opened.
      if d ≤ limit && n.toString != name then hits := hits.push (d, n.toString)
  for (n, _) in env.constants.map₂.toList do
    if let .str _ s := n then
      let d := distance last s limit
      if d ≤ limit && n.toString != name then hits := hits.push (d, n.toString)
  let sorted := hits.qsort fun a b => a.1 < b.1 || (a.1 == b.1 && a.2.length < b.2.length)
  return (sorted.extract 0 max).map (·.2)

private def unknownIdent? (msg : String) : Option String :=
  match msg.splitOn "`" with
  | _ :: name :: _ =>
    if msg.startsWith "Unknown identifier" || msg.startsWith "unknown identifier"
        || msg.startsWith "Unknown constant" then some name else none
  | _ => none

/-- The tokens a parse error lists: `unexpected x; expected ':=', 'where' or '|'`. -/
def expectedTokens (msg : String) : Array String :=
  match msg.splitOn "expected " with
  | _ :: _ :: _ =>
    let tail := (msg.splitOn "; expected ").getLast!
    let parts := tail.splitOn "'"
    -- Quoted tokens are the odd fields of the split.
    (parts.toArray.mapIdx (fun i p => (i, p))).filterMap fun (i, p) =>
      if i % 2 == 1 && !p.isEmpty then some p else none
  | _ => #[]

/--
The last ` = ` before `pos` on the lines of the same command. Lean's most common slip for people
coming from anywhere else: `def x : T = v`, which only fails at the end of the input.
-/
private def lastEquals? (src : String) (from_ pos : String.Pos.Raw) :
    Option (String.Pos.Raw × String.Pos.Raw) := Id.run do
  let text := String.Pos.Raw.extract src from_ pos
  let parts := text.splitOn " = "
  if parts.length < 2 then return none
  let before := " = ".intercalate parts.dropLast
  let s : String.Pos.Raw := ⟨from_.byteIdx + before.utf8ByteSize + 1⟩
  return some (s, ⟨s.byteIdx + 1⟩)

/-- Repairs for a parse error at `s`: each token it expected, and `=` for `:=`. -/
private def parseCandidates (src : String) (cmdStart s : String.Pos.Raw) (msg : String) :
    Array Candidate := Id.run do
  let tokens := expectedTokens msg
  let mut out : Array Candidate := #[]
  if tokens.contains ":=" then
    if let some (a, b) := lastEquals? src cmdStart s then
      out := out.push { title := "replace = with :=", start := a, stop := b, newText := ":=" }
  for t in tokens do
    out := out.push { title := s!"insert {t}", start := s, stop := s, newText := s!" {t}" }
  return out

/-- The `sorry` token touching `pos` in `src`, as a range. -/
private def sorryAt? (src : String) (pos : String.Pos.Raw) : Option (String.Pos.Raw × String.Pos.Raw) := Id.run do
  let word := "sorry"
  for back in [:6] do
    let s : String.Pos.Raw := ⟨pos.byteIdx - back⟩
    let e : String.Pos.Raw := ⟨s.byteIdx + word.utf8ByteSize⟩
    if String.Pos.Raw.extract src s e == word then return some (s, e)
    if s.byteIdx == 0 then break
  return none

private def candidatesFor (env : Environment) (text : FileMap) (p : CodeActionParams)
    (cmdStart : String.Pos.Raw) : IO (Array Candidate) := do
  let src := text.source
  let mut out : Array Candidate := #[]
  let pos := text.lspPosToUtf8Pos p.range.start
  if let some (s, e) := sorryAt? src pos then
    for t in tactics do
      out := out.push { title := t, start := s, stop := e, newText := t }
  for d in p.context.diagnostics do
    let s := text.lspPosToUtf8Pos d.range.start
    let e := text.lspPosToUtf8Pos d.range.end
    if let some name := unknownIdent? d.message then
      for c in similarConstants env name do
        out := out.push { title := c, start := s, stop := e, newText := c, repair := true }
    if (d.message.splitOn "expected ").length > 1 && d.message.startsWith "unexpected" then
      out := out ++ (parseCandidates src cmdStart s d.message).map ({ · with repair := true })
    if d.message.startsWith "unsolved goals" then
      let line := d.range.end.line
      let eol := text.lspPosToUtf8Pos ⟨line, 100000⟩
      let indent := d.range.start.character + 2
      let pad := String.ofList (List.replicate indent ' ')
      for t in tactics do
        out := out.push { title := s!"finish with {t}", start := eol, stop := eol,
                          newText := s!"\n{pad}{t}" }
  return out

/-- The `exact?` family answers with a suggestion, which is what should land in the text. -/
private def concrete (c : Candidate) (v : Verify.Verdict) : Candidate :=
  match v.suggestion? with
  | some s => { c with title := s, newText := c.newText.replace "exact?" s }
  | none => c

/-- Keeps the candidates that verify. They are checked in parallel. -/
def verified (before : Snapshots.Snapshot) (fileName src : String) (stop : String.Pos.Raw)
    (cs : Array Candidate) : IO (Array Candidate) := do
  let tasks ← cs.mapM fun c => do
    IO.asTask do
      let delta : Int := c.newText.utf8ByteSize - (c.stop.byteIdx - c.start.byteIdx : Nat)
      let stop' : String.Pos.Raw := ⟨(stop.byteIdx + delta).toNat⟩
      let v ← Verify.check before (splice src c) fileName stop'
      -- Lean warns of the `sorry`s a declaration writes itself, not of those it uses through
      -- a lemma, so a repair that writes none adds none: what is warned of was there before.
      let ok := v.clean || (c.repair && v.errors == 0 && !c.newText.contains "sorry")
      return if ok then some (concrete c v) else none
  let mut out := #[]
  for t in tasks do
    if let .ok (some c) := (← IO.wait t) then out := out.push c
  return out

/--
Requested kind for the auto tools: finish the proof from the current line, whatever follows.
Answers also carry `omega`'s counterexample when the goal looks false.
-/
def finishKind : String := "source.slender.finish"

/-- Replacements of everything from the first word on `line` to `stop`. -/
private def finishCandidates (text : FileMap) (line : Nat) (stop : String.Pos.Raw) :
    Array Candidate := Id.run do
  let lineStart := text.lspPosToUtf8Pos ⟨line, 0⟩
  let src := text.source
  let mut start := lineStart
  while start < stop && (String.Pos.Raw.get src start).isWhitespace do
    start := String.Pos.Raw.next src start
  if start >= stop then return #[]
  return tactics.map fun t =>
    { title := s!"finish with {t}", start, stop, newText := t }

/-- Requested kind for the step search: what could come next, and where it leads. -/
def stepKind : String := "source.slender.step"

/-- Tactics that make progress without finishing. -/
def stepTactics : Array String :=
  #["intros", "constructor", "simp", "simp_all", "split", "ext", "funext",
    "apply And.intro", "exists", "rfl", "omega", "decide"]

/--
Definitions of this file that `goal` mentions. The usual next step about a definition you just
wrote is to unfold it, and no fixed list of tactics can name it.
-/
private def ownDefinitions (before : Snapshots.Snapshot) (goal : String) : Array String :=
  let env := before.env
  let scope := before.cmdState.scopes.head!.currNamespace
  let isWord (c : Char) := c.isAlphanum || c == '_' || c == '.' || c == '\''
  let words := (goal.split (!isWord ·)).toList.map (·.toString) |>.eraseDups
  let own (word : String) : Bool :=
    [word.toName, scope ++ word.toName].any fun n =>
      match env.find? n with
      | some (.defnInfo _) => (env.getModuleIdxFor? n).isNone
      | _ => false
  (words.filter own).toArray.extract 0 3

/-- Steps that name what the goal is about. -/
private def namedSteps (names : Array String) : Array String :=
  if names.isEmpty then #[] else
    let list := ", ".intercalate names.toList
    #[s!"grind [{list}]", s!"simp [{list}]; omega", s!"simp [{list}]",
      s!"unfold {" ".intercalate names.toList}"]

/-- The goal text printed by `trace_state`, without the hypotheses. -/
private def targetOf (state : String) : String :=
  match (state.splitOn "⊢").getLast? with
  | some t => t.trimAscii.toString
  | none => state

/-- Tries `tac` at the proof position and returns the goal it leaves, if it works and helps. -/
private def tryStep (before : Snapshots.Snapshot) (fileName src : String) (stop : String.Pos.Raw)
    (c : Candidate) (indent : String) (tac : String) : IO (Option (String × String)) := do
  let probe := s!"{tac}\n{indent}trace_state\n{indent}sorry"
  let v ← Verify.check before (splice src { c with newText := probe }) fileName
    ⟨(stop.byteIdx + (probe.utf8ByteSize - (c.stop.byteIdx - c.start.byteIdx) : Int)).toNat⟩
  if v.errors == 0 then
    return some (tac, match v.infos.back? with
      | some s => targetOf s
      | none => "")
  -- A closing tactic leaves nothing for `trace_state`, which then reports no goals.
  let plain ← Verify.check before (splice src { c with newText := tac }) fileName
    ⟨(stop.byteIdx + (tac.utf8ByteSize - (c.stop.byteIdx - c.start.byteIdx) : Int)).toNat⟩
  return if plain.clean then some (tac, "done") else none

/-- What each step would do to the goal at `line`, unchanged goals left out. -/
private def steps (before : Snapshots.Snapshot) (file src : String) (stop : String.Pos.Raw)
    (text : FileMap) (line : Nat) (tail : String.Pos.Raw) : IO (Array (String × String)) := do
  let some c := (finishCandidates text line tail)[0]? | return #[]
  let indent := String.ofList <| List.replicate (text.utf8PosToLspPos c.start).character ' '
  let current := (← tryStep before file src stop c indent "skip").map (·.2)
  let named := namedSteps (ownDefinitions before (current.getD ""))
  let tasks ← (stepTactics ++ named).mapM fun t =>
    IO.asTask (tryStep before file src stop c indent t)
  let mut out := #[]
  for t in tasks do
    if let .ok (some r) := ← IO.wait t then
      -- A step that leaves the goal as it was is no step.
      if some r.2 != current then out := out.push r
  -- What finishes the proof comes first.
  return out.filter (·.2 == "done") ++ out.filter (·.2 != "done")

/-- What `omega` says about the goal when it fails with a counterexample. -/
private def counterexample? (before : Snapshots.Snapshot) (fileName src : String)
    (stop : String.Pos.Raw) (c : Candidate) : IO (Option String) := do
  let c := { c with newText := "omega" }
  let delta : Int := c.newText.utf8ByteSize - (c.stop.byteIdx - c.start.byteIdx : Nat)
  let v ← Verify.check before (splice src c) fileName ⟨(stop.byteIdx + delta).toNat⟩
  return v.errorTexts.find? (·.contains "counterexample")

private def toAction (doc : FileWorker.EditableDocument) (c : Candidate) : LazyCodeAction :=
  let text := doc.meta.text
  { eager := {
      title := s!"✓ {c.title}"
      kind? := some "quickfix"
      edit? := some <| .ofTextEdit doc.versionedIdentifier {
        range := text.utf8RangeToLspRange ⟨c.start, c.stop⟩
        newText := c.newText } } }

/-- Code action provider offering only verified edits. -/
def provider : CodeActionProvider := fun p snap => do
  let doc ← readDoc
  let text := doc.meta.text
  let pos := text.lspPosToUtf8Pos p.range.end
  let finishing := p.context.only?.any (·.contains finishKind)
  let stepping := p.context.only?.any (·.contains stepKind)
  -- `snap` is the command at `pos`, so everything awaited here is already finished.
  let (snaps, _) := (doc.cmdSnaps.waitUntil (·.endPos >= pos)).get
  let list := snaps.toArray
  let some containing := list.back? | return #[]
  let before := if h : list.size ≥ 2 then list[list.size - 2] else containing
  let plain ← candidatesFor snap.env text p before.endPos
  if plain.isEmpty && !finishing && !stepping then return #[]
  let tail := containing.stx.getTailPos?.getD containing.endPos
  if stepping then
    let found ← steps before doc.meta.mod.toString text.source containing.endPos text
      p.range.start.line tail
    let some c := (finishCandidates text p.range.start.line tail)[0]? | return #[]
    let indent := String.ofList <| List.replicate (text.utf8PosToLspPos c.start).character ' '
    return found.map fun (tac, goal) =>
      -- A step that finishes was checked in place of what follows, and has to replace it.
      -- Any other step goes above, so that what follows can stand for what is left.
      let closes := goal == "done"
      { eager := {
          title := s!"→ {tac}  ⟶  {goal}"
          kind? := some stepKind
          edit? := some <| .ofTextEdit doc.versionedIdentifier {
            range := text.utf8RangeToLspRange ⟨c.start, if closes then c.stop else c.start⟩
            newText := if closes then tac else s!"{tac}\n{indent}" } } }
  let cs := if finishing then finishCandidates text p.range.start.line tail else plain
  let file := doc.meta.mod.toString
  let good ← verified before file text.source containing.endPos cs
  let mut out := good.map (toAction doc)
  if finishing && good.isEmpty then
    if let some c := cs[0]? then
      if let some msg ← counterexample? before file text.source containing.endPos c then
        out := out.push { eager := { title := s!"✗ {msg}", kind? := some finishKind } }
  return out

builtin_initialize
  addBuiltinCodeActionProvider `Slender.Server.Fix.provider provider

end Slender.Server.Fix
