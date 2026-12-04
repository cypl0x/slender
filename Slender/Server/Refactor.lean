-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Proof editing that cannot make things worse: every result is elaborated before it is returned.

`Slender.caseSplit` is Agda's case split from the type at the goal. `Slender.minimize` removes
tactics a proof does not need. `Slender.harden` pins tactics that depend on what the library
marks, so that a proof does not break when the marks change.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Meta.Basic
import Lean.Elab.InfoTree
import Lean.Elab.SyntheticMVars
import Lean.Parser
import Slender.Server.Verify
import Slender.Server.Tree

namespace Slender.Server.Refactor
open Lean Server RequestM Elab

private def snapsAround (doc : FileWorker.EditableDocument) (pos : String.Pos.Raw) :
    Option (Snapshots.Snapshot × Snapshots.Snapshot) :=
  let (snaps, _) := (doc.cmdSnaps.waitUntil (·.endPos >= pos)).get
  let list := snaps.toArray
  match list.back? with
  | none => none
  | some containing =>
    some (if h : list.size ≥ 2 then list[list.size - 2] else containing, containing)

private def splice (src : String) (s e : String.Pos.Raw) (t : String) : String :=
  String.Pos.Raw.extract src 0 s ++ t ++ String.Pos.Raw.extract src e ⟨src.utf8ByteSize⟩

private def shift (stop : String.Pos.Raw) (removed : Nat) (added : Nat) : String.Pos.Raw :=
  ⟨stop.byteIdx + added - removed⟩

/-! ## Case split -/

structure CaseParams where
  position : Lsp.Position
  name : String
  range : Lsp.Range
  deriving FromJson, ToJson, RpcEncodable

structure CaseResult where
  ok : Bool
  newText : String
  message : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Field names of a constructor, usable as binders. -/
private def fieldNames (ctor : ConstructorVal) : Array String := Id.run do
  let mut ty := ctor.type
  for _ in [:ctor.numParams] do
    if let .forallE _ _ b _ := ty then ty := b
  let mut out := #[]
  for i in [:ctor.numFields] do
    if let .forallE n _ b _ := ty then
      let base := n.eraseMacroScopes.toString
      let base := if base.isEmpty || base == "[anonymous]" || base.startsWith "a✝" then s!"a{i}" else base
      out := out.push (if out.contains base then s!"{base}{i}" else base)
      ty := b
  return out

/-- The alternatives for splitting on `name`, from the goal at `pos`. -/
private def alternatives (tree : InfoTree) (text : FileMap) (pos : String.Pos.Raw) (name : String) :
    IO (Except String (Array String × Bool)) := do
  let some gi := (tree.goalsAt? text pos).head? | return .error "no goal here"
  let goals := if gi.useAfter then gi.tacticInfo.goalsAfter else gi.tacticInfo.goalsBefore
  let mctx := if gi.useAfter then gi.tacticInfo.mctxAfter else gi.tacticInfo.mctxBefore
  let some g := goals.head? | return .error "no goal here"
  gi.ctxInfo.runMetaM {} <| Meta.withMCtx mctx <| g.withContext do
    let some decl := (← getLCtx).findFromUserName? name.toName
      | return .error s!"no variable {name} in this goal"
    let ty ← Meta.whnf (← instantiateMVars decl.type)
    let .const ind _ := ty.getAppFn | return .error s!"{name} has no inductive type"
    let some (.inductInfo info) := (← getEnv).find? ind
      | return .error s!"{name} has no inductive type"
    let alts ← info.ctors.toArray.mapM fun c => do
      let some (.ctorInfo cv) := (← getEnv).find? c | return ""
      let short := (c.replacePrefix ind .anonymous).toString
      let fields := fieldNames cv
      return " ".intercalate (short :: fields.toList)
    return .ok (alts, info.isRec)

def handleCaseSplit (p : CaseParams) : RequestM (RequestTask CaseResult) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let some (before, containing) := snapsAround doc pos
      | return { ok := false, newText := "", message := "not ready" }
    match ← alternatives snap.infoTree text pos p.name with
    | .error e => return { ok := false, newText := "", message := e }
    | .ok (alts, recursive) =>
      let pad := String.ofList (List.replicate p.range.start.character ' ')
      let head := s!"{if recursive then "induction" else "cases"} {p.name} with"
      let body := alts.toList.map fun a => s!"{pad}| {a} => sorry"
      let newText := "\n".intercalate (head :: body)
      let s := text.lspPosToUtf8Pos p.range.start
      let e := text.lspPosToUtf8Pos p.range.end
      let src := splice text.source s e newText
      let stop := shift containing.endPos (e.byteIdx - s.byteIdx) newText.utf8ByteSize
      let v ← Verify.check before src doc.meta.mod.toString stop
      if v.errors == 0 then return { ok := true, newText, message := "" }
      else return { ok := false, newText := "", message := "\n".intercalate v.errorTexts.toList }

/-! ## Steps from a lemma

What Metamath's mmj2 and Yamma call unification: name the lemma, and the goals it leaves are
derived and written down, each as a step of its own, checked before they are shown.
-/

/-- The goals left when the goal at `pos` is unified with the conclusion of the lemma `name`. -/
private def lemmaGoals (tree : InfoTree) (text : FileMap) (pos : String.Pos.Raw) (name : String) :
    IO (Except String (Array String)) := do
  let some gi := (tree.goalsAt? text pos).head? | return .error "no goal here"
  let goals := if gi.useAfter then gi.tacticInfo.goalsAfter else gi.tacticInfo.goalsBefore
  let mctx := if gi.useAfter then gi.tacticInfo.mctxAfter else gi.tacticInfo.mctxBefore
  let some g := goals.head? | return .error "no goal here"
  gi.ctxInfo.runMetaM {} <| Meta.withMCtx mctx <| g.withContext do
    let c ← try resolveGlobalConstNoOverload (mkIdent name.toName)
      catch _ => return .error s!"no lemma {name}"
    let e ← Meta.mkConstWithFreshMVarLevels c
    let left ← try g.apply e
      catch ex => return .error s!"{name} does not fit the goal: {← ex.toMessageData.toString}"
    return .ok (← left.toArray.mapM fun g' => do
      return (← Meta.ppExpr (← instantiateMVars (← g'.getType))).pretty 100000)

def handleLemmaSteps (p : CaseParams) : RequestM (RequestTask CaseResult) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let some (before, containing) := snapsAround doc pos
      | return { ok := false, newText := "", message := "not ready" }
    match ← lemmaGoals snap.infoTree text pos p.name with
    | .error e => return { ok := false, newText := "", message := e }
    | .ok left =>
      let pad := String.ofList (List.replicate p.range.start.character ' ')
      let s := text.lspPosToUtf8Pos p.range.start
      let e := text.lspPosToUtf8Pos p.range.end
      -- Each goal stated with `show`; where a printed goal does not read back, without it.
      let write (stated : Bool) := "\n".intercalate (s!"apply {p.name}" :: left.toList.map fun g =>
        if stated then s!"{pad}· show {g}\n{pad}  sorry" else s!"{pad}· sorry")
      let mut last := #[]
      for stated in [true, false] do
        let newText := write stated
        let src := splice text.source s e newText
        let stop := shift containing.endPos (e.byteIdx - s.byteIdx) newText.utf8ByteSize
        let v ← Verify.check before src doc.meta.mod.toString stop
        if v.errors == 0 then return { ok := true, newText, message := "" }
        last := v.errorTexts
      return { ok := false, newText := "", message := "\n".intercalate last.toList }

/-! ## Give: a term or tactic for a hole, checked before it is written, as agda2-mode gives -/

structure GiveResult where
  ok : Bool
  /-- The text to write: what was given, in parentheses where only that reads. -/
  newText : String
  /-- Whether the declaration has no `sorry` left with it. -/
  complete : Bool
  message : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Whether `s` reads as one term wherever it stands: one word, or wrapped as a whole. -/
private def atomic (s : String) : Bool := Id.run do
  let cs := s.trimAscii.toString.toList
  if !cs.any Char.isWhitespace then return true
  let closer? := match cs.head? with
    | some '(' => some ')'
    | some '⟨' => some '⟩'
    | some '[' => some ']'
    | _ => none
  let some closer := closer? | return false
  let opener := cs.head!
  -- Wrapped as a whole when the first bracket closes at the last character and not before.
  let mut depth := 0
  let mut i := 0
  for c in cs do
    if c == opener then depth := depth + 1
    else if c == closer then
      depth := depth - 1
      if depth == 0 && i + 1 < cs.length then return false
    i := i + 1
  return depth == 0

/--
Where a hole stands: `some true` for a tactic, `some false` for a term that needs parentheses
around anything but an atom, `none` for a term that is a whole body and takes text as it is.
-/
private def holeNeedsParens (stx : Syntax) (pos : String.Pos.Raw) : Option Bool := do
  let stack ← stx.findStack? (·.getRange?.any (·.contains pos))
  let kinds := stack.map (·.1.getKind)
  let tactics := [``Lean.Parser.Tactic.tacticSorry, ``Lean.Parser.Tactic.tacticAdmit]
  let terms := [``Lean.Parser.Term.sorry, ``Lean.Parser.Term.syntheticHole]
  if kinds.any tactics.contains then return true
  let i ← kinds.findIdx? terms.contains
  let whole := [``Lean.Parser.Command.declValSimple, ``Lean.Parser.Tactic.exact,
                ``Lean.Parser.Term.paren]
  if (kinds[i + 1]?).any whole.contains then none else some false

def handleGive (p : CaseParams) : RequestM (RequestTask GiveResult) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let some (before, containing) := snapsAround doc pos
      | return { ok := false, newText := "", complete := false, message := "not ready" }
    let s := text.lspPosToUtf8Pos p.range.start
    let e := text.lspPosToUtf8Pos p.range.end
    -- What is given is one term: as an argument or an operand it goes in parentheses, or it
    -- would read as something else and might even check.
    let newText :=
      if holeNeedsParens snap.stx s == some false && !atomic p.name then s!"({p.name})" else p.name
    let src := splice text.source s e newText
    let stop := shift containing.endPos (e.byteIdx - s.byteIdx) newText.utf8ByteSize
    let v ← Verify.check before src doc.meta.mod.toString stop
    if v.errors == 0 then
      return { ok := true, newText, complete := v.sorries == 0, message := "" }
    return { ok := false, newText := "", complete := false
             message := "\n".intercalate v.errorTexts.toList }

/-! ## Minimize -/

structure MinParams where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure MinResult where
  removed : Array Nat
  newText : String
  start : Nat
  stop : Nat
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Lines holding exactly one tactic, last first, so earlier positions stay valid. -/
private def removable (steps : Array Tree.Step) (text : FileMap) : Array (Nat × Nat) := Id.run do
  let mut out := #[]
  for s in steps do
    if s.text == "by" || s.text.startsWith "by " then continue
    let lineStart := text.lspPosToUtf8Pos ⟨s.line, 0⟩
    let tacStart := text.lspPosToUtf8Pos ⟨s.line, s.character⟩
    let lead := String.Pos.Raw.extract text.source lineStart tacStart
    if lead.all Char.isWhitespace then
      out := out.push (s.line, s.endLine)
  return (out.qsort (·.1 > ·.1)).toList.eraseDups.toArray

def handleMinimize (p : MinParams) : RequestM (RequestTask MinResult) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let some (before, containing) := snapsAround doc pos
      | return { removed := #[], newText := "", start := 0, stop := 0 }
    let steps := Tree.walk text 0 snap.infoTree #[]
    let file := doc.meta.mod.toString
    let mut src := text.source
    let mut stop := containing.endPos
    let mut removed := #[]
    let base ← Verify.check before src file stop
    if base.clean then
      for (l, e) in (removable steps text).extract 0 40 do
        RequestM.checkCancelled
        let s := text.lspPosToUtf8Pos ⟨l, 0⟩
        let t := text.lspPosToUtf8Pos ⟨e + 1, 0⟩
        -- Candidates run last to first, so `s` and `t` are valid in the edited text.
        let cand := splice src s t ""
        let stop' := shift stop (t.byteIdx - s.byteIdx) 0
        let v ← Verify.check before cand file stop'
        if v.clean then
          src := cand
          stop := stop'
          removed := removed.push l
    let cmdStart := containing.stx.getPos?.getD before.endPos
    let cmdStop := containing.stx.getTailPos?.getD containing.endPos
    let delta := text.source.utf8ByteSize - src.utf8ByteSize
    let newText := String.Pos.Raw.extract src cmdStart ⟨cmdStop.byteIdx - delta⟩
    return { removed, newText, start := (text.utf8PosToLspPos cmdStart).line,
             stop := (text.utf8PosToLspPos cmdStop).line }

/-! ## Profile -/

structure ProfileItem where
  line : Nat
  ms : Float
  /-- Heartbeats of the step in thousands, the unit of `maxHeartbeats`. A heartbeat is one small
  allocation, so this is what the step costs in memory, as far as Lean counts it. -/
  kiloHeartbeats : Float := 0
  text : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- The steps a trace records, in order, each with its text and its time. -/
private partial def traceSteps (m : MessageData) : IO (Array (String × Float)) := do
  match m with
  | .trace data msg children =>
    let inner ← children.foldlM (fun acc c => do return acc ++ (← traceSteps c)) #[]
    if data.cls == `Elab.step then
      return #[((← msg.toString), data.stopTime - data.startTime)] ++ inner
    return inner
  | .withContext _ m | .withNamingContext _ m | .nest _ m | .group m | .tagged _ m => traceSteps m
  | .compose a b => return (← traceSteps a) ++ (← traceSteps b)
  | _ => return #[]

/-- Source text without spacing. -/
private def compact (s : String) : String :=
  String.ofList (s.toList.filter (!·.isWhitespace))

/--
The atoms of syntax as a trace prints it, in order and without spacing, which is what the source
text comes to with its spacing removed. Atoms are quoted and identifiers start with a backquote.
-/
private partial def atoms (s : String) : String :=
  let rec go (cs : List Char) (out : List Char) : List Char :=
    match cs with
    | [] => out.reverse
    | '"' :: rest =>
      let (word, after) := rest.span (· != '"')
      go (after.drop 1) (word.reverse ++ out)
    | '`' :: rest =>
      let (word, after) := rest.span fun c => !(c.isWhitespace || c == ')' || c == ']')
      go after (word.reverse ++ out)
    | _ :: rest => go rest out
  String.ofList (go s.toList [])


/-- The cost of each step of `steps` in the trace `traced`, matched by source text: both follow
the source, so each step takes the next trace of the same text. -/
private def matchSteps (steps : Array Tree.Step) (traced : Array (String × Float)) :
    Array (Tree.Step × Float) := Id.run do
  let mut at_ := 0
  let mut out := #[]
  for s in steps do
    if s.text == "by" || s.text.startsWith "by " then continue
    let wanted := compact s.text
    let mut k := at_
    while h : k < traced.size do
      if atoms traced[k].1 == wanted then
        out := out.push (s, traced[k].2)
        at_ := k + 1
        break
      k := k + 1
  return out

def handleProfile (p : MinParams) : RequestM (RequestTask (Array ProfileItem)) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let some (before, containing) := snapsAround doc pos | return #[]
    let steps := Tree.walk text 0 snap.infoTree #[]
    -- One run in seconds and one in heartbeats: the profiler records one or the other.
    let run (beats : Bool) : IO (Array (String × Float)) := do
      let log ← Verify.messages before text.source doc.meta.mod.toString containing.endPos fun o =>
        (((o.insert `trace.profiler true).insert `trace.profiler.threshold (.ofNat 0)).insert
          `trace.profiler.useHeartbeats beats).insert `maxHeartbeats (.ofNat 0)
      log.foldlM (fun acc m => do return acc ++ (← traceSteps m.data)) #[]
    let times := matchSteps steps (← run false)
    let beats := matchSteps steps (← run true)
    return times.mapIdx fun i (s, secs) =>
      let kilo := match beats[i]? with
        | some (s', b) => if s'.line == s.line && s'.text == s.text then b / 1000 else 0
        | none => 0
      { line := s.line, ms := secs * 1000, kiloHeartbeats := kilo, text := s.text }

/-! ## Harden -/

/-- Tactics whose outcome depends on attributes, with the `?` form that says what they used. -/
private def pinnable : List String := ["simp_all", "dsimp", "simp", "grind"]

/-- The tactic word of `text` if it can be pinned and is not pinned already. -/
private def pinWord? (text : String) : Option String :=
  pinnable.find? fun w =>
    match text.dropPrefix? w with
    | none => false
    | some rest =>
      let rest := rest.toString
      (rest.isEmpty || (rest.front.isWhitespace)) && !(rest.trimAscii.toString.startsWith "only")

/-- `pin` and the arguments of its `[...]` list, split at top-level commas. -/
private def pinArgs (pin : String) : Option (String × Array String × String) := do
  let open_ ← (pin.splitOn "[")[0]?
  let inner := (pin.drop (open_.length + 1)).toString
  let mut depth := 0
  let mut part := ""
  let mut args := #[]
  let mut rest := none
  let mut i := 0
  for c in inner.toList do
    i := i + 1
    if c == ']' && depth == 0 then
      rest := some (inner.drop i).toString
      break
    if c == '(' || c == '[' then depth := depth + 1
    if c == ')' || c == ']' then depth := depth - 1
    if c == ',' && depth == 0 then
      args := args.push part.trimAscii.toString
      part := ""
    else
      part := part.push c
  let tail ← rest
  return (open_, args.push part.trimAscii.toString, tail)

/--
What `simp?` lists can include more than the proof needs, which the unused argument linter then
reports. The linter needs info trees, which speculative checks do without, so nothing here asks
it: an argument goes if the proof still holds without it. Every step of that was checked.
-/
private def shrinkPin (check : String → IO Verify.Verdict) (pin : String) : IO String := do
  let some (head, args, tail) := pinArgs pin | return pin
  let render (xs : Array String) := s!"{head}[{", ".intercalate xs.toList}]{tail}"
  let mut args := args
  let mut i := 0
  let mut tries := 0
  while i < args.size && args.size > 1 && tries < 16 do
    tries := tries + 1
    let fewer := args.eraseIdx! i
    if (← check (render fewer)).clean then
      args := fewer
    else
      i := i + 1
  return render args

def handleHarden (p : MinParams) : RequestM (RequestTask MinResult) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let some (before, containing) := snapsAround doc pos
      | return { removed := #[], newText := "", start := 0, stop := 0 }
    let file := doc.meta.mod.toString
    let steps := (Tree.walk text 0 snap.infoTree #[]).filter fun s => (pinWord? s.text).isSome
    -- Last to first, so that positions before an edit stay valid.
    let ordered := (steps.qsort fun a b =>
      a.line > b.line || (a.line == b.line && a.character > b.character))
    let mut src := text.source
    let mut stop := containing.endPos
    let mut pinned := #[]
    for s in ordered.extract 0 40 do
      RequestM.checkCancelled
      let some word := pinWord? s.text | continue
      let start := text.lspPosToUtf8Pos ⟨s.line, s.character⟩
      let wordEnd : String.Pos.Raw := ⟨start.byteIdx + word.utf8ByteSize⟩
      let tail : String.Pos.Raw := ⟨start.byteIdx + s.text.utf8ByteSize⟩
      -- Ask the tactic what it used.
      let asked := splice src wordEnd wordEnd "?"
      let v ← Verify.check before asked file (shift stop 0 1)
      let some pin := v.suggestion? | continue
      let cand := splice src start tail pin
      let stop' := shift stop s.text.utf8ByteSize pin.utf8ByteSize
      let w ← Verify.check before cand file stop'
      if w.clean then
        let attempt (p : String) :=
          Verify.check before (splice src start tail p) file
            (shift stop s.text.utf8ByteSize p.utf8ByteSize)
        let small ← shrinkPin attempt pin
        src := splice src start tail small
        stop := shift stop s.text.utf8ByteSize small.utf8ByteSize
        pinned := pinned.push s.line
    let cmdStart := containing.stx.getPos?.getD before.endPos
    let cmdStop := containing.stx.getTailPos?.getD containing.endPos
    let delta : Int := (src.utf8ByteSize : Int) - text.source.utf8ByteSize
    let newText := String.Pos.Raw.extract src cmdStart ⟨(cmdStop.byteIdx + delta).toNat⟩
    return { removed := pinned, newText, start := (text.utf8PosToLspPos cmdStart).line,
             stop := (text.utf8PosToLspPos cmdStop).line }

/-! ## Add clause

Idris's add clause: from the signature of a declaration that has no body yet, the names for a
first clause, one for each explicit argument its type still takes.
-/

structure ClauseParams where
  position : Lsp.Position
  /-- The binders written before the colon, as text; they are in scope in the type. -/
  binders : String
  type : String
  deriving FromJson, ToJson, RpcEncodable

structure ClauseResult where
  ok : Bool
  message : String
  names : Array String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- A name for an argument of type `ty` that the signature left unnamed. -/
private def argumentName (ty : Expr) : MetaM String := do
  if (← Meta.isProp ty) then return "h"
  let ty ← Meta.whnfR ty
  if ty.isForall then return "f"
  if ty.isSort then return "α"
  match ty.getAppFn.constName? with
  | some ``Nat => return "n"
  | some ``Int => return "i"
  | some ``Bool => return "b"
  | some ``String => return "s"
  | some ``Char => return "c"
  | some ``List => return "xs"
  | some ``Array => return "xs"
  | some ``Option => return "o"
  | some n => match n.getString!.toList with
    | c :: _ => return String.singleton c.toLower
    | [] => return "x"
  | none => return "x"

private def elabTypeText (text : String) : Term.TermElabM Expr := do
  let stx ← match Parser.runParserCategory (← getEnv) `term text with
    | .ok s => pure s
    | .error m => throwError m
  let e ← Term.elabType stx
  Term.synthesizeSyntheticMVarsNoPostponing
  let errors := (← Core.getMessageLog).toList.filter (·.severity == .error)
  if let some m := errors.head? then throwError (← m.data.toString)
  instantiateMVars e

def handleClause (p : ClauseParams) : RequestM (RequestTask ClauseResult) := do
  withWaitFindSnapAtPos p.position fun snap => do
    RequestM.runTermElabM snap do
      try
        let none := p.binders.trimAscii.isEmpty
        let wrap (body : String) := if none then body else s!"∀ {p.binders}, {body}"
        -- How many arguments the binders are: those have their names already.
        let written ← if none then pure 0 else
          Meta.forallTelescope (← elabTypeText (wrap "True")) fun xs _ => pure xs.size
        let ty ← elabTypeText (wrap s!"({p.type})")
        Meta.forallTelescope ty fun xs _ => do
          let mut names : Array String := #[]
          for x in xs.extract written xs.size do
            let decl ← x.fvarId!.getDecl
            unless decl.binderInfo.isExplicit do continue
            let user := decl.userName
            let base ← if user.hasMacroScopes || user.isInternal || user.isAnonymous
              then argumentName decl.type else pure user.toString
            let mut name := base
            let mut i := 2
            while names.contains name do
              name := s!"{base}{i}"
              i := i + 1
            names := names.push name
          return { ok := true, message := "", names }
      catch ex =>
        return { ok := false, message := ← ex.toMessageData.toString, names := #[] }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.harden MinParams MinResult handleHarden
  registerBuiltinRpcProcedure `Slender.profile MinParams (Array ProfileItem) handleProfile
  registerBuiltinRpcProcedure `Slender.caseSplit CaseParams CaseResult handleCaseSplit
  registerBuiltinRpcProcedure `Slender.lemmaSteps CaseParams CaseResult handleLemmaSteps
  registerBuiltinRpcProcedure `Slender.give CaseParams GiveResult handleGive
  registerBuiltinRpcProcedure `Slender.clause ClauseParams ClauseResult handleClause
  registerBuiltinRpcProcedure `Slender.minimize MinParams MinResult handleMinimize

end Slender.Server.Refactor
