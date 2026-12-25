-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Semantic tokens with meaning.

Lean core classifies identifiers as `variable`, `property` or `function` from the info
tree and everything else as `keyword`. Here each identifier is resolved against the
environment of its command, which distinguishes theorems, instances, classes, structures,
constructors and axioms, and carries modifiers. Literals, tactics and operators come from
syntax. The core handlers are replaced, so the partial response and refresh machinery of
the worker keeps working.
-/
import Lean.Server.FileWorker.SemanticHighlighting
import Lean.Linter.Deprecated
import Lean.Compiler.NoncomputableAttr
import Lean.Meta.Instances

namespace Slender.Server.Tokens
open Lean Lsp Server FileWorker Elab

/-- Token types in legend order. Core names first, so core indices stay valid. -/
def tokenTypes : Array String :=
  SemanticTokenType.names ++ #["theorem", "instance", "axiom", "tactic"]

/-- Token modifiers in legend order. -/
def tokenModifiers : Array String :=
  SemanticTokenModifier.names ++ #["implicit", "unsafe", "noncomputable"]

def ty (name : String) : Nat := tokenTypes.idxOf name
def modBit (name : String) : Nat := 1 <<< tokenModifiers.idxOf name

/-- A token over a byte range, before overlap resolution. -/
structure Tok where
  start : Nat
  stop  : Nat
  type  : Nat
  mods  : Nat := 0
  prio  : Nat := 5
  deriving Inhabited, BEq

private def Tok.ofStx? (stx : Syntax) (type : Nat) (mods := 0) (prio := 5)
    (canonicalOnly := false) : Option Tok :=
  stx.getRange? canonicalOnly |>.map fun r =>
    { start := r.start.byteIdx, stop := r.stop.byteIdx, type, mods, prio }

private def push? (acc : Array Tok) (t? : Option Tok) : Array Tok :=
  match t? with
  | some t => acc.push t
  | none => acc

/-- Atoms that are structure, not operators. -/
def punctuation : Array String :=
  #["(", ")", "[", "]", "{", "}", "⟨", "⟩", ",", ":", ";", ":=", "|", ".", "..", "@", "@[", "=>",
    "↦", "·", "<;>", "$", "#[", "%[", "/--", "-/", "/-!", "`(", "``", "`"]

private def isOperatorAtom (val : String) : Bool :=
  match val.front? with
  | none => false
  | some c => !isIdFirst c && c != '#' && !c.isDigit && c != '"' && !punctuation.contains val

/-- The first atom of `stx` when it is word-like. -/
private def headWord? (stx : Syntax) : Option Syntax :=
  stx.find? fun s =>
    match s with
    | .atom _ val => val.front?.any isIdFirst
    | _ => false

private partial def idents (stx : Syntax) (acc : Array Syntax := #[]) : Array Syntax :=
  if stx.isIdent then acc.push stx else stx.getArgs.foldl (fun acc a => idents a acc) acc

/-- Tokens that need only syntax. -/
partial def syntaxTokens (stx : Syntax) (acc : Array Tok := #[]) : Array Tok :=
  match stx with
  | .atom _ val =>
    if val == "Type" || val == "Sort" || val == "Prop" then
      push? acc (Tok.ofStx? stx (ty "type") (modBit "defaultLibrary") 6)
    else if isOperatorAtom val then
      push? acc (Tok.ofStx? stx (ty "operator") 0 4)
    else acc
  | .node _ kind args =>
    if kind == numLitKind || kind == scientificLitKind then
      push? acc (Tok.ofStx? stx (ty "number"))
    else if kind == strLitKind || kind == charLitKind || kind == interpolatedStrLitKind then
      push? acc (Tok.ofStx? stx (ty "string"))
    else if kind == nameLitKind then
      push? acc (Tok.ofStx? stx (ty "enumMember"))
    else if docKinds.contains kind then
      acc
    else
      let acc :=
        if kind == ``Lean.Parser.Tactic.tacticSeq1Indented
            || kind == ``Lean.Parser.Tactic.tacticSeqBracketed then
          (args.getD (if kind == ``Lean.Parser.Tactic.tacticSeq1Indented then 0 else 1) .missing)
            |>.getArgs.foldl (init := acc) fun acc t =>
              match headWord? t with
              | some w =>
                if keywordSemanticTokenMap.contains w.getAtomVal then acc
                else push? acc (Tok.ofStx? w (ty "tactic") 0 6)
              | none => acc
        else if kind == ``Lean.Parser.Term.attrInstance then
          match headWord? (args.getD 1 .missing) with
          | some w => push? acc (Tok.ofStx? w (ty "decorator") 0 6)
          | none => (args.getD 1 .missing).find? (·.isIdent) |>.bind (Tok.ofStx? · (ty "decorator") 0 6)
                    |> push? acc
        else if kind == ``Lean.Parser.Command.namespace || kind == ``Lean.Parser.Command.section
            || kind == ``Lean.Parser.Command.end || kind == ``Lean.Parser.Command.open then
          idents stx |>.foldl (init := acc) fun acc i => push? acc (Tok.ofStx? i (ty "namespace"))
        else if kind == ``Lean.Parser.Command.universe then
          idents stx |>.foldl (init := acc) fun acc i => push? acc (Tok.ofStx? i (ty "typeParameter"))
        else acc
      args.foldl (fun acc a => syntaxTokens a acc) acc
  | _ => acc

private def isEnumLike (env : Environment) (info : InductiveVal) : Bool :=
  info.ctors.all fun c =>
    match env.find? c with
    | some (.ctorInfo cv) => cv.numFields == 0
    | _ => false

private def returnsSort : Expr → Bool
  | .forallE _ _ b _ => returnsSort b
  | .mdata _ e => returnsSort e
  | .sort _ => true
  | _ => false

/-- Token type and modifier bits of the constant `n`. -/
def classify (env : Environment) (n : Name) : Option (Nat × Nat) := do
  let info ← env.find? n
  let mut mods : Nat := 0
  if Linter.isDeprecated env n then mods := mods ||| modBit "deprecated"
  if isNoncomputable env n then mods := mods ||| modBit "noncomputable"
  if info.isUnsafe || info.isPartial then mods := mods ||| modBit "unsafe"
  if let some idx := env.getModuleIdxFor? n then
    let root := env.header.moduleNames[idx.toNat]!.getRoot
    if root == `Init || root == `Std || root == `Lean then
      mods := mods ||| modBit "defaultLibrary"
  let type ← match info with
    | .thmInfo _ => some (ty "theorem")
    | .axiomInfo _ =>
      if n == ``sorryAx then some (ty "leanSorryLike") else some (ty "axiom")
    | .ctorInfo _ => some (ty "enumMember")
    | .recInfo _ => some (ty "function")
    | .quotInfo _ => some (ty "function")
    | .inductInfo v =>
      if isClass env n then some (ty "class")
      else if isStructure env n then some (ty "struct")
      else if isEnumLike env v then some (ty "enum")
      else some (ty "type")
    | .opaqueInfo _ =>
      mods := mods ||| modBit "abstract"
      some (ty "function")
    | .defnInfo _ =>
      if Meta.isInstanceCore env n then some (ty "instance")
      else if env.isProjectionFn n then some (ty "property")
      else if returnsSort info.type then some (ty "type")
      else some (ty "function")
  return (type, mods)

private def declBit (isBinder : Bool) : Nat :=
  if isBinder then modBit "declaration" else 0

private def identOf? (stx : Syntax) : Option Syntax :=
  if stx.isIdent then some stx
  else if stx.isOfKind ``Lean.Parser.Term.dotIdent then some stx[1]
  else none

private def termToken (ci : ContextInfo) (ti : TermInfo) : Option Tok := do
  let stx ← identOf? ti.stx
  match ti.expr.consumeMData.getAppFn.consumeMData with
  | .const n _ =>
    let (type, mods) ← classify ci.env n
    -- A constant outranks a local on the same syntax: a structure field is both.
    Tok.ofStx? stx type (mods ||| declBit ti.isBinder) 8 (canonicalOnly := true)
  | .fvar id =>
    let decl ← ti.lctx.find? id
    if decl.isImplementationDetail && !decl.isAuxDecl then none
    if decl.isAuxDecl then
      return ← Tok.ofStx? stx (ty "function") (declBit ti.isBinder) 7 (canonicalOnly := true)
    let isSort := decl.type.consumeMData.isSort
    let bi := decl.binderInfo
    let mods := declBit ti.isBinder ||| (if bi.isExplicit then 0 else modBit "implicit")
    let type :=
      if isSort then ty "typeParameter"
      else if decl.isLet then ty "variable"
      else ty "parameter"
    Tok.ofStx? stx type mods 7 (canonicalOnly := true)
  | _ => none

/-- Tokens that need the info tree. -/
def infoTokens (tree : InfoTree) (acc : Array Tok := #[]) : Array Tok :=
  tree.foldInfo (init := acc) fun ci info acc =>
    match info with
    | .ofTermInfo ti => push? acc (termToken ci ti)
    | .ofFieldInfo fi => push? acc (Tok.ofStx? fi.stx (ty "property") 0 8 (canonicalOnly := true))
    | .ofFieldRedeclInfo fi =>
      push? acc (Tok.ofStx? fi.stx (ty "property") (modBit "declaration") 8 (canonicalOnly := true))
    | .ofOptionInfo oi => push? acc (Tok.ofStx? oi.stx (ty "property") 0 6)
    | _ => acc

/-- Which of two overlapping tokens wins. Higher priority, then shorter, then later. -/
private def Tok.beats (a b : Tok) : Bool :=
  a.prio > b.prio || (a.prio == b.prio &&
    (a.stop - a.start < b.stop - b.start ||
      (a.stop - a.start == b.stop - b.start && a.start >= b.start)))

/-- Splits overlapping tokens so that each byte has exactly its best token. -/
def resolveOverlaps (toks : Array Tok) : Array Tok := Id.run do
  -- Input is nearly sorted, which quicksort handles worst.
  let toks := (toks.toList.mergeSort fun a b =>
    a.start < b.start || (a.start == b.start && a.stop ≤ b.stop)).toArray
  let mut bounds : Array Nat := Array.mkEmpty (2 * toks.size)
  for t in toks do
    bounds := bounds.push t.start |>.push t.stop
  bounds := (bounds.toList.mergeSort (· ≤ ·)).toArray
  let mut out : Array Tok := Array.mkEmpty toks.size
  let mut active : List Tok := []
  let mut next := 0
  let mut prev := 0
  let mut first := true
  for b in bounds do
    if first || b != prev then
      if !first then
        if let some best := active.foldl (init := none) fun
            | none, t => some t
            | some w, t => if t.beats w then some t else some w then
          let seg := { best with start := prev, stop := b }
          match out.back? with
          | some last =>
            if last.stop == seg.start && last.type == seg.type && last.mods == seg.mods then
              out := out.pop.push { last with stop := seg.stop }
            else
              out := out.push seg
          | none => out := out.push seg
      active := active.filter (·.stop > b)
      while h : next < toks.size do
        let t := toks[next]
        if t.start > b then break
        if t.stop > b then active := t :: active
        next := next + 1
      prev := b
      first := false
  return out

/-- Encodes tokens in the relative LSP form. -/
def encode (text : FileMap) (toks : Array Tok) : Array Nat := Id.run do
  let mut data : Array Nat := Array.mkEmpty (5 * toks.size)
  let mut lastLine := 0
  let mut lastCol := 0
  for t in toks do
    let s := text.utf8PosToLspPos ⟨t.start⟩
    let e := text.utf8PosToLspPos ⟨t.stop⟩
    if s.line != e.line then continue
    let dl := s.line - lastLine
    let dc := if dl == 0 then s.character - lastCol else s.character
    data := data.push dl |>.push dc |>.push (e.character - s.character) |>.push t.type |>.push t.mods
    lastLine := s.line
    lastCol := s.character
  return data

/-- Where a token of Lean's own stands. Lean 4.37 records the range, versions before it the syntax;
slender is built for the Lean of each project, so both have to compile. -/
private def rangeOf (t : LeanSemanticToken) : Option Syntax.Range := by
  first
  | exact some t.range
  | exact t.stx.getRange?

/-- All tokens of one command, overlaps resolved. -/
def commandTokens (text : FileMap) (s : Snapshots.Snapshot) : Array Tok := Id.run do
  let mut toks : Array Tok := #[]
  for t in collectSyntaxBasedSemanticTokens text s.stx do
    if let some r := rangeOf t then
      toks := toks.push { start := r.start.byteIdx, stop := r.stop.byteIdx
                          type := t.type.toNat, mods := 0, prio := t.priority }
  toks := syntaxTokens s.stx toks
  toks := infoTokens s.infoTree toks
  return resolveOverlaps toks

private unsafe def addressImpl (s : Command.State) : USize := ptrAddrUnsafe s
@[implemented_by addressImpl] private opaque address (s : Command.State) : USize

/--
Tokens of the commands of the current document, as in Isabelle's per-command markup.

An unchanged command keeps its snapshot across edits, so its tokens need no work. The key is
the command state and not the syntax: a command with the same text elaborates differently
when something above it changed, and then gets a new state. The info tree cannot be the key,
since `Snapshot.infoTree` builds a new one per call. Entries hold their state, so that an
address cannot be reused while it is in the table. The byte positions in the tokens stay
valid, because a snapshot is only kept when nothing before it moved.
-/
builtin_initialize commandCache : IO.Ref (Std.HashMap USize (Command.State × Array Tok)) ←
  IO.mkRef {}

/-- All tokens of the command snapshots `snaps`, reusing what `commandCache` holds. -/
def collect (text : FileMap) (snaps : List Snapshots.Snapshot) : BaseIO (Array Tok) := do
  let old ← commandCache.get
  let mut fresh : Std.HashMap USize (Command.State × Array Tok) := {}
  let mut out : Array Tok := #[]
  for s in snaps do
    let key := address s.cmdState
    let toks := match old[key]? with
      | some (_, toks) => toks
      | none => commandTokens text s
    fresh := fresh.insert key (s.cmdState, toks)
    out := out ++ toks
  commandCache.set fresh
  -- Commands can share ranges, so per-command results still need a pass over all of them.
  return resolveOverlaps out

/-- How long a full request waits before answering with the finished prefix. -/
def latencyMs : UInt32 := 40
/-- How often the worker asks the client to fetch more while elaboration runs. -/
def refreshMs : Nat := 200

/-- A result sent by this worker: id, tokens, document lines. -/
abbrev SentResult := Nat × Array Nat × Nat

/--
How many past results stay usable as the base of a delta. A client drops a response that an
edit overtook, so its base lags the newest result while keys arrive. Without history it would
get the whole file back for every such response.
-/
def resultHistory : Nat := 4

/-- Recent results, newest first. -/
builtin_initialize sentResults : IO.Ref (List SentResult) ← IO.mkRef []

structure SemanticTokensDeltaParams where
  textDocument : TextDocumentIdentifier
  previousResultId : String
  /-- Extension: answer with `lines?` instead of `edits`. -/
  slenderLines? : Option Bool := none
  deriving FromJson, ToJson

instance : FileSource SemanticTokensDeltaParams where
  fileSource p := p.textDocument.uri

structure SemanticTokensEdit where
  start : Nat
  deleteCount : Nat
  data : Array Nat
  deriving FromJson, ToJson

/--
Tokens of whole lines `start ≤ line < stop` in current coordinates, relative to `start`.
Without `stop` the patch ends at its last token, unless `toEnd` says nothing follows.
A client keeping tokens per line then touches only what changed, whereas `edits` index a
flat array, which has to be rebuilt.
-/
structure LinesPatch where
  start : Nat
  stop? : Option Nat := none
  toEnd : Bool := false
  data : Array Nat
  deriving FromJson, ToJson

structure SemanticTokensDelta where
  resultId? : Option String := none
  edits : Array SemanticTokensEdit
  lines? : Option LinesPatch := none
  deriving FromJson, ToJson

private def snapshotTokens : RequestM (Array Nat × Bool × Nat) := do
  let ctx ← read
  let doc ← RequestM.readDoc
  let (snaps, _, isComplete) ←
    doc.cmdSnaps.getFinishedPrefixWithTimeout latencyMs (cancelTks := ctx.cancelTk.cancellationTasks)
  let toks ← (collect doc.meta.text snaps : BaseIO _)
  let data := encode doc.meta.text toks
  RequestM.checkCancelled
  return (data, isComplete, doc.meta.text.positions.size)

private def remember (data : Array Nat) (lines : Nat) : BaseIO String := do
  let results ← sentResults.get
  let n := match results.head? with
    | some (id, _) => id + 1
    | none => 1
  sentResults.set ((n, data, lines) :: results.take (resultHistory - 1))
  return toString n

def handleFull (_ : SemanticTokensParams) (_ : SemanticTokensState) :
    RequestM (LspResponse SemanticTokens × SemanticTokensState) := do
  let (data, isComplete, lines) ← snapshotTokens
  let id ← remember data lines
  return ({ response := { resultId? := some id, data }, isComplete }, ⟨⟩)

/-- The smallest single edit turning `old` into `new`. -/
def diff (old new : Array Nat) : SemanticTokensEdit := Id.run do
  let mut pre := 0
  let limit := min old.size new.size
  while pre < limit && old[pre]! == new[pre]! do
    pre := pre + 1
  let mut suf := 0
  while suf < limit - pre && old[old.size - 1 - suf]! == new[new.size - 1 - suf]! do
    suf := suf + 1
  return { start := pre, deleteCount := old.size - pre - suf,
           data := new.extract pre (new.size - suf) }

/-- The line of each tuple boundary up to `tuples`, from relative `data`. -/
private def lineAt (data : Array Nat) (tuples : Nat) : Nat := Id.run do
  let mut line := 0
  for i in [:min tuples (data.size / 5 + 0)] do
    line := line + data[5 * i]!
  return line

/--
The smallest patch of whole lines turning `old` into `new`, which belong to documents of
`oldLines` and `newLines` lines.

A matching tail is only the same text if it lies equally far from the end of the document.
Without that test, repeated patterns would match the tail of a longer result against the end
of a shorter partial one, and those tokens would never reach the client.
-/
def linesPatch (old new : Array Nat) (oldLines newLines : Nat) (complete : Bool) :
    LinesPatch := Id.run do
  let tupleEq (i j : Nat) : Bool := Id.run do
    for k in [:5] do
      if old[5 * i + k]! != new[5 * j + k]! then return false
    return true
  let oldN := old.size / 5
  let newN := new.size / 5
  let limit := min oldN newN
  let mut pre := 0
  while pre < limit && tupleEq pre pre do
    pre := pre + 1
  let mut suf := 0
  while suf < limit - pre && tupleEq (oldN - 1 - suf) (newN - 1 - suf) do
    suf := suf + 1
  if oldN > 0 && newN > 0 &&
      oldLines - lineAt old oldN != newLines - lineAt new newN then
    suf := 0
  -- A patch starts at the first token of a line and ends before the first of another.
  while pre > 0 && (pre >= newN || new[5 * pre]! == 0) do
    pre := pre - 1
  while suf > 0 && new[5 * (newN - suf)]! == 0 do
    suf := suf - 1
  let start := lineAt new (pre + 1)
  let stop? := if suf > 0 then some (lineAt new (newN - suf + 1)) else none
  let mut data := new.extract (5 * pre) (5 * (newN - suf))
  if data.size > 0 then data := data.set! 0 0
  let start := if pre >= newN then 0 else start
  return { start, stop?, toEnd := suf == 0 && complete, data }

def handleDelta (p : SemanticTokensDeltaParams) (_ : SemanticTokensState) :
    RequestM (LspResponse Json × SemanticTokensState) := do
  let base := (← sentResults.get).find? fun (id, _) => toString id == p.previousResultId
  let (data, isComplete, lines) ← snapshotTokens
  let id ← remember data lines
  if p.slenderLines? == some true then
    -- An unknown base means the client missed a result, so it gets everything.
    let patch : LinesPatch :=
      match base with
      | some (_, old, oldLines) => linesPatch old data oldLines lines isComplete
      | none => { start := 0, toEnd := isComplete, data }
    let delta : SemanticTokensDelta := { resultId? := some id, edits := #[], lines? := some patch }
    return ({ response := toJson delta, isComplete }, ⟨⟩)
  if let some (_, old, _) := base then
    let delta : SemanticTokensDelta := { resultId? := some id, edits := #[diff old data] }
    return ({ response := toJson delta, isComplete }, ⟨⟩)
  else
    -- LSP lets a delta request be answered with full tokens when the base is unknown.
    let full : SemanticTokens := { resultId? := some id, data }
    return ({ response := toJson full, isComplete }, ⟨⟩)

def handleRange (p : SemanticTokensRangeParams) : RequestM (RequestTask SemanticTokens) := do
  let doc ← RequestM.readDoc
  let text := doc.meta.text
  let beginPos := text.lspPosToUtf8Pos p.range.start
  let endPos := text.lspPosToUtf8Pos p.range.end
  let t := doc.cmdSnaps.waitUntil (·.endPos >= endPos)
  RequestM.mapTaskCostly t fun (snaps, _) => do
    let snaps := snaps.filter (·.endPos > beginPos)
    let toks := (← (collect text snaps : BaseIO _)).filter fun t =>
      beginPos.byteIdx <= t.start && t.start < endPos.byteIdx
    return { data := encode text toks }

private def noChange (_ : DidChangeTextDocumentParams) :
    StateT SemanticTokensState RequestM Unit := return

builtin_initialize
  requestHandlers.modify fun h =>
    (h.erase "textDocument/semanticTokens/full").erase "textDocument/semanticTokens/range"
  registerPartialStatefulLspRequestHandler
    "textDocument/semanticTokens/full" "workspace/semanticTokens/refresh" refreshMs
    SemanticTokensParams SemanticTokens SemanticTokensState ⟨⟩ handleFull noChange
  registerPartialStatefulLspRequestHandler
    "textDocument/semanticTokens/full/delta" "workspace/semanticTokens/refresh" refreshMs
    SemanticTokensDeltaParams Json SemanticTokensState ⟨⟩ handleDelta noChange
  registerLspRequestHandler
    "textDocument/semanticTokens/range" SemanticTokensRangeParams SemanticTokens handleRange

end Slender.Server.Tokens
