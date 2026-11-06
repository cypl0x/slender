-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Semantic tokens for text that is not in the buffer: hovers, goals, messages, signatures.

The echo area used to show a pretty-printed signature as plain text, while the same names were
coloured in the buffer. A pretty-printed term is not plain text, though: every piece of it is
tagged with the expression it came from. So a piece gets its token from that expression, through
the classifier of the buffer's tokens, and looks the same in both places.

Text with no tags, code in a docstring or the label of a signature, is split in words, and each
word resolves in the scope of the command, like a name typed there would.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.FileWorker.RequestHandling
import Lean.Widget.InteractiveCode
import Slender.Server.Tokens

namespace Slender.Server.Hover
open Lean Server Elab Widget RequestM

/-- A token over characters of a string, in the legend of the buffer's tokens. -/
structure Span where
  start : Nat
  length : Nat
  type : Nat
  mods : Nat := 0
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Keywords a term prints with. Words here have no info of their own to go by. -/
private def keywords : Array String :=
  #["fun", "λ", "∀", "∃", "Σ", "let", "have", "show", "match", "with", "do", "if", "then", "else",
    "by", "at", "in", "from", "where"]

private def brackets : List Char :=
  ['(', ')', '[', ']', '{', '}', '⟨', '⟩', ',', ';', '`']

/-- The words of `s`, with the character each starts at. -/
def words (s : String) : Array (Nat × String) := Id.run do
  let cs := s.toList.toArray
  let piece (a b : Nat) := String.ofList (cs.extract a b).toList
  let mut out := #[]
  let mut i := 0
  while i < cs.size do
    let c := cs[i]!
    let start := i
    if isIdFirst c then
      i := i + 1
      while i < cs.size && (isIdRest cs[i]!
          || (cs[i]! == '.' && i + 1 < cs.size && isIdFirst cs[i + 1]!)) do
        i := i + 1
      out := out.push (start, piece start i)
    else if c.isDigit then
      while i < cs.size && (cs[i]!.isAlphanum || cs[i]! == '.') do
        i := i + 1
      out := out.push (start, piece start i)
    else if c == '"' then
      i := i + 1
      while i < cs.size && cs[i]! != '"' do
        i := i + (if cs[i]! == '\\' then 2 else 1)
      i := min (i + 1) cs.size
      out := out.push (start, piece start i)
    else if c.isWhitespace || brackets.contains c then
      i := i + 1
    else
      while i < cs.size && !(cs[i]!.isWhitespace || isIdFirst cs[i]! || cs[i]!.isDigit
          || cs[i]! == '"' || brackets.contains cs[i]!) do
        i := i + 1
      out := out.push (start, piece start i)
  return out

/-- Type and modifiers of a local, by the rules of the buffer's tokens. -/
private def ofLocal (lctx : LocalContext) (id : FVarId) : Option (Nat × Nat) := do
  let decl ← lctx.find? id
  let implicit := if decl.binderInfo.isExplicit then 0 else Tokens.modBit "implicit"
  if decl.isAuxDecl then return (Tokens.ty "function", 0)
  if decl.type.consumeMData.isSort then return (Tokens.ty "typeParameter", implicit)
  if decl.isLet then return (Tokens.ty "variable", implicit)
  return (Tokens.ty "parameter", implicit)

/-- The token of a word printed for the expression of `ti`. -/
private def ofTerm (env : Environment) (ti : TermInfo) : Option (Nat × Nat) :=
  match ti.expr.consumeMData.getAppFn.consumeMData with
  | .const n _ => Tokens.classify env n
  | .fvar id => ofLocal ti.lctx id
  -- A binder prints its name under the tag of the binding expression.
  | .lam .. | .forallE .. | .letE .. => some (Tokens.ty "parameter", 0)
  | _ => none

private def ofInfo (env : Environment) : Info → Option (Nat × Nat)
  | .ofTermInfo ti => ofTerm env ti
  | .ofDelabTermInfo ti => ofTerm env ti.toTermInfo
  | .ofFieldInfo fi => Tokens.classify env fi.projName
  | _ => none

/-- The token of an unknown word: what the name means where the document is. -/
private def resolved (w : String) : CoreM (Option (Nat × Nat)) := do
  let some (n, []) := (← resolveGlobalName w.toName).head? | return none
  return Tokens.classify (← getEnv) n

/-- Tokens of `text`, a piece of code printed for `info?` when that is given. -/
def spans (text : String) (info? : Option Info) (offset := 0) : CoreM (Array Span) := do
  let env ← getEnv
  let mut out := #[]
  for (at_, w) in words text do
    let c := w.front
    let token ←
      if w == "Type" || w == "Sort" || w == "Prop" then
        pure (some (Tokens.ty "type", Tokens.modBit "defaultLibrary"))
      else if c.isDigit then pure (some (Tokens.ty "number", 0))
      else if c == '"' then pure (some (Tokens.ty "string", 0))
      else if keywords.contains w then pure (some (Tokens.ty "keyword", 0))
      else if isIdFirst c then
        -- A word under a tag is what the tag says; `max` in a universe is no constant.
        if let some info := info? then pure (ofInfo env info) else resolved w
      else if Tokens.punctuation.contains w then pure none
      else pure (some (Tokens.ty "operator", 0))
    if let some (type, mods) := token then
      out := out.push { start := offset + at_, length := w.length, type, mods }
  return out

/-- Tokens of the code a docstring quotes, as `x` or in a fenced block. -/
def docSpans (doc : String) : CoreM (Array Span) := do
  let cs := doc.toList.toArray
  let fence (i : Nat) := i + 2 < cs.size && cs[i]! == '`' && cs[i + 1]! == '`' && cs[i + 2]! == '`'
  let mut out := #[]
  let mut i := 0
  while i < cs.size do
    if fence i then
      -- Past the line of the fence, which can name a language.
      let mut a := i + 3
      while a < cs.size && cs[a]! != '\n' do a := a + 1
      let mut b := a
      while b < cs.size && !fence b do b := b + 1
      out := out ++ (← spans (String.ofList (cs.extract a b).toList) none a)
      i := b + 3
    else if cs[i]! == '`' then
      let a := i + 1
      let mut b := a
      while b < cs.size && cs[b]! != '`' && cs[b]! != '\n' do b := b + 1
      out := out ++ (← spans (String.ofList (cs.extract a b).toList) none a)
      i := b + 1
    else
      i := i + 1
  return out

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Result where
  /-- The signature or type. Empty when the hover is documentation only. -/
  code : String := ""
  spans : Array Span := #[]
  doc : String := ""
  docSpans : Array Span := #[]
  deriving FromJson, ToJson, RpcEncodable, Inhabited

private partial def pieces (infos : PrettyPrinter.InfoPerPos) (inner : Option Info)
    (acc : Array (String × Option Info)) : TaggedText (Nat × Nat) → Array (String × Option Info)
  | .text s => acc.push (s, inner)
  | .append xs => xs.foldl (pieces infos inner) acc
  | .tag (n, _) t => pieces infos ((infos.get? n).orElse fun _ => inner) acc t

private def fenceOpen := "```lean\n"
private def fenceClose := "\n```"

/-- Splits a hover in its code block and the rest, with tokens for each. -/
def ofFormat (f : FormatWithInfos) : CoreM Result := do
  let parts := pieces f.infos none #[] (TaggedText.prettyTagged f.fmt)
  let full := String.join (parts.map (·.1)).toList
  unless full.startsWith fenceOpen do
    return { doc := full, docSpans := ← docSpans full }
  let body := full.drop fenceOpen.length |>.toString
  let code := (body.splitOn fenceClose).headD ""
  let rest := body.drop (code.length + fenceClose.length) |>.toString
  let doc := (rest.dropWhile (fun c => c == '\n' || c == '*')).toString
  -- Tags are on the printed pieces. The fence is part of an untagged one, so pieces are cut
  -- to the code, and tokens count from its start.
  let first := fenceOpen.length
  let last := first + code.length
  let mut out := #[]
  let mut pos := 0
  for (text, info?) in parts do
    let stop := pos + text.length
    let a := max pos first
    let b := min stop last
    if a < b then
      out := out ++ (← spans ((text.drop (a - pos)).take (b - a)).toString info? (a - first))
    pos := stop
  return { code, spans := out, doc, docSpans := ← docSpans doc }

def handle (p : Params) : RequestM (RequestTask (Option Result)) := do
  let doc ← readDoc
  let text := doc.meta.text
  let hoverPos := text.lspPosToUtf8Pos p.position
  withWaitFindSnap doc (fun s => s.endPos > hoverPos) (notFoundX := pure none) fun snap => do
    -- The order of the stock hover: a parser's docstring, unless the info tree is more specific.
    let stack? := snap.stx.findStack? (·.getRange?.any (·.contains hoverPos))
    let stxDoc? ← match stack? with
      | some stack => stack.findSomeM? fun (stx, _) => do
        let .node _ kind _ := stx | pure none
        let docStr ← findDocString? snap.env kind
        return docStr.map (·, stx.getRange?.get!)
      | none => pure none
    if let some found := snap.infoTree.hoverableInfoAtM? (m := Id) hoverPos then
      if let some range := found.info.range? then
        if stxDoc?.all fun (_, stxRange) => stxRange.includes range then
          if let some f ← found.info.fmtHover? found.ctx then
            return some (← found.ctx.runCoreM (ofFormat f))
    if let some (d, _) := stxDoc? then
      return some (← RequestM.runCoreM snap do
        return { doc := d, docSpans := ← docSpans d })
    return none

/-- A printed piece of a goal or message, with the tag it stands under. -/
structure Piece where
  info : WithRpcRef InfoWithCtx
  text : String
  deriving RpcEncodable

structure PiecesParams where
  pieces : Array Piece
  deriving RpcEncodable

/-- Tokens of each piece, relative to it. -/
def handlePieces (p : PiecesParams) : RequestM (RequestTask (Array (Array Span))) :=
  RequestM.asTask do
    p.pieces.mapM fun piece => do
      let i := piece.info.val
      i.ctx.runCoreM (spans piece.text (some i.info))

structure TextParams where
  position : Lsp.Position
  text : String
  deriving FromJson, ToJson, RpcEncodable

/-- Tokens of code with no tags, read in the scope at the position. -/
def handleText (p : TextParams) : RequestM (RequestTask (Array Span)) := do
  withWaitFindSnapAtPos p.position fun snap =>
    RequestM.runCoreM snap (spans p.text none)

builtin_initialize
  registerBuiltinRpcProcedure `Slender.hover Params (Option Result) handle
  registerBuiltinRpcProcedure `Slender.pieceTokens PiecesParams (Array (Array Span)) handlePieces
  registerBuiltinRpcProcedure `Slender.textTokens TextParams (Array Span) handleText

end Slender.Server.Hover
