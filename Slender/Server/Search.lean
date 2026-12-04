-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Search and replace by syntax, as rust-analyzer's structural search and replace does it.

A pattern is Lean with placeholders: `$a + 0` is every sum whose right side is the literal
`0`, whatever stands for `$a`. It is parsed as Lean parses the file, with the notations of the
file, and compared with the syntax trees of the commands, so layout and comments make no
difference and `x + 0` inside a string or a comment is not found. A placeholder used twice
must stand for the same syntax both times. The template of a replacement names the
placeholders again; each is filled with the text it stood for, in parentheses where that
text is more than one token and the placeholder is not the whole template.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Parser

namespace Slender.Server.Search
open Lean Server RequestM

structure Params where
  position : Lsp.Position
  pattern : String
  /-- What to put in place of a match; empty when only searching. -/
  template : String
  deriving FromJson, ToJson, RpcEncodable

structure Hit where
  range : Lsp.Range
  text : String
  replacement : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure Result where
  ok : Bool
  message : String
  hits : Array Hit
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- What a placeholder becomes before parsing: an identifier no file would hold. -/
private def marker := "slenderPlaceholder_"

private def nameChar (c : Char) : Bool := c.isAlphanum || c == '_'

/-- Splits `s` at its placeholders: text, name, text, name, …, text. -/
private def pieces (s : String) : Array String := Id.run do
  let mut out := #[]
  let mut cur := ""
  let mut rest := s.toList
  repeat
    match rest with
    | [] => break
    | '$' :: tail =>
      let name := tail.takeWhile nameChar
      if name.isEmpty then
        cur := cur.push '$'
        rest := tail
      else
        out := (out.push cur).push (String.ofList name)
        cur := ""
        rest := tail.dropWhile nameChar
    | c :: tail =>
      cur := cur.push c
      rest := tail
  return out.push cur

/-- The texts between placeholders and the placeholders, put together by `f` on a name. -/
private def fill (ps : Array String) (f : String → String) : String := Id.run do
  let mut out := ""
  for h : i in [0:ps.size] do
    out := out ++ (if i % 2 == 0 then ps[i] else f ps[i])
  return out

private def placeholder? (n : Name) : Option String :=
  match n with
  | .str .anonymous s => if s.startsWith marker then some (s.drop marker.length).toString else none
  | _ => none

private abbrev Bindings := List (String × Syntax)

private partial def unify (pat stx : Syntax) (b : Bindings) : Option Bindings :=
  match pat with
  | .ident _ _ n _ =>
    match placeholder? n with
    | some v =>
      if stx.isAtom || stx.isOfKind nullKind || stx.getRange?.isNone then none
      else match b.lookup v with
        | some prev => if prev.structEq stx then some b else none
        | none => some ((v, stx) :: b)
    | none => if stx.isIdent && stx.getId == n then some b else none
  | .atom _ v => match stx with
    | .atom _ w => if v == w then some b else none
    | _ => none
  | .node _ k args => match stx with
    | .node _ k' args' =>
      if k != k' || args.size != args'.size then none
      else Id.run do
        let mut b := b
        for i in [0:args.size] do
          match unify args[i]! args'[i]! b with
          | some b' => b := b'
          | none => return none
        return some b
    | _ => none
  | .missing => if stx.isMissing then some b else none

/-- Every outermost match of `pat` in `stx`. -/
private partial def find (pat stx : Syntax) (acc : Array (Syntax × Bindings)) :
    Array (Syntax × Bindings) :=
  match unify pat stx [] with
  | some b => if stx.getRange?.isSome then acc.push (stx, b) else acc
  | none => stx.getArgs.foldl (fun acc s => find pat s acc) acc

/-- Whether the text of `stx` holds together wherever it is put: one token, or bracketed. -/
private def tight (stx : Syntax) : Bool :=
  let args := stx.getArgs
  stx.isIdent || stx.isAtom || (args.size == 1 && args[0]!.isAtom) ||
  (match (args[0]? : Option Syntax), (args.back? : Option Syntax) with
   | some (Syntax.atom _ o), some (Syntax.atom _ c) =>
     (o, c) ∈ [("(", ")"), ("[", "]"), ("{", "}"), ("⟨", "⟩"), ("#[", "]")]
   | _, _ => false)

def handle (p : Params) : RequestM (RequestTask Result) := do
  let doc ← readDoc
  let text := doc.meta.text
  let src := text.source
  let fail (message : String) : Result := { ok := false, message, hits := #[] }
  let patternPieces := pieces p.pattern
  let templatePieces := pieces p.template
  let known := (List.range patternPieces.size).filterMap fun i =>
    if i % 2 == 1 then patternPieces[i]? else none
  withWaitFindSnapAtPos p.position fun _ => do
    if p.pattern.trimAscii.isEmpty then return fail "The pattern is empty"
    -- The whole file is searched, with the notations it has at its end.
    let (snaps, _) := doc.cmdSnaps.waitAll.get
    let some last := snaps.getLast? | return fail "The file has no commands"
    for i in [0:templatePieces.size] do
      if i % 2 == 1 && !known.contains templatePieces[i]! then
        return fail s!"${templatePieces[i]!} is not in the pattern"
    let source := fill patternPieces (marker ++ ·)
    let parsed := [`term, `tactic, `command].findSome? fun cat =>
      (Parser.runParserCategory last.env cat source).toOption
    let some pat := parsed
      | return fail (match Parser.runParserCategory last.env `term source with
          | .error m => s!"The pattern {p.pattern} does not parse: {m}"
          | .ok _ => s!"The pattern {p.pattern} does not parse")
    let slice (s : Syntax) : String :=
      match s.getRange? with
      | some r => String.Pos.Raw.extract src r.start r.stop
      | none => ""
    let alone := templatePieces.size == 3 && templatePieces[0]!.isEmpty && templatePieces[2]!.isEmpty
    let mut hits := #[]
    for snap in snaps do
      for (stx, b) in find pat snap.stx #[] do
        let some r := stx.getRange? | continue
        let replacement := fill templatePieces fun name =>
          match b.lookup name with
          | some s => if alone || tight s then slice s else s!"({slice s})"
          | none => ""
        hits := hits.push { range := ⟨text.utf8PosToLspPos r.start, text.utf8PosToLspPos r.stop⟩
                            text := slice stx, replacement }
    return { ok := true, message := "", hits }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.search Params Result handle

end Slender.Server.Search
