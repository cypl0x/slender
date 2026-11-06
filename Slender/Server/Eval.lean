-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Evaluation at a point of the document, nothing written to it.

The text is checked as a command after the command at the position, with that command's
environment. `#check`, `#print`, `#reduce` go through as they are; anything else is `#eval`ed.

Logpoints serve the debugger: each one is a line of source to insert before a line of the file.
They go into a private copy, the commands they touch are elaborated from the snapshot before
them, and the evaluation runs on that. Lean's interpreter has no hook for stopping, so this
observes a running program without pausing it. See `Slender.Server.Trace`.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Slender.Server.Verify
import Lean.Elab.ErrorExplanation
import Lean.ToExpr

namespace Slender.Server.Eval
open Lean Server RequestM

structure Logpoint where
  line : Nat
  text : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure Params where
  position : Lsp.Position
  text : String
  logpoints : Array Logpoint := #[]
  /-- A file the logpoints write to, returned before the output and removed. Optional in
  JSON too: a derived parser requires every field that is not an `Option`. -/
  recording : Option String := none
  deriving FromJson, ToJson, RpcEncodable

structure Result where
  ok : Bool
  output : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Inserts each logpoint at the start of its line, in the part of `src` before `stop`. -/
def insertAll (text : FileMap) (stop : String.Pos.Raw) (points : Array Logpoint) : String := Id.run do
  let src := text.source
  let sorted := points.qsort (·.line < ·.line)
  let mut out := ""
  let mut from_ : String.Pos.Raw := 0
  for p in sorted do
    let at_ := text.lspPosToUtf8Pos ⟨p.line, 0⟩
    if at_ < stop then
      out := out ++ String.Pos.Raw.extract src from_ at_ ++ p.text ++ "\n"
      from_ := at_
  return out ++ String.Pos.Raw.extract src from_ stop

def handle (p : Params) : RequestM (RequestTask Result) := do
  let doc ← readDoc
  let text := doc.meta.text
  withWaitFindSnapAtPos p.position fun snap => do
    let command := if p.text.startsWith "#" then p.text else s!"#eval {p.text}"
    let stop := snap.mpState.pos
    let firstLine := (p.logpoints.map (·.line)).foldl min p.position.line
    let first := text.lspPosToUtf8Pos ⟨firstLine, 0⟩
    -- Start before the first changed command; `snap` is finished, so the prefix is too.
    let (snaps, _) := (doc.cmdSnaps.waitUntil (·.endPos >= first)).get
    let list := snaps.toArray
    let base := if p.logpoints.isEmpty then snap
      else if h : list.size ≥ 2 then list[list.size - 2] else snap
    let source := s!"{insertAll text stop p.logpoints}\n{command}\n"
    let v ← Verify.check base source doc.meta.mod.toString ⟨source.utf8ByteSize⟩
    let ok := v.errors == 0
    -- A recording is worth having up to the point where the run failed.
    let out := if ok then v.infos
      else if p.logpoints.isEmpty then v.errorTexts else v.infos ++ v.errorTexts
    let recorded ← match p.recording with
      | none => pure ""
      | some file =>
        let text ← IO.FS.readFile file
        IO.FS.removeFile file
        pure text
    return { ok, output := recorded ++ "\n".intercalate out.toList }

structure TextParams where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure TextResult where
  text : String
  version : Nat
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- The document as the server holds it, for testing that client and server agree. -/
def handleText (_ : TextParams) : RequestM (RequestTask TextResult) := do
  let doc ← readDoc
  return .pure { text := doc.meta.text.source, version := doc.meta.version }

structure ExplainParams where
  position : Lsp.Position
  code : String
  deriving FromJson, ToJson, RpcEncodable

structure ExplainResult where
  summary : String
  doc : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Summaries of Lean's named errors, read while this file compiles. -/
elab "errorExplanationTable%" : term => do
  let entries := (errorExplanationExt.getState (← getEnv)).toList.map fun (name, e) =>
    (name.toString, e.metadata.summary)
  return toExpr entries

/--
Baked in, because a worker sees explanations only when its file happens to import them, and it
cannot load them itself. Lean ships summaries; the long text is in the online manual.
-/
def explanationTable : List (String × String) := errorExplanationTable%

/-- What Lean says about a named error. -/
def handleExplain (p : ExplainParams) : RequestM (RequestTask ExplainResult) :=
  return .pure {
    summary := (explanationTable.lookup p.code).getD "Lean has no explanation for this error."
    doc := "" }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.explain ExplainParams ExplainResult handleExplain
  registerBuiltinRpcProcedure `Slender.documentText TextParams TextResult handleText
  registerBuiltinRpcProcedure `Slender.eval Params Result handle

end Slender.Server.Eval
