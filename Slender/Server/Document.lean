-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
The documentation of a file as one document, in the order of the source.

Docstrings are taken from the environment and not from the text, so those in Verso come
elaborated: a role is what it stands for, a footnote is in place, and what Lean rejects is not
there. Lean itself renders them as Markdown, the form that plain docstrings are in already.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.DocString
import Slender.Server.Hover

namespace Slender.Server.Document
open Lean Server RequestM Elab Meta

structure Params where
  position : Lsp.Position
  deriving FromJson, ToJson, RpcEncodable

structure Item where
  /-- Line of the declaration, or of the module documentation, from zero. -/
  line : Nat
  /-- The signature of the declaration, empty for module documentation. -/
  code : String := ""
  spans : Array Hover.Span := #[]
  doc : String
  docSpans : Array Hover.Span := #[]
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- A part of the module documentation in Verso, as Markdown. Rendering became monadic after
Lean 4.30, where it gives the string itself. -/
private def ofSnippet (s : VersoModuleDocs.Snippet) : CoreM String :=
  by first
    | exact Doc.MarkdownM.run' (Doc.ToMarkdown.toMarkdown s)
    | exact pure (Doc.MarkdownM.run' (Doc.ToMarkdown.toMarkdown s))

private def ofDecl (n : Name) (line : Nat) (doc : String) : MetaM Item := do
  let shown : CoreM Hover.Result := do
    let f ← (PrettyPrinter.ppSignature n).run'
    Hover.ofFormat { f with fmt := "```lean\n" ++ f.fmt ++ "\n```" }
  let code ← try shown catch _ => pure { code := n.toString }
  return { line, code := code.code, spans := code.spans, doc, docSpans := ← Hover.docSpans doc }

/-- What the file at the end of which this runs documents. -/
def items : MetaM (Array Item) := do
  let env ← getEnv
  let mut out := #[]
  for d in (getMainModuleDoc env).toArray do
    out := out.push { line := d.declarationRange.pos.line - 1, doc := d.doc.trimAscii.toString
                      docSpans := ← Hover.docSpans d.doc.trimAscii.toString : Item }
  for s in (getMainVersoModuleDocs env).snippets.toArray do
    let doc ← ofSnippet s
    out := out.push { line := s.declarationRange.pos.line - 1, doc
                      docSpans := ← Hover.docSpans doc : Item }
  let own := env.constants.map₂.foldl (fun (acc : Array Name) n _ => acc.push n) #[]
  for n in own do
    if n.isInternalDetail then continue
    let some doc ← findSimpleDocString? env n (includeBuiltin := false) | continue
    let some r ← findDeclarationRanges? n | continue
    out := out.push (← ofDecl n (r.selectionRange.pos.line - 1) doc.trimAscii.toString)
  return out.qsort fun a b => a.line < b.line

def handle (_ : Params) : RequestM (RequestTask (Array Item)) := do
  let doc ← readDoc
  RequestM.mapTaskCostly doc.cmdSnaps.waitAll fun (snaps, _) => do
    let some last := snaps.getLast? | return #[]
    RequestM.runTermElabM last items

builtin_initialize
  registerBuiltinRpcProcedure `Slender.document Params (Array Item) handle

end Slender.Server.Document
