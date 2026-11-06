-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Where a run can be recorded.

Lean's interpreter has no hook for stopping, so the debugger records instead: a print goes
before each statement of a `do` block, in the private copy `Slender.eval` runs, and the client
replays the recording in both directions.

The prints go to a file, not to standard output. Lean gathers that into a single message, and a
loop that prints for a second makes one too large to ever finish. A file can be measured, so
each print first checks both its size and the time.

What each print shows comes from the elaborator, not from reading the source. A statement's
first term carries its local context, so the variables are exactly those in scope there, and
only those Lean can print.
-/
import Lean.Server.Rpc.RequestHandling
import Lean.Server.Requests
import Lean.Server.InfoUtils
import Lean.Meta.SynthInstance
import Lean.Meta.AppBuilder

namespace Slender.Server.Trace
open Lean Elab Server RequestM

structure Params where
  position : Lsp.Position
  /-- Also the declarations above, so that a run can be followed into its callees. -/
  whole : Bool := false
  /-- How long a recording may run. -/
  seconds : Nat := 10
  deriving FromJson, ToJson, RpcEncodable

structure Point where
  line : Nat
  /-- The statements to insert before that line. -/
  text : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

structure Result where
  points : Array Point
  /-- The file of the recording, which `Slender.eval` reads back and removes. -/
  recording : String
  deriving FromJson, ToJson, RpcEncodable, Inhabited

/-- Bytes of a recording, enough for about a hundred thousand steps. -/
def recordingLimit : Nat := 2000000

/-- The statements recording `line` with `vars`, each a name and how to print it. -/
def statements (path : String) (deadline line indent : Nat) (vars : Array (String × String)) :
    String :=
  let pad := String.ofList (List.replicate indent ' ')
  let file := path.quote
  let fields := vars.foldl (init := "") fun acc (name, show_) =>
    acc ++ s!"\\x02{name}\\x03" ++ "{" ++ show_ ++ "}"
  let stop := "throw (IO.userError \"the recording reached its limit\")"
  pad ++ s!"((do if (← IO.monoMsNow) > {deadline} || " ++
    s!"(← (System.FilePath.mk {file}).metadata).byteSize > {recordingLimit} then {stop}) : IO Unit)\n" ++
    pad ++ s!"((IO.FS.withFile {file} .append fun h => h.putStrLn s!\"\\x01{line}{fields}\\x04\") : IO Unit)"

/-- The start of each statement that opens its line, the only place a line can go before. -/
def statementStarts (text : FileMap) (stx : Syntax) :
    Array (String.Pos.Raw × String.Pos.Raw × Lsp.Position) := Id.run do
  let mut out := #[]
  for s in stx.topDown do
    if s.getKind != `Lean.Parser.Term.doSeqItem then continue
    let (some a, some b) := (s.getPos?, s.getTailPos?) | continue
    let p := text.utf8PosToLspPos a
    let before := String.Pos.Raw.extract text.source (text.lspPosToUtf8Pos ⟨p.line, 0⟩) a
    if before.all (· == ' ') then out := out.push (a, b, p)
  return out

/-- How to print a value of `type`, if Lean knows one. -/
def showOf (name : String) (type : Expr) : MetaM (Option String) := do
  let usable (cls : Name) : MetaM Bool := do
    try
      return (← Meta.synthInstance? (← Meta.mkAppM cls #[type])).isSome
    catch _ => return false
  if ← usable ``Repr then return some s!"repr {name}"
  if ← usable ``ToString then return some s!"toString {name}"
  return none

/-- Whether a print can run in the monad of `constant`, which `IO` must lift into. -/
def runsIO (constant : Name) : MetaM Bool := do
  let some info := (← getEnv).find? constant | return false
  -- Not the reducing telescope: it would unfold `IO` itself, which is a function underneath.
  Meta.forallTelescope info.type fun _ body => do
    unless body.isApp do return false
    try
      let lift ← Meta.mkAppOptM ``MonadLiftT #[mkConst ``IO, body.appFn!]
      return (← Meta.synthInstance? lift).isSome
    catch _ => return false

/-- The variables a term sees, the latest binding of each name. -/
def variables (ci : ContextInfo) (ti : TermInfo) : IO (Array (String × String)) :=
  ci.runMetaM ti.lctx do
    let mut seen : NameSet := {}
    let mut out := #[]
    for decl in ti.lctx.decls.toList.reverse do
      let some decl := decl | continue
      if decl.isAuxDecl || decl.isImplementationDetail || decl.userName.hasMacroScopes then continue
      if seen.contains decl.userName then continue
      seen := seen.insert decl.userName
      let name := decl.userName.toString
      if let some show_ ← showOf name (← instantiateMVars decl.type) then
        out := out.push (name, show_)
    return out.reverse

/-- The statements of one command that can print, each with what it can print. -/
def pointsOf (text : FileMap) (snap : Snapshots.Snapshot) (path : String) (deadline : Nat) :
    IO (Array Point) := do
  let tree := snap.infoTree
  let terms := tree.foldInfo (init := #[]) fun ci info acc =>
    match info with
    | .ofTermInfo ti =>
      match ti.stx.getPos? with
      | some pos => acc.push (pos, ci, ti)
      | none => acc
    | _ => acc
  let binders := terms.filterMap fun (_, ci, ti) =>
    if ti.isBinder && ti.expr.isConst then some (ci, ti.expr.constName!) else none
  let mut lifts := false
  for (ci, c) in binders do
    -- The info was recorded before the declaration entered the environment.
    if ← ({ ci with env := snap.env } : ContextInfo).runMetaM {} (runsIO c) then lifts := true
  unless lifts do return #[]
  let mut out := #[]
  for (start, stop, at_) in statementStarts text snap.stx do
    let inside := terms.filter fun (pos, _, _) => start ≤ pos && pos < stop
    let some (_, ci, ti) := inside.foldl (init := none) (fun best t =>
      match best with
      | some b => if t.1 < b.1 then some t else some b
      | none => some t) | continue
    let vars ← variables ci ti
    out := out.push { line := at_.line,
                      text := statements path deadline at_.line at_.character vars }
  return out

def handle (p : Params) : RequestM (RequestTask Result) := do
  let doc ← readDoc
  let text := doc.meta.text
  let deadline := (← IO.monoMsNow) + p.seconds * 1000
  withWaitFindSnapAtPos p.position fun snap => do
    let pos := text.lspPosToUtf8Pos p.position
    let snaps := if p.whole then (doc.cmdSnaps.waitUntil (·.endPos >= pos)).get.1.toArray
      else #[snap]
    let (handle, file) ← IO.FS.createTempFile
    handle.flush
    let path := file.toString
    let mut out := #[]
    for s in snaps do
      out := out ++ (← pointsOf text s path deadline)
    if out.isEmpty then IO.FS.removeFile file
    return { points := out.qsort (·.line < ·.line), recording := path }

builtin_initialize
  registerBuiltinRpcProcedure `Slender.tracePoints Params Result handle

end Slender.Server.Trace
