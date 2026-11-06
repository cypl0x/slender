-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
Shell commands as checked data.

`sh!"git clone https://github.com/{user}/{repo}.git"` looks like zx or dax, but like
xshell the template is parsed when Lean compiles it, so word boundaries are fixed before
any value exists and no value can ever need escaping. As in duct, the result is an
expression tree, which can be configured and inspected before it runs. No shell process is
involved at any point.

* a value alone in a word expands by type: `String` to one argument, `List`/`Array` to
  zero or more, `Option` to zero or one
* a value inside a word is spliced into that word
* `a | b`, `a && b`, `cmd > file` are operators; quote them to pass them as text
* template mistakes are compile errors

Pipelines buffer each stage in memory, which suits task scripts, not streaming.
-/
import Lean

namespace Slender.Sh

/-- One process. -/
structure Proc where
  prog : String
  args : Array String := #[]
  cwd : Option System.FilePath := none
  env : Array (String × Option String) := #[]
  deriving Inhabited

/-- A command expression. -/
inductive Cmd where
  | proc (p : Proc)
  | pipe (a b : Cmd)
  | seq (a b : Cmd)
  | toFile (a : Cmd) (path : System.FilePath)
  deriving Inhabited

/-- Expands an interpolated value that stands alone in a word. -/
class ToArgs (α : Type) where
  toArgs : α → Array String

variable {α : Type}

instance : ToArgs String := ⟨(#[·])⟩
instance : ToArgs System.FilePath := ⟨(#[·.toString])⟩
instance : ToArgs Nat := ⟨(#[toString ·])⟩
instance [ToArgs α] : ToArgs (List α) := ⟨fun xs => xs.foldl (· ++ ToArgs.toArgs ·) #[]⟩
instance [ToArgs α] : ToArgs (Array α) := ⟨fun xs => xs.foldl (· ++ ToArgs.toArgs ·) #[]⟩
instance [ToArgs α] : ToArgs (Option α) := ⟨fun x => x.elim #[] ToArgs.toArgs⟩

namespace Cmd

/-- Applies `f` to every process of the expression. -/
def mapProcs (f : Proc → Proc) : Cmd → Cmd
  | .proc p => .proc (f p)
  | .pipe a b => .pipe (a.mapProcs f) (b.mapProcs f)
  | .seq a b => .seq (a.mapProcs f) (b.mapProcs f)
  | .toFile a path => .toFile (a.mapProcs f) path

def withEnv (c : Cmd) (k v : String) : Cmd :=
  c.mapProcs fun p => { p with env := p.env.push (k, some v) }

def inDir (c : Cmd) (d : System.FilePath) : Cmd :=
  c.mapProcs fun p => { p with cwd := some d }

/-- Appends arguments to the last process. -/
def argv : Cmd → List String → Cmd
  | .proc p, as => .proc { p with args := p.args ++ as.toArray }
  | .pipe a b, as => .pipe a (b.argv as)
  | .seq a b, as => .seq a (b.argv as)
  | .toFile a path, as => .toFile (a.argv as) path

/-- Renders the command for logs. Not for execution. -/
partial def «show» : Cmd → String
  | .proc p => " ".intercalate (p.prog :: p.args.toList)
  | .pipe a b => s!"{a.show} | {b.show}"
  | .seq a b => s!"{a.show} && {b.show}"
  | .toFile a path => s!"{a.show} > {path}"

private def spawnArgs (p : Proc) : IO.Process.SpawnArgs :=
  { cmd := p.prog, args := p.args, cwd := p.cwd, env := p.env }

/-- The arguments to spawn a single process, for long-lived children. -/
def toSpawn : Cmd → IO.Process.SpawnArgs
  | .proc p => spawnArgs p
  | .pipe a _ | .seq a _ | .toFile a _ => a.toSpawn

/-- Runs with `input` on stdin, returning exit code and captured stdout. -/
partial def runCapturing (input : Option String) : Cmd → IO (UInt32 × String)
  | .proc p => do
    let child ← IO.Process.spawn { spawnArgs p with stdin := .piped, stdout := .piped }
    let (stdin, child) ← child.takeStdin
    if let some text := input then stdin.putStr text
    stdin.flush
    let out ← child.stdout.readToEnd
    return (← child.wait, out)
  | .pipe a b => do
    let (ca, oa) ← a.runCapturing input
    let (cb, ob) ← b.runCapturing (some oa)
    return (if ca != 0 then ca else cb, ob)
  | .seq a b => do
    let (ca, oa) ← a.runCapturing input
    if ca != 0 then return (ca, oa)
    let (cb, ob) ← b.runCapturing input
    return (cb, oa ++ ob)
  | .toFile a path => do
    let (ca, oa) ← a.runCapturing input
    IO.FS.writeFile path oa
    return (ca, "")

/-- Runs with inherited stdio and returns the exit code. -/
partial def status : Cmd → IO UInt32
  | .proc p => do return ← (← IO.Process.spawn (spawnArgs p)).wait
  | .seq a b => do
    let ca ← a.status
    if ca != 0 then return ca
    b.status
  | c => do
    let (code, out) ← c.runCapturing none
    IO.print out
    return code

/-- Runs and returns exit code and combined stdout and stderr of a process. -/
def capture (c : Cmd) : IO (UInt32 × String) := do
  match c with
  | .proc p =>
    let out ← IO.Process.output (spawnArgs p)
    return (out.exitCode, out.stdout ++ out.stderr)
  | _ => c.runCapturing none

/-- Runs and returns trimmed stdout, failing on a nonzero exit. -/
def text (c : Cmd) : IO String := do
  let (code, out) ← c.runCapturing none
  if code != 0 then throw (.userError s!"{c.show}: exit {code}")
  return out.trimAscii.toString

/-- Runs and returns the lines of stdout. -/
def lines (c : Cmd) : IO (List String) := do
  return (← c.text).splitOn "\n" |>.filter (!·.isEmpty)

end Cmd

/-! ## The template compiler -/

namespace Template
open Lean

private inductive Part where
  | lit (s : String)
  | value (t : Term)

private inductive Tok where
  /-- `alone` is set when the word is exactly one unquoted value. -/
  | word (parts : Array Part)
  | op (s : String)

private structure Lexer where
  toks : Array Tok := #[]
  parts : Array Part := #[]
  buf : String := ""
  /-- The current word exists even if empty, as in `""`. -/
  open_ : Bool := false
  quote : Option Char := none

private def Lexer.flushBuf (l : Lexer) : Lexer :=
  if l.buf.isEmpty then l else { l with parts := l.parts.push (.lit l.buf), buf := "" }

private def Lexer.endWord (l : Lexer) : Lexer :=
  let l := l.flushBuf
  if l.parts.isEmpty && !l.open_ then l
  else { l with toks := l.toks.push (.word l.parts), parts := #[], open_ := false }

private def lexChunk (l : Lexer) (s : String) : Except String Lexer := do
  let mut l := l
  let mut cs := s.toList
  while !cs.isEmpty do
    let c := cs.head!
    let next := cs.tail!
    if let some q := l.quote then
      if c == q then l := { l with quote := none }
      else l := { l with buf := l.buf.push c }
      cs := next
    else if c == '\'' || c == '"' then
      l := { l with quote := some c, open_ := true }
      cs := next
    else if c.isWhitespace then
      l := l.endWord
      cs := next
    else if c == '|' then
      l := { l.endWord with toks := l.endWord.toks.push (.op "|") }
      cs := next
    else if c == '&' && next.head? == some '&' then
      l := { l.endWord with toks := l.endWord.toks.push (.op "&&") }
      cs := next.tail!
    else if c == '>' then
      l := { l.endWord with toks := l.endWord.toks.push (.op ">") }
      cs := next
    else
      l := { l with buf := l.buf.push c }
      cs := next
  return l

private def wordArgs (parts : Array Part) : MacroM Term := do
  match parts with
  | #[.value t] => `(ToArgs.toArgs $t)
  | _ =>
    let ps ← parts.mapM fun
      | .lit s => pure (Syntax.mkStrLit s : Term)
      | .value t => `(toString $t)
    `(#[String.join [$ps,*]])

private def wordString (parts : Array Part) : MacroM Term := do
  let ps ← parts.mapM fun
    | .lit s => pure (Syntax.mkStrLit s : Term)
    | .value t => `(toString $t)
  `(String.join [$ps,*])

/-- Splits `toks` at the operator `op`, keeping order. -/
private def splitOp (toks : Array Tok) (op : String) : Array (Array Tok) := Id.run do
  let mut out := #[]
  let mut cur := #[]
  for t in toks do
    match t with
    | .op o =>
      if o == op then
        out := out.push cur
        cur := #[]
      else cur := cur.push t
    | _ => cur := cur.push t
  return out.push cur

private def stage (toks : Array Tok) : MacroM Term := do
  let parts := splitOp toks ">"
  if parts.size > 2 then Macro.throwError "sh!: a command has at most one `>`"
  let words := parts[0]!.filterMap fun
    | .word w => some w
    | .op _ => none
  if words.isEmpty then Macro.throwError "sh!: empty command"
  let first ← wordString words[0]!
  let rest ← words[1:].toArray.mapM wordArgs
  let init : Term ← `((#[] : Array String))
  let args ← rest.foldlM (init := init) fun acc w => `($acc ++ $w)
  let cmd : Term ← `(Cmd.proc { prog := $first, args := $args })
  if h : parts.size = 2 then
    let tgt := parts[1].filterMap fun
      | .word w => some w
      | .op _ => none
    unless tgt.size == 1 do Macro.throwError "sh!: `>` needs exactly one file"
    let path ← wordString tgt[0]!
    `(Cmd.toFile $cmd (System.FilePath.mk $path))
  else
    return cmd

private def foldOp (xs : Array Term) (mk : Term → Term → MacroM Term) : MacroM Term := do
  let mut acc := xs[0]!
  for x in xs[1:] do
    acc ← mk acc x
  return acc

private def compile (toks : Array Tok) : MacroM Term := do
  let seqs ← (splitOp toks "&&").mapM fun s => do
    let stages ← (splitOp s "|").mapM stage
    foldOp stages fun a b => `(Cmd.pipe $a $b)
  foldOp seqs fun a b => `(Cmd.seq $a $b)

/-- Template syntax: `sh!"prog {value} word{spliced}.txt | other"`. -/
scoped syntax:max "sh!" interpolatedStr(term) : term

macro_rules
  | `(sh!$i:interpolatedStr) => do
    let mut l : Lexer := {}
    for chunk in i.raw.getArgs do
      if let some s := chunk.isInterpolatedStrLit? then
        match lexChunk l s with
        | .ok l' => l := l'
        | .error e => Macro.throwErrorAt chunk e
      else
        let l' := l.flushBuf
        l := { l' with parts := l'.parts.push (.value ⟨chunk⟩) }
    if l.quote.isSome then Macro.throwError "sh!: unterminated quote"
    compile l.endWord.toks

end Template

/-! ## Reports -/

/-- Collects failed steps, so one run shows every problem. -/
structure Report where
  failures : IO.Ref (Array String)

def Report.new : IO Report := return { failures := ← IO.mkRef #[] }

def Report.fail (r : Report) (what : String) : IO Unit := do
  IO.eprintln s!"✗ {what}"
  r.failures.modify (·.push what)

/-- Runs one named step and records failure, without stopping. -/
def Report.step (r : Report) (name : String) (c : Cmd) : IO Unit := do
  IO.println s!"▸ {name}"
  try
    let code ← c.status
    if code != 0 then r.fail s!"{name}: exit {code}"
  catch e => r.fail s!"{name}: {e}"

/-- Prints the summary and returns the exit code. -/
def Report.finish (r : Report) : IO UInt32 := do
  let fails ← r.failures.get
  if fails.isEmpty then
    IO.println "all steps passed"
    return 0
  IO.eprintln s!"{fails.size} step(s) failed:"
  for f in fails do IO.eprintln s!"  {f}"
  return 1

end Slender.Sh
