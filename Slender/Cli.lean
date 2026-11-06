-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
/-
A small declarative command line parser in the spirit of clap.

A command declares its flags and positional arguments and gets generated help. Parsing
never stops at the first problem: every error of one invocation is reported together.
-/
namespace Slender.Cli

structure Flag where
  long : String
  short : Option Char := none
  help : String := ""
  /-- `none` for a boolean switch, otherwise the name of the value. -/
  value : Option String := none

structure Positional where
  name : String
  help : String := ""
  required : Bool := true

/-- The result of a successful parse. -/
structure Parsed where
  flags : List (String × String) := []
  positionals : List (String × String) := []
  rest : List String := []

def Parsed.has (p : Parsed) (long : String) : Bool :=
  p.flags.any (·.1 == long)

def Parsed.flag? (p : Parsed) (long : String) : Option String :=
  p.flags.lookup long

def Parsed.arg? (p : Parsed) (name : String) : Option String :=
  p.positionals.lookup name

structure Command where
  name : String
  help : String := ""
  flags : List Flag := []
  args : List Positional := []
  /-- Accept arbitrary trailing arguments. -/
  variadic : Bool := false
  run : Parsed → IO UInt32 := fun _ => pure 0
  subcommands : List Command := []

private def pad (n : Nat) (s : String) : String :=
  s ++ String.ofList (List.replicate (n - s.length) ' ')

private def flagLine (f : Flag) : String :=
  let short := match f.short with
    | some c => s!"-{c}, "
    | none => "    "
  let value := match f.value with
    | some v => s!" <{v}>"
    | none => ""
  s!"  {pad 28 (short ++ "--" ++ f.long ++ value)}{f.help}"

def Command.usage (c : Command) (path : String := c.name) : String :=
  let args := " ".intercalate <| c.args.map fun a =>
    if a.required then s!"<{a.name}>" else s!"[{a.name}]"
  let head := s!"{c.help}\n\nusage: {path}" ++
    (if c.flags.isEmpty then "" else " [flags]") ++
    (if c.subcommands.isEmpty then "" else " <command>") ++
    (if args.isEmpty then "" else " " ++ args) ++ "\n"
  let subs := if c.subcommands.isEmpty then "" else
    "\ncommands:\n" ++ "\n".intercalate
      (c.subcommands.map fun s => s!"  {pad 28 s.name}{s.help}") ++ "\n"
  let positional := if c.args.isEmpty then "" else
    "\narguments:\n" ++ "\n".intercalate
      (c.args.map fun a => s!"  {pad 28 a.name}{a.help}") ++ "\n"
  let flags := if c.flags.isEmpty then "" else
    "\nflags:\n" ++ "\n".intercalate (c.flags.map flagLine) ++ "\n"
  head ++ subs ++ positional ++ flags

private structure State where
  parsed : Parsed := {}
  errors : Array String := #[]
  pos : List Positional

private partial def parseArgs (c : Command) : List String → State → State
  | [], st =>
    let missing := st.pos.filter (·.required)
    { st with errors := st.errors ++ (missing.map fun a => s!"missing argument <{a.name}>").toArray }
  | "--" :: rest, st => { st with parsed.rest := st.parsed.rest ++ rest }
  | arg :: rest, st =>
    let flag? :=
      if arg.startsWith "--" then c.flags.find? (fun f => "--" ++ f.long == arg)
      else if arg.length == 2 && arg.startsWith "-" then
        c.flags.find? (fun f => f.short.any (fun s => s!"-{s}" == arg))
      else none
    match flag? with
    | some f =>
      match f.value, rest with
      | none, _ => parseArgs c rest { st with parsed.flags := (f.long, "") :: st.parsed.flags }
      | some _, v :: rest' =>
        parseArgs c rest' { st with parsed.flags := (f.long, v) :: st.parsed.flags }
      | some v, [] =>
        parseArgs c [] { st with errors := st.errors.push s!"--{f.long} needs a value <{v}>" }
    | none =>
      if arg.startsWith "-" && arg.length > 1 then
        parseArgs c rest { st with errors := st.errors.push s!"unknown flag {arg}" }
      else
        match st.pos with
        | a :: more =>
          parseArgs c rest { st with
            pos := more, parsed.positionals := (a.name, arg) :: st.parsed.positionals }
        | [] =>
          if c.variadic then parseArgs c rest { st with parsed.rest := st.parsed.rest ++ [arg] }
          else parseArgs c rest { st with errors := st.errors.push s!"unexpected argument {arg}" }

/-- Parses `args` and runs the selected command. -/
partial def Command.main (c : Command) (args : List String) (path : String := c.name) : IO UInt32 := do
  match args with
  | "--help" :: _ | "-h" :: _ =>
    IO.println (c.usage path)
    return 0
  | sub :: rest =>
    if let some s := c.subcommands.find? (·.name == sub) then
      return ← s.main rest s!"{path} {sub}"
  | [] => pure ()
  if !c.subcommands.isEmpty && args.isEmpty then
    IO.println (c.usage path)
    return 2
  let st := parseArgs c args { pos := c.args }
  let errors := if c.subcommands.isEmpty then st.errors else
    match args with
    | sub :: _ => #[s!"unknown command {sub}"]
    | [] => st.errors
  if !errors.isEmpty then
    for e in errors do IO.eprintln s!"error: {e}"
    IO.eprintln s!"\n{c.usage path}"
    return 2
  c.run st.parsed

end Slender.Cli
