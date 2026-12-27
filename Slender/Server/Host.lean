-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Hosts Lean's own watchdog and file worker inside the `slender` binary.

The watchdog finds its worker through `IO.appPath`, so `slender serve` and
`slender --worker <uri>` are one executable, and every handler registered in this
binary is live in the workers. Incremental, parallel elaboration comes unchanged from
`Lean.Language.Lean.process`.

The watchdog fixes its capabilities, so the first outgoing message is patched in a
stream wrapper to announce the extended legend and delta support.
-/
import Lean.Server.Watchdog
import Lean.Server.FileWorker
import Lean.Util.Path
import Slender.Server.Tokens
import Slender.Server.Fix
import Slender.Server.Query
import Slender.Server.Tree
import Slender.Server.Eval
import Slender.Server.Trace
import Slender.Server.Spec
import Slender.Server.Refute
import Slender.Server.Hover
import Slender.Server.Structure
import Slender.Server.Refactor
import Slender.Server.Expand
import Slender.Server.Describe
import Slender.Server.Imports
import Slender.Server.Move
import Slender.Server.Inspect
import Slender.Server.Search
import Slender.Server.Normal
import Slender.Server.Lint
import Slender.Server.Document
import Lean.Util.LakePath

namespace Slender.Server
open Lean

private def patchCapabilities (j : Json) : Json :=
  let legend := Json.mkObj [
    ("tokenTypes", toJson Tokens.tokenTypes),
    ("tokenModifiers", toJson Tokens.tokenModifiers)]
  let provider := Json.mkObj [
    ("legend", legend),
    ("full", Json.mkObj [("delta", true)]),
    ("range", true)]
  match j.getObjVal? "result" with
  | .ok result =>
    match result.getObjVal? "capabilities" with
    | .ok caps =>
      let caps := caps.setObjVal! "semanticTokensProvider" provider
      let caps := caps.setObjVal! "selectionRangeProvider" true
      j.setObjVal! "result" (result.setObjVal! "capabilities" caps)
    | .error _ => j
  | .error _ => j

/-- Rewrites one framed LSP message when it is the initialize response. -/
private def patchMessage (s : String) : String :=
  if !(s.find? "semanticTokensProvider").isSome then s else
  match (s.splitOn "\r\n\r\n") with
  | [_, body] =>
    match Json.parse body with
    | .ok j =>
      let out := (patchCapabilities j).compress
      s!"Content-Length: {out.utf8ByteSize}\r\n\r\n{out}"
    | .error _ => s
  | _ => s

private def patchedStdout (o : IO.FS.Stream) : BaseIO IO.FS.Stream := do
  let patched ← IO.mkRef false
  return { o with
    putStr := fun s => do
      if ← patched.get then o.putStr s else
      let s' := patchMessage s
      if s'.utf8ByteSize != s.utf8ByteSize || s' != s then patched.set true
      o.putStr s' }

@[extern c inline "({ extern int setenv(const char *, const char *, int); lean_io_result_mk_ok(lean_box(setenv(lean_string_cstr(#1), lean_string_cstr(#2), 1))); })"]
private opaque setEnvRaw (name value : @& String) : BaseIO Unit

/-- The environment Lake sets in the project of the working directory, empty outside one.

One call for every variable: Lake loads the workspace each time it runs, about a second in
Mathlib, and that second is spent before the first file opens. -/
private def lakeEnv (sysroot : System.FilePath) : IO (List (String × String)) := do
  let hasLake := (← System.FilePath.pathExists "lakefile.lean")
    || (← System.FilePath.pathExists "lakefile.toml")
  if !hasLake then return []
  try
    let out ← IO.Process.output { cmd := (sysroot / "bin" / "lake").toString, args := #["env"] }
    return out.stdout.splitOn "\n" |>.filterMap fun line =>
      match line.splitOn "=" with
      | name :: value@(_ :: _) => some (name, "=".intercalate value)
      | _ => none
  catch _ => return []

/-- `var` as `lake serve` would set it: what came in, then the project's, then `own`. -/
private def searchPath (lake : List (String × String)) (var : String) (own : List String := []) :
    IO String := do
  let inherited := (← IO.getEnv var).getD ""
  let project := (lake.lookup var).getD ""
  return ":".intercalate ([inherited, project] ++ own |>.filter (!·.isEmpty))

/-- Entry point of the language server process. -/
def runWatchdog (args : List String) : IO UInt32 := do
  let sysroot ← findSysroot
  initSearchPath sysroot
  -- `findWorkerPath` prefers `$LEAN_SYSROOT/bin/lean`, which `lake` exports, and that
  -- worker would lack every handler of this binary.
  setEnvRaw "LEAN_WORKER_PATH" (← IO.appPath).toString
  -- Workers then ask this binary for their imports, see `Slender.Server.Shim`.
  setEnvRaw "SLENDER_REAL_LAKE" (sysroot / "bin" / "lake").toString
  -- Where sources live, for jumping to definitions. Lean derives this from the location of its
  -- own binary and `lake serve` from the project, and this binary is neither in the toolchain
  -- nor started by Lake.
  let core := sysroot / "src" / "lean"
  let lake ← lakeEnv sysroot
  setEnvRaw "LEAN_SRC_PATH" (← searchPath lake "LEAN_SRC_PATH" [core.toString, (core / "lake").toString])
  -- Where oleans live. `lake setup-file` names the artifacts of the imports, but a worker in
  -- server mode of the module system also reads modules it does not list, through this path;
  -- `lake serve` sets it, and without it a Mathlib file finds no Mathlib.
  setEnvRaw "LEAN_PATH" (← searchPath lake "LEAN_PATH")
  setEnvRaw "LAKE" (← IO.appPath).toString
  let i ← IO.getStdin
  let o ← patchedStdout (← IO.getStdout)
  try
    Lean.Server.Watchdog.initAndRunWatchdog args i o
    IO.Process.forceExit 0
  catch err =>
    (← IO.getStderr).putStrLn s!"Watchdog error: {err}"
    IO.Process.forceExit 1

/-- Prints the word-like tokens of Lean's grammar, one per line. -/
unsafe def printKeywords : IO UInt32 := do
  initSearchPath (← findSysroot)
  enableInitializersExecution
  let env ← importModules #[{ module := `Lean }] {} (loadExts := true)
  let words := (Parser.getTokenTable env).values.filter fun t =>
    t.front?.any isIdFirst
  for w in words.qsort (· < ·) do IO.println w
  return 0

/-- Entry point of a per-file worker process, spawned by the watchdog as `--worker`. -/
unsafe def runWorker : IO UInt32 := do
  initSearchPath (← findSysroot)
  enableInitializersExecution
  Lean.Server.FileWorker.workerMain {}

end Slender.Server
