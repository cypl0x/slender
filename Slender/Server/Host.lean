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
import Slender.Server.Structure
import Slender.Server.Refactor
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

/-- Entry point of the language server process. -/
def runWatchdog (args : List String) : IO UInt32 := do
  let sysroot ← findSysroot
  initSearchPath sysroot
  -- `findWorkerPath` prefers `$LEAN_SYSROOT/bin/lean`, which `lake` exports, and that
  -- worker would lack every handler of this binary.
  setEnvRaw "LEAN_WORKER_PATH" (← IO.appPath).toString
  -- Workers then ask this binary for their imports, see `Slender.Server.Shim`.
  setEnvRaw "SLENDER_REAL_LAKE" (sysroot / "bin" / "lake").toString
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
