import Slender.Server.Host
import Slender.Server.Shim
import Slender.Mcp
import Lean.Util.LakePath

unsafe def main (args : List String) : IO UInt32 := do
  match args with
  | "--worker" :: _ => Slender.Server.runWorker
  | "serve" :: rest => Slender.Server.runWatchdog rest
  | "setup-file" :: rest => Slender.Server.Shim.run ("setup-file" :: rest)
  | ["mcp"] => Slender.Mcp.run
  | "lake" :: rest =>
    -- The wrapped binary knows its Lean; an editor's PATH may not.
    let lake := (← IO.getEnv "SLENDER_REAL_LAKE").getD (← Lean.determineLakePath).toString
    (← IO.Process.spawn { cmd := lake, args := rest.toArray }).wait
  | ["keywords"] => Slender.Server.printKeywords
  | ["lean-version"] =>
    IO.println Lean.versionString
    return 0
  | _ =>
    IO.eprintln "usage: slender serve"
    return 2
