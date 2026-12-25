-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
import Slender.Server.Host
import Slender.Server.Shim
import Slender.Mcp
import Slender.Audit
import Lean.Util.LakePath

unsafe def main (args : List String) : IO UInt32 := do
  match args with
  | "--worker" :: _ => Slender.Server.runWorker
  | "serve" :: rest => Slender.Server.runWatchdog rest
  | "setup-file" :: rest => Slender.Server.Shim.run ("setup-file" :: rest)
  | ["mcp"] => Slender.Mcp.run
  | "lean" :: rest =>
    -- As with `lake` below: an editor's PATH may hold no Lean.
    let sysroot ← Lean.findSysroot
    (← IO.Process.spawn { cmd := (sysroot / "bin" / "lean").toString, args := rest.toArray }).wait
  | ["audit", file] => Slender.Audit.run file
  | "lake" :: rest =>
    -- The wrapped binary knows its Lean; an editor's PATH may not.
    let lake := (← IO.getEnv "SLENDER_REAL_LAKE").getD
      ((← Lean.findSysroot) / "bin" / "lake").toString
    (← IO.Process.spawn { cmd := lake, args := rest.toArray }).wait
  | ["keywords"] => Slender.Server.printKeywords
  | ["lean-version"] =>
    IO.println Lean.versionString
    return 0
  | ["lean-commit"] =>
    -- Empty for a Lean that reads the .olean files of every build of its version.
    IO.println Lean.githash
    return 0
  | _ =>
    IO.eprintln "usage: slender serve"
    return 2
