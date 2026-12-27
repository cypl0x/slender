-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
import Slender.Server.Host
import Slender.Server.Shim
import Slender.Mcp
import Slender.Audit
import Slender.Version
import Lean.Util.LakePath

unsafe def main (args : List String) : IO UInt32 := do
  if let some text := Slender.helpAsked args then
    IO.println text
    return 0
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
  | ["version"] | ["--version"] | ["-version"] | ["-V"] =>
    IO.println (← Slender.describeVersion)
    return 0
  | ["help"] | ["help", "help"] | ["--help"] | ["-help"] | ["-h"] =>
    IO.println Slender.usage
    return 0
  | [] =>
    IO.eprintln Slender.usage
    return 2
  | other =>
    -- However many dashes: whoever asks for help should get it.
    match other, Slender.askedWord other with
    | [_], "help" => IO.println Slender.usage; return 0
    | [_], "version" => IO.println (← Slender.describeVersion); return 0
    | _, _ =>
      let hint := ((Slender.didYouMean other).map (s!"\nDid you mean: {·}")).getD ""
      IO.eprintln s!"slender: cannot make sense of: {" ".intercalate other}{hint}\n\n{Slender.usage}"
      return 2
