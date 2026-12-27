-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Lean for AI agents: an MCP server over stdio.

It starts `slender serve` for a project and talks LSP to it, so an agent sees what a person
sees in Emacs: real diagnostics, real goals, and suggestions that were elaborated before they
are offered. An agent that checks a proof with these tools does not have to guess.
-/
import Lean.Data.Lsp.Communication
import Lean.Data.Lsp.Extra
import Slender.Version

namespace Slender.Mcp
open Lean Lsp JsonRpc

structure Client where
  stdin : IO.FS.Stream
  stdout : IO.FS.Stream
  /-- Ends the server. -/
  kill : IO Unit
  nextId : IO.Ref Nat
  /-- Latest diagnostics per URI. -/
  diagnostics : IO.Ref (Std.HashMap String (Array Json))
  /-- Open documents: text and version. -/
  docs : IO.Ref (Std.HashMap String (String × Nat))

private def structured (j : Json) : Option Json.Structured :=
  match j with
  | .obj o => some (.obj o)
  | .arr a => some (.arr a)
  | _ => none

private def note (c : Client) (method : String) (params? : Option Json.Structured) : IO Unit := do
  if method == "textDocument/publishDiagnostics" then
    if let some (.obj o) := params? then
      let j := Json.obj o
      if let .ok uri := j.getObjValAs? String "uri" then
        if let .ok ds := j.getObjValAs? (Array Json) "diagnostics" then
          c.diagnostics.modify (·.insert uri ds)

/-- Sends a request and serves everything else until its answer arrives. -/
partial def Client.request (c : Client) (method : String) (params : Json) : IO Json := do
  let n ← c.nextId.modifyGet fun n => (n, n + 1)
  let id : RequestID := .num n
  c.stdin.writeLspMessage (.request id method (structured params))
  c.stdin.flush
  let rec loop : IO Json := do
    match ← c.stdout.readLspMessage with
    | .response rid result => if rid == id then return result else loop
    | .responseError rid _ message _ =>
      if rid == id then throw (.userError message) else loop
    | .request rid _ _ =>
      -- Refresh requests and watchers: nothing to do without an editor.
      c.stdin.writeLspMessage (.response rid .null)
      c.stdin.flush
      loop
    | .notification m p =>
      note c m p
      loop
  loop

def Client.notify (c : Client) (method : String) (params : Json) : IO Unit := do
  c.stdin.writeLspMessage (.notification method (structured params))
  c.stdin.flush

def uriOf (file : String) : IO String := do
  let abs ← IO.FS.realPath file
  return s!"file://{abs}"

/-- Makes the server see `file` as it is on disk now, and waits until it is checked. -/
def Client.sync (c : Client) (file : String) : IO String := do
  let uri ← uriOf file
  let text ← IO.FS.readFile file
  let docs ← c.docs.get
  let version ← match docs[uri]? with
    | none =>
      c.notify "textDocument/didOpen" <| json% {
        textDocument: {uri: $uri, languageId: "lean4", version: 1, text: $text}}
      pure 1
    | some (old, v) =>
      if old == text then pure v else
        c.notify "textDocument/didChange" <| json% {
          textDocument: {uri: $uri, version: $(v + 1)}, contentChanges: [{text: $text}]}
        pure (v + 1)
  c.docs.modify (·.insert uri (text, version))
  discard <| c.request "textDocument/waitForDiagnostics" (json% {uri: $uri, version: $version})
  return uri

/-- Calls an RPC procedure of the worker for `uri`. -/
def Client.rpc (c : Client) (uri : String) (line col : Nat) (method : String) (params : Json) :
    IO Json := do
  let session ← c.request "$/lean/rpc/connect" (json% {uri: $uri})
  let sessionId := (session.getObjVal? "sessionId").toOption.getD .null
  c.request "$/lean/rpc/call" <| json% {
    textDocument: {uri: $uri}, position: {line: $line, character: $col},
    sessionId: $sessionId, method: $method, params: $params}

private def str (j : Json) (key : String) : String :=
  (j.getObjValAs? String key).toOption.getD ""

private def nat (j : Json) (key : String) : Nat :=
  (j.getObjValAs? Nat key).toOption.getD 0

private def field (j : Json) (key : String) : Json :=
  (j.getObjVal? key).toOption.getD .null

private def showDiagnostic (d : Json) : String :=
  let start := field (field d "range") "start"
  let sev := match nat d "severity" with
    | 1 => "error"
    | 2 => "warning"
    | _ => "info"
  s!"{nat start "line" + 1}:{nat start "character"} {sev}: {str d "message"}"

/-- Tools take 1-based lines, as people and compilers count. -/
private def position (args : Json) : Nat × Nat :=
  (nat args "line" - 1, nat args "column")

private def codeActions (c : Client) (uri : String) (line col : Nat) (only : Option String) :
    IO (Array Json) := do
  let ds := ((← c.diagnostics.get)[uri]?.getD #[]).filter fun d =>
    nat (field (field d "range") "start") "line" == line
  let pos := json% {line: $line, character: $col}
  let onlyJson := match only with
    | some k => toJson #[k]
    | none => Json.null
  let context := Json.mkObj <| [("diagnostics", toJson ds)] ++
    (if only.isSome then [("only", onlyJson)] else [])
  let r ← c.request "textDocument/codeAction" <| Json.mkObj [
    ("textDocument", json% {uri: $uri}),
    ("range", json% {start: $pos, «end»: $pos}),
    ("context", context)]
  return (r.getArr?.toOption.getD #[]).filter fun a =>
    let t := str a "title"
    t.startsWith "✓" || t.startsWith "✗" || t.startsWith "→"

private def showActions (actions : Array Json) (empty : String) : String :=
  if actions.isEmpty then empty else "\n".intercalate (actions.map (str · "title")).toList

/-- One tool: its schema and what it does. -/
structure Tool where
  name : String
  description : String
  properties : List (String × String)
  run : Client → Json → IO String

private def fileProp : String × String := ("file", "Path of a .lean file")
private def lineProp : String × String := ("line", "1-based line")
private def colProp : String × String := ("column", "0-based column")

def tools : List Tool := [
  { name := "lean_check"
    description := "Check a Lean file and list its diagnostics. Empty means no message at all."
    properties := [fileProp]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let ds := (← c.diagnostics.get)[uri]?.getD #[]
      return if ds.isEmpty then "no diagnostics"
        else "\n".intercalate (ds.map showDiagnostic).toList },
  { name := "lean_goal"
    description := "The proof goal at a position."
    properties := [fileProp, lineProp, colProp]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let (l, col) := position a
      let r ← c.request "$/lean/plainGoal" <| json% {
        textDocument: {uri: $uri}, position: {line: $l, character: $col}}
      return if r.isNull then "no goal here" else str r "rendered" },
  { name := "lean_fixes"
    description := "Fixes for the line. Each was elaborated first: none leaves an error or a new sorry."
    properties := [fileProp, lineProp, colProp]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let (l, col) := position a
      return showActions (← codeActions c uri l col none) "no verified fix" },
  { name := "lean_finish"
    description := "Ways to finish the proof from this line, verified, or a counterexample."
    properties := [fileProp, lineProp, colProp]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let (l, col) := position a
      return showActions (← codeActions c uri l col (some "source.slender.finish")) "nothing found" },
  { name := "lean_next_step"
    description := "Tactics that work on this line, each with the goal it leaves."
    properties := [fileProp, lineProp, colProp]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let (l, col) := position a
      return showActions (← codeActions c uri l col (some "source.slender.step")) "no step works" },
  { name := "lean_search"
    description := "Search constants. Comma separated terms, all must hold, '-' before one excludes: a constant or part of a name ('Nat.add, comm'), a pattern in the type ('_ * (_ + _)', '?a + ?b = ?b + ?a'), '⊢ _ < _' for the conclusion, ': Nat → Bool' for the whole type, ':simp' for simp lemmas, and for the goal at the position ':intro', ':solves', ':elim', ':dest'."
    properties := [fileProp, lineProp, colProp, ("query", "Search terms")]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let (l, col) := position a
      let r ← c.rpc uri l col "Slender.query" <| json% {
        query: $(str a "query"), position: {line: $l, character: $col}}
      let hits := r.getArr?.toOption.getD #[]
      return if hits.isEmpty then "nothing found" else
        "\n".intercalate (hits.map fun h => s!"{str h "name"} : {str h "type"}").toList },
  { name := "lean_eval"
    description := "Evaluate an expression or #check in the environment at a line, file unchanged."
    properties := [fileProp, lineProp, ("text", "Expression or command")]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let (l, col) := position a
      let r ← c.rpc uri l col "Slender.eval" <| json% {
        position: {line: $l, character: $col}, text: $(str a "text"), logpoints: []}
      return str r "output" },
  { name := "lean_audit"
    description := "Axioms behind each declaration of a file, including sorry through dependencies."
    properties := [fileProp]
    run := fun c a => do
      let uri ← c.sync (str a "file")
      let text := (← c.docs.get)[uri]?.map (·.1) |>.getD ""
      let last := (text.splitOn "\n").length - 2
      let r ← c.rpc uri last 0 "Slender.audit" (json% {position: {line: $last, character: 0}})
      let items := r.getArr?.toOption.getD #[]
      let row (i : Json) : String :=
        let ax := (((field i "axioms").getArr?.toOption.getD #[]).filterMap
          (·.getStr?.toOption)).toList
        s!"{str i "name"} ({str i "kind"}): {if ax.isEmpty then "no axioms" else ", ".intercalate ax}"
      return "\n".intercalate (items.map row).toList }]

private def toolSchema (t : Tool) : Json :=
  let props := t.properties.map fun (k, d) =>
    (k, Json.mkObj [("type", if k == "line" || k == "column" then "integer" else "string"),
                    ("description", d)])
  Json.mkObj [
    ("name", t.name), ("description", t.description),
    ("inputSchema", Json.mkObj [
      ("type", "object"), ("properties", Json.mkObj props),
      ("required", toJson (t.properties.map (·.1)))])]

private def callTool (c : Client) (params : Json) : IO Json := do
  let name := str params "name"
  let args := field params "arguments"
  let (text, failed) ← match tools.find? (·.name == name) with
    | none => pure (s!"unknown tool {name}", true)
    | some t =>
      try pure (← t.run c args, false)
      catch e => pure (toString e, true)
  return Json.mkObj [
    ("content", toJson #[Json.mkObj [("type", "text"), ("text", text)]]),
    ("isError", failed)]

private def answer (c : Client) (method : String) (params : Json) : IO (Option Json) :=
  match method with
  | "initialize" => return some <| json% {
      protocolVersion: "2025-06-18", capabilities: {tools: {}},
      serverInfo: {name: "slender", version: $(Slender.version)}}
  | "ping" => return some (json% {})
  | "tools/list" => return some (Json.mkObj [("tools", toJson (tools.map toolSchema))])
  | "tools/call" => return some (← callTool c params)
  | _ => return none

/-- Starts the server `cmd` for the project in the working directory. -/
def connect (cmd : String) : IO Client := do
  let child ← IO.Process.spawn {
    cmd, args := #["serve"], stdin := .piped, stdout := .piped, stderr := .inherit }
  let client : Client := {
    stdin := .ofHandle child.stdin, stdout := .ofHandle child.stdout, kill := child.kill
    nextId := ← IO.mkRef 1, diagnostics := ← IO.mkRef {}, docs := ← IO.mkRef {} }
  let root := (← IO.currentDir).toString
  discard <| client.request "initialize" <| json% {
    processId: null, rootUri: $(s!"file://{root}"),
    capabilities: {lean: {silentDiagnosticSupport: false}},
    initializationOptions: {hasWidgets: false}}
  client.notify "initialized" (json% {})
  return client

/-- Serves MCP on stdin and stdout for the project in the working directory. -/
partial def run : IO UInt32 := do
  let client ← connect (← IO.appPath).toString
  let stdin ← IO.getStdin
  let stdout ← IO.getStdout
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    let .ok msg := Json.parse line | continue
    let method := str msg "method"
    let id := (msg.getObjVal? "id").toOption
    if let some id := id then
      let reply ← match ← answer client method (field msg "params") with
        | some r => pure <| Json.mkObj [("jsonrpc", "2.0"), ("id", id), ("result", r)]
        | none => pure <| Json.mkObj [
            ("jsonrpc", "2.0"), ("id", id),
            ("error", json% {code: -32601, message: "method not found"})]
      stdout.putStrLn reply.compress
      stdout.flush
  client.kill
  return 0

end Slender.Mcp
