-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Project tasks. Run with `lake exe tasks <command>` inside `nix develop`.

Every step runs even after a failure, so one run reports all problems.
-/
import Slender.Cli
import Slender.Sh

open Slender Sh Cli Slender.Sh.Template

def lispFiles : IO (List String) := do
  let entries ← System.FilePath.readDir "lisp"
  return (entries.toList.map (·.path.toString)).filter (·.endsWith ".el")

/-- Byte-compiles all Lisp with warnings as failures. Each file gets an Emacs of its own, as in a
package manager: in a common one, what a file forgot to declare may come from one before it, in an
order that differs between systems. -/
def lint (r : Report) (emacs : String := "emacs") : IO Unit := do
  for f in (← lispFiles).mergeSort do
    r.step s!"byte-compile {f}" <|
      sh!"{emacs} --batch -L lisp --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile {f}"
    let elc := f ++ "c"
    if ← System.FilePath.pathExists elc then IO.FS.removeFile elc

def ert (r : Report) (emacs : String := "emacs") : IO Unit :=
  r.step "ert" <| sh!"{emacs} --batch -L lisp -l test/slender-tests.el -f ert-run-tests-batch-and-exit"

def leanTests (r : Report) : IO Unit := do
  for t in ["test/TokensTest.lean", "test/ShTest.lean"] do
    r.step t <| sh!"lake env lean {t}"
  let t := "test/ParallelTest.lean"
  r.step t <| sh!"lake env lean --run {t}"

/-- Lints the workflows, also for what an attacker could use, and the flake. -/
def lintProject (r : Report) : IO Unit := do
  r.step "actionlint" sh!"actionlint"
  r.step "zizmor" sh!"zizmor --offline --quiet .github/workflows"
  r.step "statix" sh!"statix check flake.nix"
  r.step "deadnix" sh!"deadnix --fail flake.nix"

/-! ## The archives of a release

`archive` packs the server that Lake built with the official Lean of the `release` shell, and
`archive-check` proves it as a new user would meet it. The release workflow runs both on every
system and publishes only when all of them passed. -/

/-- The text after `before` on the first line of `text` that starts with it, up to `stop`. -/
def lineValue (text before stop : String) : Option String := do
  let line ← (text.splitOn "\n").find? (·.startsWith before)
  ((line.drop before.length).toString.splitOn stop).head?

/-- What the archives call this system. -/
def archiveSystem : IO String := do
  let machine ← sh!"uname -m".text
  let machine := if machine == "arm64" then "aarch64" else machine
  return s!"{machine}-{if System.Platform.isOSX then "darwin" else "linux"}"

/-- The section of `version` in NEWS.org as Markdown, or nothing. -/
def releaseNotes (version : String) : IO String := do
  let sections := (← IO.FS.readFile "NEWS.org").splitOn "\n* "
  let some own := sections.find? (·.startsWith s!"{version}\n") | return ""
  return ((own.drop version.length).toString.replace "=" "`").trimAscii.toString ++ "\n"

/-- The version of slender, once everything that names it, or the Lean of the release, agrees. -/
def releaseVersion (r : Report) (tag : Option String) : IO String := do
  let version := (lineValue (← IO.FS.readFile "lisp/slender.el") ";; Version: " "\n").getD ""
  let download ← IO.FS.readFile "lisp/slender-download.el"
  let same (what : String) (found : Option String) (wanted : String) : IO Unit :=
    unless found == some wanted do r.fail s!"{what} is {found.getD "missing"}, not {wanted}"
  same "version in Slender/Version.lean"
    (lineValue (← IO.FS.readFile "Slender/Version.lean") "def version : String := \"" "\"") version
  same "slender-version" (lineValue download "(defconst slender-version \"" "\"") version
  if let some tag := tag then same "the tag" (some tag) s!"v{version}"
  if (← releaseNotes version).isEmpty then
    r.fail s!"NEWS.org has no section {version}"
  same "slender-release-lean" (lineValue download "(defconst slender-release-lean '(\"" ")")
    s!"{Lean.versionString}\" . \"{Lean.githash}\""
  return version

/-- Packs `dist/slender-VERSION-SYSTEM.tar.xz` and its sum. One commit gives the same bytes on
every machine of a system: Lean's build repeats, and names, times and owners are fixed. -/
def archive (r : Report) (tag : Option String) : IO Unit := do
  let version ← releaseVersion r tag
  let name := s!"slender-{version}-{← archiveSystem}"
  let dist : System.FilePath := "dist"
  if ← dist.pathExists then IO.FS.removeDirAll dist
  let dir := dist / name
  IO.FS.createDirAll (dir / "bin")
  IO.FS.createDirAll (dir / "LICENSES")
  IO.FS.writeFile (dist / "notes.md") (← releaseNotes version)
  let program := dir / "bin" / "slender"
  -- The symbols, a third of the file, are no use to anyone without a debugger. On macOS only the
  -- local ones may go, and what was changed there has to be signed again.
  if System.Platform.isOSX then
    r.step "strip" sh!"/usr/bin/strip -x -o {program} .lake/build/bin/slender"
    r.step "sign" sh!"/usr/bin/codesign --force --sign - {program}"
    r.step "signature" sh!"/usr/bin/codesign --verify --strict {program}"
  else
    r.step "strip" sh!"strip -s -o {program} .lake/build/bin/slender"
  -- The machine that packs has a Nix store and would not miss what a user's lacks.
  let links ← if System.Platform.isOSX then sh!"/usr/bin/otool -L {program}".text
    else sh!"readelf -d {program}".text
  if (links.splitOn "/nix/store").length > 1 then r.fail s!"{program} needs the Nix store: {links}"
  let sysroot ← sh!"lean --print-prefix".text
  for (source, target) in [("LICENSE", "LICENSE"), ("NOTICE", "NOTICE"),
      ("LICENSES/Apache-2.0.txt", "LICENSES/Apache-2.0.txt"), (sysroot ++ "/LICENSES", "LICENSES/Lean.txt")] do
    IO.FS.writeBinFile (dir / target) (← IO.FS.readBinFile source)
  let commit ← sh!"git rev-parse HEAD".text
  IO.FS.writeFile (dir / "README.txt") <|
    s!"slender {version}, the Lean 4 language server of slender-mode for Emacs.\n\n" ++
    s!"Built from https://github.com/cypl0x/slender at {commit}\n" ++
    s!"with the official Lean {Lean.versionString}. It needs that Lean on the PATH, as elan installs it.\n\n" ++
    "slender-mode downloads this archive by itself. To use one unpacked by hand:\n\n" ++
    "  (setq slender-program \"/path/to/bin/slender\")\n\n" ++
    "The server is linked with the libraries that come with Lean; their licences are in\n" ++
    "LICENSES/Lean.txt.\n"
  let time ← sh!"git log -1 --format=%ct HEAD".text
  r.step "tar" (sh!"tar --sort=name --mtime=@{time} --owner=0 --group=0 --numeric-owner --mode=u+rwX,go+rX,go-w --format=gnu -cf {name}.tar {name}".inDir dist)
  r.step "xz" (sh!"xz --threads=1 -6 {name}.tar".inDir dist)
  r.step "sum" (sh!"sha256sum {name}.tar.xz > dist/{name}.tar.xz.sha256".inDir dist)
  IO.FS.removeDirAll dir

/-- A new user's Emacs gets the archive in `source`, or the published one when that is
`released`, and works with its server. Nothing but Lean and the system is on the PATH. -/
def archiveCheck (r : Report) (source : String) : IO Unit := do
  let home := (← IO.currentDir) / "build" / "archive-check"
  if ← home.pathExists then IO.FS.removeDirAll home
  IO.FS.createDirAll (home / "project")
  -- A lone file, beside a file that says which Lean, as elan's users have it.
  IO.FS.writeFile (home / "project" / "lean-toolchain") s!"leanprover/lean4:v{Lean.versionString}\n"
  IO.FS.writeFile (home / "project" / "one.lean") "def answer : Nat := 42\n#eval answer\n"
  let lean := System.FilePath.mk (← sh!"lean --print-prefix".text) / "bin"
  let place (tool : String) : IO String := do
    let path ← (sh!"which {tool}").text
    return ((System.FilePath.mk path).parent.getD "/").toString
  let path := ":".intercalate [lean.toString, ← place "tar", ← place "xz", "/usr/bin", "/bin"]
  let emacs ← sh!"which emacs".text
  r.step s!"a new user, archive from {source}" <|
    sh!"env -i HOME={home} XDG_DATA_HOME={home}/data PATH={path} LANG=C.UTF-8 {emacs} -Q --batch -l test/download.el {home}/project/one.lean {source}"

/-- Every koan is a solved file: Lean must accept it, with nothing left out. -/
def koans (r : Report) : IO Unit := do
  let files := (← System.FilePath.readDir "koans").map (·.path.toString)
  for f in files.qsort (· < ·) do
    r.step f <| sh!"lean -DwarningAsError=true -Dlinter.all=false {f}"

/-- A headless Wayland session with Emacs in it. -/
structure Session where
  child : IO.Process.Child {}
  runtime : System.FilePath

def Session.tool (s : Session) (c : Cmd) : Cmd :=
  (c.withEnv "WAYLAND_DISPLAY" "wayland-0").withEnv "XDG_RUNTIME_DIR" s.runtime.toString

def startSession (init file : String) (env : List (String × String) := []) (bare := true)
    (extra : List String := []) (prefixCmd : List String := []) : IO Session := do
  -- Socket paths have to fit in 108 bytes, wherever the repository is.
  let base := (← IO.getEnv "XDG_RUNTIME_DIR").getD "/tmp"
  let runtime : System.FilePath := base ++ "/slender-drive"
  IO.FS.removeDirAll runtime <|> pure ()
  IO.FS.createDirAll runtime
  let cmd := sh!"cage -- {prefixCmd} emacs {if bare then ["-Q"] else []} {extra} --fullscreen -l {init} {file}"
    |>.withEnv "WLR_BACKENDS" "headless"
    |>.withEnv "WLR_RENDERER" "pixman"
    |>.withEnv "WLR_LIBINPUT_NO_DEVICES" "1"
    |>.withEnv "XDG_RUNTIME_DIR" runtime.toString
    |>.withEnv "WAYLAND_DISPLAY" ""
    |>.withEnv "GDK_BACKEND" "wayland"
  let cmd := env.foldl (fun c (k, v) => c.withEnv k v) cmd
  let child ← IO.Process.spawn { cmd.toSpawn with toStdioConfig := {} }
  let sock := runtime / "wayland-0"
  for _ in [:100] do
    unless ← sock.pathExists do IO.sleep 100
  return { child, runtime }

inductive Step where
  | type (text : String)
  /-- Types at a fast human pace, 25 ms per key. -/
  | typeSlow (text : String)
  | key (name : String)
  | chord (mods : List String) (key : String)
  | wait (ms : Nat)
  | shot (name : String)
  /-- Reads state from the live Emacs. Observation only, input stays real key events. -/
  | observe (expr : String)
  /-- Waits until `expr` is true in Emacs. Time is what a loaded machine does not keep to. -/
  | until_ (expr : String)
  /-- As `observe`, and fails unless the result has every one of `needles`. -/
  | expect (expr : String) (needles : List String)

def Session.play (s : Session) (r : Report) : Step → IO Unit
  | .type t => do
    -- After `--`, as a lone `-` would mean to read the text from standard input, and hang.
    let code ← (s.tool sh!"wtype -s 200 -- {t}").status
    if code != 0 then r.fail s!"wtype {t}"
  | .typeSlow t => do
    let code ← (s.tool sh!"wtype -s 200 -d 25 -- {t}").status
    if code != 0 then r.fail s!"wtype {t}"
  | .key k => do
    let code ← (s.tool sh!"wtype -s 200 -k {k}").status
    if code != 0 then r.fail s!"wtype -k {k}"
  | .chord mods k => do
    let press := mods.flatMap fun m => ["-M", m]
    let release := mods.flatMap fun m => ["-m", m]
    -- A name of more than one character is a key, as `Up`, not text to type.
    let what := if k.length > 1 then ["-k", k] else [k]
    -- The pause lets the client take the new keymap before the key arrives.
    let code ← (s.tool sh!"wtype -s 200 {press} {what} {release}").status
    if code != 0 then r.fail s!"chord {mods} {k}"
  | .wait ms => IO.sleep ms.toUInt32
  | .observe expr => do
    let sock := (s.runtime / "emacs" / "drive").toString
    let (code, out) ← (s.tool sh!"emacsclient -s {sock} --eval {expr}").capture
    IO.println s!"observe {expr}\n  → {out.trimAscii}"
    if code != 0 then r.fail s!"observe {expr}"
  | .until_ expr => do
    let sock := (s.runtime / "emacs" / "drive").toString
    let mut met := false
    for _ in [:300] do
      -- Before Emacs is up this fails with no output, which is not an answer.
      let (code, out) ← (s.tool sh!"emacsclient -s {sock} --eval {expr}").capture
      let said := out.trimAscii.toString
      if code == 0 && !said.isEmpty && said != "nil" && !said.startsWith "*ERROR*" then
        met := true
        break
      IO.sleep 100
    unless met do r.fail s!"never true: {expr}"
  | .expect expr needles => do
    let sock := (s.runtime / "emacs" / "drive").toString
    -- Emacs wraps what it prints, wherever the line happens to end.
    let flatten (s : String) :=
      " ".intercalate ((s.split Char.isWhitespace).toList.map (·.toString) |>.filter (!·.isEmpty))
    let missing (out : String) := needles.filter fun n => ((flatten out).splitOn (flatten n)).length < 2
    -- On a busy machine an answer takes longer than the wait before it. It may come late, but
    -- it has to come.
    let mut code := 1
    let mut out := ""
    for i in [:40] do
      (code, out) ← (s.tool sh!"emacsclient -s {sock} --eval {expr}").capture
      if code == 0 && (missing out).isEmpty then
        if i > 0 then IO.println s!"  (after {i} more tries)"
        break
      IO.sleep 500
    IO.println s!"expect {expr}\n  → {out.trimAscii}"
    if code != 0 then r.fail s!"expect {expr}"
    for n in missing out do r.fail s!"expected {n} in: {out.trimAscii}"
  | .shot name => do
    IO.FS.createDirAll "build/shots"
    let code ← (s.tool sh!"grim build/shots/{name}.png").status
    if code != 0 then r.fail s!"grim {name}"

/-! ## Film

One frame per action, not a recording of a screen: nothing happens between two actions, so nothing
needs storing, and a scripted tour can be made again whenever the program changes. -/

/-- One frame and how long it stays. -/
structure Frame where
  path : System.FilePath
  hold : Nat

/-- Where frames go while a film is being made. -/
initialize film : IO.Ref (Option (System.FilePath × Array Frame)) ← IO.mkRef none

/-- Takes a frame, or lengthens the last one if the screen did not change. -/
def Session.frame (s : Session) (hold : Nat) : IO Unit := do
  let some (dir, frames) ← film.get | return
  let path := dir / s!"f{frames.size + 100000}.png"
  discard <| (s.tool sh!"grim {path}").status
  if let some last := frames.back? then
    if (← IO.FS.readBinFile path) == (← IO.FS.readBinFile last.path) then
      IO.FS.removeFile path
      -- A long wait is real time, not information, so it stays short.
      film.set (some (dir, frames.set! (frames.size - 1) { last with hold := min 2200 (last.hold + hold) }))
      return
  film.set (some (dir, frames.push { path, hold }))

/-- What a step is, for a log that has to say where a run stopped. -/
def Step.describe : Step → String
  | .type t => s!"type {t}"
  | .typeSlow t => s!"type {t}"
  | .key k => s!"key {k}"
  | .chord ms k => s!"chord {ms} {k}"
  | .wait ms => s!"wait {ms}"
  | .shot n => s!"shot {n}"
  | .observe e => s!"observe {(e.take 70).toString}"
  | .expect e _ => s!"expect {(e.take 70).toString}"
  | .until_ e => s!"until {(e.take 70).toString}"

/-- Says what happens next, at once, so a run that hangs has said where. -/
def progress (what : String) : IO Unit := do
  IO.println s!"step: {what}"
  (← IO.getStdout).flush

/-- Plays a step and, when a film is being made, what the viewer should see of it. -/
def Session.filmed (s : Session) (r : Report) (st : Step) : IO Unit := do
  if (← film.get).isNone then return ← s.play r st
  match st with
  | .type t =>
    -- A letter at a time: this is what makes typing look like typing.
    for c in t.toList do
      s.play r (.type (String.singleton c))
      s.frame 60
    s.frame 250
  | .wait ms =>
    for _ in [:ms / 300 + 1] do
      IO.sleep 300
      s.frame 300
  | .key _ | .chord _ _ =>
    s.play r st
    IO.sleep 100
    s.frame 300
  | .observe _ =>
    s.play r st
    IO.sleep 60
    s.frame 200
  | _ => s.play r st

def ctrl (k : String) : Step := .chord ["ctrl"] k

/-- The file is checked and painted, whatever the machine was doing meanwhile. -/
def settled : Step := .until_ "(cl-some (lambda (b) (with-current-buffer b (and (bound-and-true-p slender--attached) (null slender-progress) (bound-and-true-p slender-tok-stats) t))) (buffer-list))"

/-- Goes to line `n` with M-g g, as a user would. -/
def gotoLine (n : Nat) : List Step :=
  [.chord ["alt"] "g", .type "g", .wait 100, .type (toString n), .key "Return", .wait 300]

def actionAt (line : Nat) : List Step :=
  gotoLine line ++ [ctrl "a", .chord ["alt"] "m", .wait 300, ctrl "c", ctrl "a", .wait 2500]

set_option maxRecDepth 4000 in
/-- Whether a hover reached the echo area, as `(WORD FACE...)` lists after that. -/
def echoShown : String :=
  "(and (current-message) (get-text-property 1 'face (current-message)) t)"

/-- Each run of one face in `s`, as `(WORD FACE...)`. -/
def faceRuns (s : String) : String :=
  s!"(let* ((s {s}) (i 0) out) (while (< i (length s)) (let ((n (or (next-single-property-change i 'face s) (length s))) (f (get-text-property i 'face s))) (when f (push (cons (substring-no-properties s i n) (if (listp f) f (list f))) out)) (setq i n))) (nreverse out))"

def echoFaces : String := faceRuns "(current-message)"
def panelFaces : String :=
  faceRuns "(with-current-buffer \"*slender-goal*\" (buffer-string))"

def scenarios : List (String × List Step) := [
  -- The tour of the README. Each step is an action; `caption` says what is going on.
  ("film", let caption (t : String) : Step := .observe s!"(slender-film-caption \"{t}\")"
    let watches := "(with-current-buffer \"tour.lean\" (mapcar (lambda (w) (mapcar #'cdr (slender-watch-values w))) slender-watches))"
    let opening : List Step := [.wait 3500, caption "Colours come from the elaborator: a function and a theorem differ", .wait 1800,
      caption "C-c C-i  the goal panel follows point"]
    let goal : List Step := [ctrl "e", ctrl "b", ctrl "c", ctrl "i", .wait 1500,
      caption "C-c C-g  next step: each one was tried first, what finishes comes first", .wait 1000,
      ctrl "c", ctrl "g", .wait 3200, .wait 1200, .key "Return", .wait 2200,
      caption "Proved. A typo? The fix offered was elaborated before you see it", .wait 1300]
    let typo : List Step := [ctrl "a", ctrl "s", .type "double n", .key "Return", .chord ["alt"] "b", .chord ["alt"] "b",
      .chord ["alt"] "d", .type "doubel", .wait 2300, ctrl "c", ctrl "a", .wait 2600, .wait 1000, .key "Return", .wait 2200,
      caption "Lean accepts this theorem. It says nothing. C-c C-x s tests statements", .wait 600]
    let silly : List Step := [.chord ["alt"] ">", .key "Return", .type "theorem silly (n : Nat) (h : n < 0) : n = 5 := by omega", .key "Return", .wait 2500,
      ctrl "c", ctrl "x", .type "s", .wait 3500, .wait 1500,
      caption "C-c C-x w  a watch: a value beside the code that follows every edit", .chord ["alt"] ">", .wait 700,
      ctrl "c", ctrl "x", .type "w", .wait 300, ctrl "a", ctrl "k", .type "double 4", .key "Return", .wait 2400,
      .expect watches ["\"8\""], caption "Change a definition, and the value follows", .wait 800]
    let change : List Step := [ctrl "e", .type " + 1", .wait 2800, .expect watches ["(\"9\" \"8\")"],
      caption "C-c C-x =  semantic diff: this theorem has the same text and a new meaning", .wait 600,
      ctrl "c", ctrl "x", .type "=", .wait 4000, .wait 2000,
      .expect "(with-current-buffer \"*slender-diff*\" (buffer-string))" ["same text, new meaning"],
      caption "slender-mode: Lean 4 for Emacs", .wait 2000,
      -- After the last frame: `expect` takes none.
      .expect "(with-current-buffer \"tour.lean\" (let ((old (slender-trust--old-text))) (erase-buffer) (insert old) (save-buffer) (equal (buffer-string) old)))" ["t"]]
    opening ++ gotoLine 4 ++ goal ++ gotoLine 3 ++ typo ++ silly ++ gotoLine 1 ++ change),
  ("fix", [.wait 4000, .shot "30-fix-open"] ++ actionAt 2 ++ [
    .shot "31-fix-menu", .key "Return", .wait 1500, .shot "32-fix-applied",
    .observe "(with-current-buffer \"fixme.lean\" (list (buffer-substring-no-properties 1 60) slender-diag--items))"]
    ++ gotoLine 4 ++ [ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f", ctrl "b", ctrl "c", ctrl "a", .wait 2500,
    .shot "33-typo-menu", .key "Return", .wait 1500, .shot "34-typo-applied",
    .observe "(with-current-buffer \"fixme.lean\" (save-excursion (goto-char (point-min)) (forward-line 3) (buffer-substring-no-properties (pos-bol) (pos-eol))))",
    .observe "(with-current-buffer \"fixme.lean\" (mapcar (lambda (d) (plist-get d :message)) slender-diag--items))"]),
  ("proof", [.wait 5000, ctrl "c", ctrl "i", .wait 300] ++ gotoLine 23 ++ [
    ctrl "a", .chord ["alt"] "m", .wait 1200, .shot "10-goal",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))",
    -- Into the panel: first subterm of the goal, ask for the explicit form.
    .chord ["ctrl"] "x", .type "o", .wait 300,
    .chord ["alt"] "<", .wait 100, ctrl "n", ctrl "n", ctrl "f", ctrl "f", ctrl "f", .wait 200,
    .key "Return", .wait 800, .shot "11-describe",
    .type "e", .wait 800, .shot "12-explicit",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))",
    ctrl "x", .type "o", .wait 300]),
  ("latency", [settled, ctrl "c", ctrl "i", .wait 300] ++ gotoLine 2 ++ [ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f",
    .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "b", .wait 1200,
    .observe "(with-current-buffer \"hover.lean\" (load (expand-file-name \"test/latency.el\" (locate-dominating-file default-directory \"lakefile.lean\"))) (slender-latency 200))",
    ]
    ++ gotoLine 5 ++ [ctrl "a", ctrl "f", ctrl "f", .wait 1200,
    .observe "(with-current-buffer \"hover.lean\" (slender-latency-pieces 200))"]),
  ("echo", [settled, ctrl "c", ctrl "i", .wait 300]
    ++ gotoLine 2 ++ [ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f",
    .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "b", .wait 1200, .shot "echo-signature",
    .until_ echoShown,
    .expect echoFaces ["(\"DecidableEq\" slender-type)", "(\"Sort\" slender-type)", "(\"α\" slender-type-parameter"],
    .expect "(with-current-buffer (eldoc-doc-buffer) (buffer-string))" ["import Init.Prelude"]]
    ++ gotoLine 1 ++ [ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", .wait 300]
    ++ gotoLine 5 ++ [ctrl "a", ctrl "f", ctrl "f", ctrl "f", .wait 1500, .shot "echo-panel",
    .expect panelFaces ["(\"same\" slender-function", "slender-parameter"]]),
  ("nav", [.wait 5000, ctrl "c", ctrl "i", .wait 300] ++ gotoLine 13 ++ [
    -- Point on `p` in `p.x`: ElDoc hover.
    ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", ctrl "b", .wait 1500, .shot "60-hover",
    .observe "(with-current-buffer \"sample.lean\" (let (r) (list (slender--eldoc-hover (lambda (s &rest _) (setq r s))) (progn (sit-for 0.7) r) eldoc-documentation-functions eldoc-documentation-strategy (seq-filter (lambda (e) (eq (nth 1 e) '!)) (slender-conn-log slender--conn)))))"]
    ++ gotoLine 20 ++ [
    -- M-. on `Point.add`, then back.
    ctrl "a", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f",
    ctrl "f", ctrl "f", ctrl "f", .wait 300,
    .observe "(with-current-buffer \"sample.lean\" (thing-at-point 'symbol t))",
    .chord ["alt"] ".", .wait 1200, .shot "61-goto",
    .observe "(with-current-buffer \"sample.lean\" (line-number-at-pos))",
    .chord ["alt"] ",", .wait 500]
    ++ gotoLine 19 ++ [ctrl "n", ctrl "e", .wait 1000]
    ++ gotoLine 16 ++ [ctrl "e", .wait 1200,
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))"]
    ++ gotoLine 18 ++ [ctrl "e", .wait 1200,
    -- Into the panel: pin it, then keep moving in the source.
    ctrl "x", .type "o", .wait 300, .type "p", .wait 500, ctrl "x", .type "o", .wait 300]
    ++ gotoLine 23 ++ [ctrl "a", .chord ["alt"] "m", .wait 1200, .shot "62-pinned",
    .observe "(mapcar #'buffer-name (seq-filter (lambda (b) (string-prefix-p \"*slender-goal\" (buffer-name b))) (buffer-list)))"]),
  ("fixpanel", [.wait 4000, ctrl "c", ctrl "i", .wait 300] ++ gotoLine 2 ++ [
    ctrl "a", .chord ["alt"] "m", .wait 3500, .shot "70-panel-suggestions",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))",
    -- Into the panel: `n + 0` of the goal, explicit form.
    ctrl "x", .type "o", .wait 300, .chord ["alt"] "<", ctrl "s", .type "⊢", .key "Return",
    ctrl "f", ctrl "f", .wait 200, .type "e", .wait 900, .shot "71-explicit",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))",
    ctrl "s", .type "✓", .key "Return", .wait 200, .key "Return", .wait 1800, .shot "72-sendback",
    .observe "(with-current-buffer \"fixme.lean\" (buffer-substring-no-properties 1 50))"]),
  ("lsp", [.wait 5000] ++ gotoLine 12 ++ [
    ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", ctrl "b", .wait 300,
    .observe "(with-current-buffer \"sample.lean\" (thing-at-point 'symbol t))",
    .chord ["alt"] "?", .wait 1500, .shot "80-references",
    .observe "(and (get-buffer \"*xref*\") (with-current-buffer \"*xref*\" (buffer-substring-no-properties (point-min) (point-max))))",
    .type "q", .wait 300]
    ++ gotoLine 12 ++ [ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", ctrl "b", ctrl "c", ctrl "h", .wait 1500,
    .shot "81-calls",
    .observe "(and (get-buffer \"*slender-calls*\") (with-current-buffer \"*slender-calls*\" (buffer-string)))",
    .type "q", .wait 300]
    ++ gotoLine 12 ++ [ctrl "a", ctrl "c", ctrl "f", .wait 800, .shot "82-fold",
    .observe "(with-current-buffer \"sample.lean\" (mapcar (lambda (o) (list (overlay-start o) (overlay-end o))) slender--folds))",
    ctrl "c", ctrl "f", .wait 500]
    ++ gotoLine 12 ++ [ctrl "a", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f",
    ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f", ctrl "f",
    .wait 300, .observe "(with-current-buffer \"sample.lean\" (thing-at-point 'symbol t))",
    ctrl "c", ctrl "r", .wait 800, ctrl "a", ctrl "k", .type "pp", .key "Return", .wait 2000, .shot "83-rename",
    .observe "(with-current-buffer \"sample.lean\" (save-excursion (goto-char (point-min)) (forward-line 11) (buffer-substring-no-properties (point) (progn (forward-line 2) (point)))))"]),
  ("proof2", [.wait 4500, ctrl "c", ctrl "i", .wait 300] ++ gotoLine 2 ++ [
    ctrl "a", .chord ["alt"] "m", .wait 3000, .shot "90-auto-any-state",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))"]
    ++ gotoLine 11 ++ [ctrl "a", .chord ["alt"] "m", .wait 3000, .shot "91-counterexample",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))"]
    ++ gotoLine 2 ++ [ctrl "c", ctrl "p", .wait 1200, .shot "92-proof-tree",
    .observe "(with-current-buffer \"*slender-tree*\" (buffer-substring-no-properties (point-min) (point-max)))"]
    ++ gotoLine 7 ++ [ctrl "a", .chord ["alt"] "m", .wait 600, ctrl "c", ctrl "l", .wait 500,
    .type "extracted", .key "Return", .wait 2500, .shot "93-lemma",
    .observe "(with-current-buffer \"proof.lean\" (buffer-substring-no-properties 60 240))",
    .observe "(with-current-buffer \"proof.lean\" (slender-doc-flush) (mapcar (lambda (d) (plist-get d :message)) slender-diag--items))",
    .chord ["ctrl"] "x", .type "u", .wait 1500]
    ++ gotoLine 13 ++ [ctrl "e", ctrl "b", .wait 1500, .shot "94-mismatch",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))"]
    ++ gotoLine 16 ++ [ctrl "e", ctrl "b", .wait 1800, .shot "95-trace",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (min (point-max) 400)))",
    ctrl "x", .type "o", .wait 200, ctrl "x", .type "o", .wait 300,
    .chord ["alt"] "<", ctrl "s", .type "▸", .key "Return", ctrl "b",
    .wait 200, .key "Return", .wait 1200, .shot "96-trace-expanded",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (min (point-max) 500)))",
    ctrl "x", .type "o", .wait 300] ++ gotoLine 25 ++ [ctrl "e", ctrl "b", .wait 2000, .shot "89-widget",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))"]
    ++ gotoLine 23 ++ [.wait 800,
    .observe "(with-current-buffer \"proof.lean\" (list (length slender--inlays) (mapcar (lambda (o) (overlay-get o 'after-string)) slender--inlays)))"]
    -- A mismatch of types Lean wraps onto two lines: only the one differing word is marked.
    ++ gotoLine 29 ++ [ctrl "e", ctrl "b", .wait 1800, .shot "94-mismatch-wrapped",
    .expect "(with-current-buffer \"*slender-goal*\" (let (r) (goto-char (point-min)) (while (re-search-forward \"[^ \\t\\n]+\" nil t) (let ((f (get-text-property (match-beginning 0) 'face))) (dolist (x '(slender-goal-removed slender-goal-inserted)) (when (or (eq f x) (and (listp f) (memq x f))) (push (list (match-string-no-properties 0) x) r))))) (nreverse r)))"
      ["((\"6666666666\" slender-goal-removed) (\"7777777777\" slender-goal-inserted))"]]),
  -- The goal after every tactic line of the whole file, as rocq-lsp shows a whole document.
  ("docgoals", [settled, ctrl "c", ctrl "x", .type "v", .wait 2500, .shot "i3-document-goals",
    .expect "(with-current-buffer \"*slender-goals: proof.lean*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["   2  constructor", "⊢ p   (and 1 more)", "   7  simp", "⊢ n = m", "✓ no goals",
       "  11  sorry\\n      ✗ closed by sorry, unproved"],
    -- Line numbers are links: from the top, TAB goes to the first, line 2, then to line 3.
    ctrl "x", .type "o", .chord ["alt"] "<", .key "Tab", .key "Tab", .key "Return", .wait 500,
    .expect "(with-current-buffer (window-buffer (selected-window)) (list (buffer-name) (line-number-at-pos)))"
      ["(\"proof.lean\" 3)"]]),
  -- A typo in a proof that is not finished yet: the checked rename is still offered, first,
  -- since it adds no sorry of its own.
  ("repair", [settled] ++ gotoLine 3 ++ [ctrl "a", ctrl "s", .type "double n", .key "Return",
    .chord ["alt"] "b", .chord ["alt"] "b", .chord ["alt"] "d", .type "doubel", .wait 2500,
    ctrl "c", ctrl "a", .until_ "(and (active-minibuffer-window) t)", .wait 300, .shot "i6-repair",
    .expect "(with-current-buffer (window-buffer (minibuffer-selected-window)) (buffer-name))" ["tour.lean"],
    .expect "(substring-no-properties (minibuffer-prompt))" ["default ✓ double"],
    .key "Return", .wait 2500,
    .expect "(with-current-buffer \"tour.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["theorem double_eq (n : Nat) : double n = 2 * n := by\\n  sorry"]]),
  -- The tests of a file, as ERT and CIDER list them: then the actual output accepted into the
  -- failing #guard_msgs from the list, which leaves the #guard that no output can fix.
  ("guards", [settled, ctrl "c", ctrl "x", .type "r",
    .until_ "(get-buffer \"*slender-tests: guards.lean*\")", .wait 300, .shot "i7-tests",
    .expect "(with-current-buffer \"*slender-tests: guards.lean*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["4 test(s), 2 failing", "✓    4  #guard_msgs in #eval greet \\\"Lean\\\"",
       "✗    8  #guard_msgs in #eval greet \\\"Emacs\\\"", "did not evaluate to `true`",
       "        Docstring on", "RET goes there, a accepts the output, A all, g again",
       "✓   11  #guard greet", "✗   13  #guard greet"],
    -- The list is selected, as ERT's is.
    .expect "(buffer-name (window-buffer (selected-window)))" ["*slender-tests: guards.lean*"],
    ctrl "n", .type "a", .wait 4000, .type "g", .wait 300, .shot "i8-tests-accepted",
    .expect "(with-current-buffer \"*slender-tests: guards.lean*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["4 test(s), 1 failing", "✓    8  #guard_msgs in #eval"],
    .expect "(with-current-buffer \"guards.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["/-- info: \\\"Hello, Emacs!\\\" -/\\n#guard_msgs in\\n#eval greet \\\"Emacs\\\""]]),
  -- Macro expansion step by step, as macrostep shows Lisp: a user macro, then the notation it
  -- makes.
  ("expand", [settled] ++ gotoLine 3 ++ [ctrl "e", ctrl "b", ctrl "c", ctrl "x", .type "e",
    .until_ "(get-buffer \"*slender-expand*\")", .wait 300, .shot "i5-macro-expand",
    .expect "(with-current-buffer \"*slender-expand*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["twice 2", "2 + 2", "binop%"]]),
  -- The type of each step of a growing selection, as merlin shows it: the literal, then the macro call.
  ("seltype", [settled] ++ gotoLine 3 ++ [ctrl "e", ctrl "b", ctrl "c", ctrl "@", .wait 1200,
    .expect "(current-message)" [": Nat"],
    ctrl "c", ctrl "@", .wait 1200, .shot "i6-selection-type",
    .expect "(list (with-current-buffer \"expand.lean\" (buffer-substring-no-properties (region-beginning) (region-end))) (current-message))"
      ["twice 2", ": Nat"]]),
  -- One buffer about a constant, as helpful has it, and its definition under the line as a peek.
  ("describe", [settled] ++ gotoLine 19 ++ [ctrl "e", ctrl "b", ctrl "b", ctrl "b", ctrl "c", ctrl "x", .type "?",
    .until_ "(get-buffer \"*slender-describe*\")", .wait 500, .shot "i7-describe",
    .expect "(with-current-buffer \"*slender-describe*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["Demo.size_pos  theorem  in this file", "Demo.size_pos (t : Tree) : size t > 0", "sorryAx",
       "Used in this file by\\n  Demo.usesSorry", "Source  line 11", "  sorry"],
    ctrl "x", .type "o", .wait 300, ctrl "c", ctrl "x", .type ".", .wait 1500, .shot "i8-peek",
    .expect "(with-current-buffer \"craft.lean\" (substring-no-properties (or (overlay-get slender--peek-overlay 'display) \"\")))"
      ["Demo.size_pos  this file, line 11", "theorem size_pos (t : Tree) : size t > 0 := by"],
    ctrl "f", .wait 300,
    .expect "(with-current-buffer \"craft.lean\" (format \"%s\" slender--peek-overlay))" ["nil"]]),
  -- Holes as the unit of work, as agda2-mode has them: listed with their goals, walked, and filled
  -- with what Lean has checked; what does not fit is refused and nothing written.
  ("holes", let buf := "(with-current-buffer \"holes.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled, ctrl "c", ctrl "x", .type "l", .until_ "(get-buffer \"*slender-holes: holes.lean*\")", .wait 500,
    .shot "j0-holes",
    .expect "(with-current-buffer \"*slender-holes: holes.lean*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["3 hole(s) in holes.lean", "    3  sorry", "⊢ p", "⊢ q", "    6  sorry", "⊢ Nat"],
    .key "Return", .wait 500,
    .expect "(with-current-buffer (window-buffer) (list (buffer-name) (line-number-at-pos)))" ["(\"holes.lean\" 3)"],
    ctrl "c", ctrl "x", .type "i", .wait 400, .type "exact hq", .key "Return", .wait 2500,
    .expect "(current-message)" ["Lean refuses it"],
    .expect buf ["  · sorry\\n  · sorry"],
    ctrl "c", ctrl "x", .type "i", .wait 400, .type "exact hp", .key "Return", .wait 2500,
    .expect "(current-message)" ["still has a hole"],
    ctrl "c", ctrl "x", .type "]", .wait 1500, .shot "j1-next-hole",
    .expect "(current-message)" ["Hole 1 of 2", "⊢ q"],
    ctrl "c", ctrl "x", .type "i", .wait 400, .type "exact hq", .key "Return", .wait 2500,
    .expect "(current-message)" ["nothing is left open"],
    ctrl "c", ctrl "x", .type "]", .wait 1000,
    ctrl "c", ctrl "x", .type "i", .wait 400, .type "n + 1", .key "Return", .wait 2500,
    .expect buf ["  · exact hp\\n  · exact hq", ":= id (n + 1)"],
    .expect "(with-current-buffer \"holes.lean\" (length (slender--holes)))" ["0"],
    -- The list that is still shown has followed.
    .wait 1500,
    .expect "(with-current-buffer \"*slender-holes: holes.lean*\" (buffer-substring-no-properties (point-min) (min (point-max) 40)))" ["0 hole(s) in holes.lean"]]),
  -- What a name stands for and how it got here; then a namespace browsed down to one constant.
  ("scope", [settled] ++ gotoLine 19 ++ [ctrl "e", ctrl "b", ctrl "b", ctrl "b", ctrl "c", ctrl "x", .type "y", .wait 1500,
    .shot "j2-why-in-scope",
    .expect "(current-message)" ["Demo.size_pos, written size_pos: namespace Demo", "Defined in this file."]]
    ++ gotoLine 25 ++ [ctrl "a", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f", .chord ["alt"] "f",
    ctrl "c", ctrl "x", .type "y", .wait 1500,
    .expect "(current-message)" ["Nat, written in full", "From Init.Prelude, through the imports Init"],
    ctrl "c", ctrl "x", .type "b", .wait 800, .type "Demo", .key "Return", .wait 2500,
    .type "Demo.", .key "Tab", .key "Tab", .wait 800, .shot "j3-browse",
    .expect "(with-current-buffer \"*Completions*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["Demo.Tree.", "namespace", "def  Tree → Nat", "theorem  ∀ (t : Tree), size t > 0"],
    .type "size", .key "Return", .until_ "(get-buffer \"*slender-describe*\")", .wait 500,
    .expect "(with-current-buffer \"*slender-describe*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["Demo.size  def  in this file"]]),
  -- What each import is there for, from what elaboration left; one without use removed.
  -- Search and replace by syntax: sums with a literal zero, wherever and however they are laid out.
  ("search", let buf := "(with-current-buffer \"search.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled, ctrl "c", ctrl "x", .type "Q", .wait 800, .type "$a + 0", .key "Return",
    .until_ "(get-buffer \"*slender-search*\")", .wait 800, .shot "j9-search",
    .expect "(with-current-buffer \"*slender-search*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["4 match(es) of $a + 0", "search.lean:1:23:x + 0", "search.lean:3:29:x * y + 0", "search.lean:3:43:y + 0",
       "search.lean:9:3:x * 2 + 0"],
    ctrl "x", .type "o", .wait 300,
    ctrl "c", ctrl "x", .type "q", .wait 800, .type "$a + 0", .key "Return", .wait 500, .type "0 + $a", .key "Return", .wait 2000,
    .type "n", .wait 300, .type "y", .wait 300, .type "!", .wait 1500,
    .expect buf ["theorem a (x : Nat) : x + 0 = x", "(0 + (x * y)) + (0 + y)", "s ++ \\\"x + 0\\\"", "-- x + 0 in a comment",
                 "Nat :=\\n  0 + (x * 2)\\n"]]),
  -- Normal forms side by side: a call at top level, then an expression over a hypothesis in a goal.
  ("normal", let buf := "(with-current-buffer \"*slender-normal*\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled, ctrl "c", ctrl "x", .type "N", .wait 800, .type "double 3", .key "Return",
    .until_ "(get-buffer \"*slender-normal*\")", .wait 800,
    .expect buf ["double 3\\n: Nat", "as written\\n  double 3", "unfolded once\\n  3 + 3", "head\\n  6", "full\\n  6"]]
    ++ gotoLine 4 ++ [.chord ["alt"] "m", ctrl "c", ctrl "x", .type "N", .wait 800, .type "xs ++ []", .key "Return", .wait 2500,
    .shot "j10-normal",
    .expect buf ["xs ++ []\\n: List Nat", "Read in the goal at line 4, with its hypotheses.", "simp\\n  xs\\n"],
    ctrl "c", ctrl "x", .type "N", .wait 800, .key "Return", .wait 2500,
    .expect buf ["The goal at line 4", "as written\\n  (xs ++ []).length = double 1", "simp\\n"]]),
  -- A first body from a signature: a clause for a definition, intro for a theorem, a plain body.
  ("clause", let buf := "(with-current-buffer \"clause.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled] ++ gotoLine 4 ++ [ctrl "c", ctrl "x", .type "c", .wait 3000,
    .expect buf ["def mix : Color → Nat → List Bool → Color\\n  | c, n, xs => sorry\\n"],
    .expect "(with-current-buffer \"clause.lean\" (looking-at-p \"sorry\"))" ["t"]]
    ++ gotoLine 7 ++ [ctrl "c", ctrl "x", .type "c", .wait 3000,
    .expect buf ["def scale (k : Nat) : Nat → Nat\\n  | n => sorry\\n"]]
    ++ gotoLine 10 ++ [ctrl "c", ctrl "x", .type "c", .wait 3000, .shot "j11-clause",
    .expect buf ["theorem easy (p q : Prop) : p → q → p := by\\n  intro h h2\\n  sorry\\n"]]
    ++ gotoLine 14 ++ [ctrl "c", ctrl "x", .type "c", .wait 3000,
    .expect buf ["def origin : Nat :=\\n  sorry"],
    ctrl "c", ctrl "x", .type "c", .wait 1500,
    .expect buf ["def origin : Nat :=\\n  sorry\\n"]]),
  -- Linters of the environment: what the declarations of a file are, not how they are written.
  ("lint", [settled, ctrl "c", ctrl "x", .type "L", .until_ "(get-buffer \"*slender-lint*\")", .wait 800,
    .shot "j12-lint",
    .expect "(with-current-buffer \"*slender-lint*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["6 finding(s) in lint.lean",
       "lint.lean:2:5:twice: unused argument: spare is used neither",
       "lint.lean:4:5:Even: no documentation",
       "lint.lean:6:5:evenZero: definition of a proposition",
       "lint.lean:6:5:evenZero: no documentation",
       "lint.lean:8:9:plain: unused argument: h is used neither",
       "lint.lean:13:5:Shop.Shop.price: repeated namespace"]]),
  -- The same search over the files of a directory, each checked by its server first.
  ("searchproject", [settled, ctrl "c", ctrl "x", .type "P", .wait 800, .type "$a + 0", .key "Return", .wait 800,
    .type "test/project", .key "Return",
    .until_ "(get-buffer \"*slender-search*\")", .wait 800, .shot "j13-searchproject",
    .expect "(with-current-buffer \"*slender-search*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["2 match(es) of $a + 0 in 2 of 2 file(s)", "one.lean:1:28:x + 0", "sub/two.lean:2:27:(y * z) + 0"],
    .expect "(list (get-file-buffer \"test/project/one.lean\") (get-file-buffer \"test/project/sub/two.lean\"))" ["(nil nil)"]]),
  -- Replace by syntax over the files of a directory: asked for each file, nothing saved.
  ("replaceproject", [settled, ctrl "c", ctrl "x", .type "R", .wait 800, .type "$a + 0", .key "Return", .wait 500,
    .type "$a", .key "Return", .wait 500, .type "test/project", .key "Return", .wait 6000,
    .type "y", .wait 6000, .type "n", .wait 3000, .shot "j14-replaceproject",
    .expect "(with-current-buffer (get-file-buffer \"test/project/sub/two.lean\") (list (buffer-modified-p) (buffer-substring-no-properties (point-min) (point-max))))"
      ["(t \"-- y + 0 in a comment is no sum\\ntheorem two (y z : Nat) : (y * z) = y * z := by simp\\n\")"],
    .expect "(get-file-buffer \"test/project/one.lean\")" ["nil"],
    .expect "(with-temp-buffer (insert-file-contents \"test/project/sub/two.lean\") (buffer-string))" ["(y * z) + 0 = y * z"],
    .expect "(current-message)" ["Replaced 1 match(es) in 1 file(s) in 2 of 2 file(s).  Not saved: sub/two.lean"]]),
  -- A value taken apart: a pair, a structure in it, a list in that, an element of the list.
  ("inspect", let buf := "(with-current-buffer \"*slender-inspect*\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled] ++ gotoLine 21 ++ [ctrl "c", ctrl "x", .type "j", .wait 800, .type "pair", .key "Return",
    .until_ "(get-buffer \"*slender-inspect*\")", .wait 800,
    .expect buf ["pair\\n", "Type   Shape × Tree", "Is     Prod.mk", "  fst  ", "  snd  "],
    .key "Return", .wait 1500,
    .expect buf ["pair › fst", "Type   Shape", "Is     Shape.mk", "name     \\\"square\\\"", "closed   true"],
    ctrl "n", .key "Return", .wait 1500, .shot "j8-inspect",
    .expect buf ["pair › fst › corners", "Type   List Point", "Is     list of 4", "  3  "],
    ctrl "n", ctrl "n", .key "Return", .wait 1500,
    .expect buf ["pair › fst › corners › 2", "Is     Point.mk", "  x  2", "  y  2"],
    .type "l", .wait 1200, .type "l", .wait 1200,
    .expect buf ["pair › fst\\n"],
    .expect "(with-current-buffer \"*slender-inspect*\" (car (get-text-property (point) (quote slender-inspect-part))))" ["1"],
    .type "l", .wait 1200, ctrl "n", .key "Return", .wait 1500,
    .expect buf ["pair › snd", "Is     Tree.node", "  left   ", "  value  1", "  right  Tree.leaf"]]),
  -- Templates with fields, expanded without yasnippet: a field typed over, and its copy following.
  ("snippet", let buf := "(with-current-buffer \"craft.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled] ++ gotoLine 32 ++ [ctrl "c", ctrl "x", .type "n", .wait 800, .type "namespace", .key "Return", .wait 800,
    .expect buf ["namespace Name\\n\\n\\n\\nend Name"],
    .type "Foo", .wait 500, .shot "j7-snippet",
    .expect buf ["namespace Foo\\n\\n\\n\\nend Foo"],
    .key "Tab", .wait 300, .type "-- here", .key "Return",
    ctrl "c", ctrl "x", .type "n", .wait 800, .type "have", .key "Return", .wait 800,
    .type "hx", .key "Tab", .type "1 = 1", .key "Tab", .type "rfl", .key "Tab", .type " -- done", .wait 500,
    .expect buf ["namespace Foo\\n\\n-- here\\nhave hx : 1 = 1 := by rfl -- done\\n\\nend Foo"]]),
  -- A program of the project run from its file: the main of the file, then a Lake executable.
  ("run", let out := "(with-current-buffer \"*compilation*\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled, ctrl "c", ctrl "x", .type "x", .wait 800, .key "Return",
    .until_ "(with-current-buffer \"*compilation*\" (save-excursion (goto-char (point-min)) (search-forward \"finished\" nil t)))",
    .expect out ["--run test/run.lean", "ran from the file"],
    ctrl "u", ctrl "c", ctrl "x", .type "x", .wait 800, .type "exe slender", .key "Return", .wait 800,
    .type "lean-version", .key "Return", .wait 1500,
    .until_ "(with-current-buffer \"*compilation*\" (save-excursion (goto-char (point-min)) (search-forward \"finished\" nil t)))",
    .shot "j6-run",
    .expect out ["exe slender lean-version", "\\n4."]]),
  ("imports", [.wait 9000, settled, ctrl "c", ctrl "x", .type "o", .until_ "(get-buffer \"*slender-imports: imports.lean*\")", .wait 500,
    .shot "j4-imports",
    .expect "(with-current-buffer \"*slender-imports: imports.lean*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["4 import(s) in imports.lean", "Slender.Sh                   ✓ used", "such as Slender.Sh.Cmd",
       "Lean.Data.Json               ~ used for what it imports, which other imports reach too",
       "Lean.Data.Json.Basic, also through Slender.Sh",
       -- `omega` is built into Lean: its import is not what the proof needs.
       "Lean.Elab.Tactic.Omega       ~ used for what it imports, which other imports reach too",
       "Lean.Data.PersistentHashMap  ✗ no use found"],
    ctrl "s", .type "Persist", .key "Return", .type "d", .wait 6000,
    .expect "(with-current-buffer \"imports.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["import Lean.Elab.Tactic.Omega\\n\\nopen Slender.Sh"],
    .expect "(with-current-buffer \"*slender-imports: imports.lean*\" (buffer-substring-no-properties (point-min) (min (point-max) 40)))"
      ["3 import(s) in imports.lean"],
    .expect "(with-current-buffer \"imports.lean\" (slender-doc-flush) (seq-count (lambda (d) (eql (plist-get d :severity) 1)) slender-diag--items))" ["0"]]),
  -- Pieces of syntax moved among their neighbours: a tactic in its block, then a declaration.
  ("move", let buf := "(with-current-buffer \"craft.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
    [settled] ++ gotoLine 9 ++ [ctrl "e", ctrl "b", ctrl "b", ctrl "b", ctrl "b", ctrl "b", ctrl "b", ctrl "b", ctrl "b", ctrl "b", ctrl "b",
    ctrl "c", ctrl "x", .type "^", .wait 1500,
    .expect buf ["| .node l r => l + size r"],
    ctrl "c", ctrl "x", .type "^", .wait 1500,
    .expect buf ["| .node l r => l\\n"]] ++ gotoLine 16 ++ [ctrl "e", ctrl "b", .chord ["alt"] "Up", .wait 1500,
    .expect buf ["by\\n  skip\\n  have h : 1 = 1 := rfl\\n  simp"],
    .expect "(with-current-buffer \"craft.lean\" (list (line-number-at-pos) (current-column)))" ["(15 5)"],
    .chord ["alt"] "Down", .wait 1500, .chord ["alt"] "Down", .wait 1500, .shot "j5-move",
    .expect buf ["by\\n  have h : 1 = 1 := rfl\\n  simp\\n  skip"]]
    ++ gotoLine 21 ++ [ctrl "a", .chord ["alt"] "Down", .wait 2000,
    .expect buf ["theorem useMagic : 1 = 1 := magic\\n\\naxiom magic : 1 = 1\\n\\ntheorem typo"],
    .chord ["alt"] "Up", .wait 2000,
    .expect buf ["axiom magic : 1 = 1\\n\\ntheorem useMagic : 1 = 1 := magic\\n\\ntheorem typo"]]),
  -- Steps derived from a lemma by unification, as Metamath's mmj2 does: a lemma that does not
  -- fit is refused, one that does leaves its goals written down, checked.
  ("lemmasteps", [settled] ++ gotoLine 2 ++ [ctrl "a", .chord ["alt"] "m",
    ctrl "c", ctrl "x", .type "u", .wait 300, .type "Nat.mul_le_mul_left", .key "Return", .wait 2500,
    .expect "(current-message)" ["does not fit the goal"],
    ctrl "c", ctrl "x", .type "u", .wait 300, .type "Nat.add_le_add", .key "Return", .wait 2500,
    .until_ "(with-current-buffer \"steps.lean\" (and (null slender-progress) (search-forward \"apply\" nil t 0) t))",
    .wait 1500, .shot "i4-lemma-steps",
    .expect "(with-current-buffer \"steps.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["  apply Nat.add_le_add\\n  · show x ≤ u\\n    sorry\\n  · show y ≤ v\\n    sorry"],
    .expect "(with-current-buffer \"steps.lean\" (slender-doc-flush) (mapcar (lambda (d) (plist-get d :severity)) slender-diag--items))"
      ["(2)"]]),
  -- Indentation as it is typed: RET indents the next line, TAB corrects one typed too deep.
  ("indent", [settled, .chord ["alt"] ">", .key "Return",
    .type "theorem t : 1 = 1 := by", .key "Return", .type "rfl", .key "Return",
    .type "def u : Nat := 1", .key "Tab", .key "Return",
    .type "inductive C where", .key "Return", .type "| a", .key "Return", .type "| b", .key "Return",
    .wait 300, .shot "i1-indent",
    .expect "(with-current-buffer \"indent.lean\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["by\\n  rfl\\ndef u : Nat := 1\\ninductive C where\\n  | a\\n  | b"]]),
  -- The spell checker marks words of prose only: the docstring and the comment, not the name.
  ("prose", [settled, .chord ["alt"] "x", .type "flyspell-buffer", .key "Return", .wait 2500,
    .shot "i2-spell",
    -- Line 1 twice: `wrod' and `docstring'; lines 2 and 5 are code.
    .expect "(with-current-buffer \"prose.lean\" (sort (mapcar (lambda (o) (line-number-at-pos (overlay-start o))) (seq-filter #'flyspell-overlay-p (overlays-in (point-min) (point-max)))) #'<))" ["(1 1 4)"]]),
  ("eval", [.wait 5000] ++ gotoLine 20 ++ [
    ctrl "c", ctrl "e", .wait 400, ctrl "a", ctrl "k", .type "(Point.add (Point.mk 1 2) (Point.mk 3 4)).x + 1",
    .key "Return", .wait 1500, .shot "97-eval",
    .observe "(with-current-buffer \"sample.lean\" (and slender-eval--overlay (overlay-get slender-eval--overlay 'after-string)))",
    ctrl "c", ctrl "e", .wait 400, ctrl "a", ctrl "k", .type "#check Point.add", .key "Return", .wait 1500,
    .observe "(with-current-buffer \"sample.lean\" (overlay-get slender-eval--overlay 'after-string))",
    ctrl "c", ctrl "e", .wait 400, ctrl "a", ctrl "k", .type "nosuchthing", .key "Return", .wait 1500,
    .observe "(with-current-buffer \"sample.lean\" (overlay-get slender-eval--overlay 'after-string))",
    .observe "(with-current-buffer \"sample.lean\" (buffer-modified-p))",
    ctrl "c", ctrl "o", .wait 700, .shot "98-preview",
    .observe "(with-current-buffer \"*slender-preview*\" (buffer-substring-no-properties (point-min) (point-max)))"]),
  ("log", [.wait 4500] ++ gotoLine 4 ++ [
    ctrl "c", ctrl "b", .wait 400, .type "i, acc", .key "Return", .wait 400]
    ++ gotoLine 7 ++ [ctrl "c", ctrl "e", .wait 400, ctrl "a", ctrl "k", .type "sumTo 3", .key "Return", .wait 2000,
    .shot "88-logpoint",
    .observe "(with-current-buffer \"*Messages*\" (buffer-substring-no-properties (max (point-min) (- (point-max) 200)) (point-max)))",
    .observe "(with-current-buffer \"prog.lean\" (list (buffer-modified-p) (overlay-get slender-eval--overlay 'after-string)))"]),
  ("craft", let buf := "(with-current-buffer \"craft.lean\" "; [.wait 4500, ctrl "c", ctrl "i", .wait 400] ++
    -- Motion and selection.
    gotoLine 16 ++ [ctrl "a", .chord ["alt"] "m", .wait 300,
    .observe (buf ++ "(progn (require 'which-func) (list (which-function) (slender-current-defun))))"),
    ctrl "c", ctrl "@", .wait 800, ctrl "c", ctrl "@", .wait 500,
    .observe (buf ++ "(buffer-substring-no-properties (region-beginning) (region-end)))"), ctrl "g",
    -- Lens on the chatty proof, then the stepper.
    ctrl "c", ctrl "v", .wait 1500, .shot "a0-lens",
    .observe (buf ++ "(mapcar (lambda (o) (substring-no-properties (overlay-get o 'after-string))) slender-lens--overlays))"),
    ctrl "c", ctrl "u", .wait 1000, ctrl "c", ctrl "u", .wait 1000, .shot "a1-step",
    .observe (buf ++ "(list (line-number-at-pos) (current-message)))")]
    -- Minimize removes the two useless lines.
    ++ gotoLine 16 ++ [ctrl "c", ctrl "j", .wait 4000, .shot "a2-minimize",
    .observe (buf ++ "(save-excursion (goto-char (point-min)) (search-forward \"theorem chatty\") (buffer-substring-no-properties (pos-bol) (+ (point) 70))))")]
    -- Case split on `t` at sorry.
    ++ gotoLine 12 ++ [ctrl "a", .chord ["alt"] "m", .wait 400, ctrl "c", ctrl "z", .wait 400, .type "t", .key "Return", .wait 3000,
    .shot "a3-split",
    .observe (buf ++ "(save-excursion (goto-char (point-min)) (search-forward \"theorem size_pos\") (buffer-substring-no-properties (pos-bol) (+ (point) 110))))"),
    -- Fix all: the namespace error.
    ctrl "c", ctrl "y", .wait 9000, .shot "a4-fixall",
    .observe (buf ++ "(list (current-message) (save-excursion (goto-char (point-min)) (search-forward \"theorem typo\") (buffer-substring-no-properties (pos-bol) (pos-eol)))))"),
    -- Audit.
    ctrl "c", ctrl "d", .wait 2500, .shot "a5-audit",
    .observe "(with-current-buffer \"*slender-audit*\" (concat header-line-format \"\n\" (buffer-substring-no-properties (point-min) (point-max))))",
    .type "q", .wait 300]),
  ("org", [.wait 3500, .observe "(progn (require 'org) (require 'ob-slender) (org-babel-do-load-languages 'org-babel-load-languages nil) (with-temp-buffer (org-mode) (insert \"#+begin_src lean\\n#eval 1 + 41\\n#+end_src\\n\") (goto-char (point-min)) (let ((org-confirm-babel-evaluate nil)) (org-babel-execute-src-block nil nil '((:results . \"output silent\"))))))"]),
  ("step", [.wait 4500] ++ gotoLine 31 ++ [ctrl "a", .chord ["alt"] "m", .wait 400,
    ctrl "c", ctrl "g", .wait 2500, .chord ["alt"] "?", .wait 300, .type "?", .wait 800, .shot "a6-steps",
    ctrl "g", .wait 200, ctrl "g", .wait 300,
    .observe "(with-current-buffer \"craft.lean\" (mapcar (lambda (a) (plist-get a :title)) (slender-rpc-request-sync slender--conn \"textDocument/codeAction\" (list :textDocument (slender-doc-identifier) :range (list :start (slender-doc-position) :end (slender-doc-position)) :context (list :diagnostics [] :only [\"source.slender.step\"])) 30)))"]),
  ("scratch", [.wait 2500, ctrl "x", .type "b", .wait 300, .type "scratchpad", .key "Return", .wait 300,
    .chord ["alt"] "x", .wait 300, .type "slender-mode", .key "Return", .wait 800,
    .typeSlow "theorem x : 1 = 2 := rfl", .wait 3500, .shot "a7-scratch",
    .observe "(with-current-buffer \"scratchpad\" (list major-mode slender--attached slender--uri (mapcar (lambda (d) (truncate-string-to-width (plist-get d :message) 60)) slender-diag--items)))"]),
  ("session", [.wait 3500, .observe "(progn (require 'org) (require 'ob-slender) (with-temp-buffer (org-mode) (insert \"#+begin_src lean :session s\\ndef answer := 41\\n#eval 1\\n#+end_src\\n#+begin_src lean :session s\\n#eval answer + 1\\n#+end_src\\n\") (goto-char (point-max)) (forward-line -2) (let ((org-confirm-babel-evaluate nil)) (org-babel-execute-src-block nil nil '((:results . \"output silent\"))))))"]),
  ("trust", [.wait 4500, ctrl "c", ctrl "d", .wait 2000, .shot "e3-overview",
    .observe "(with-current-buffer \"*slender-audit*\" (buffer-substring-no-properties (point-min) (min (point-max) 420)))",
    .type "q", .wait 300]
    -- Every kind of change in trust, typed line by line from the bottom up: an axiom replaced
    -- by a new one and a theorem using it, a proof now resting on sorry, and a proof that no
    -- longer does, nor does the theorem built on it.
    ++ gotoLine 23 ++ [ctrl "a", ctrl "k", .type "theorem useMagic : 1 = 2 := sneaky"]
    ++ gotoLine 21 ++ [ctrl "a", ctrl "k", .type "axiom sneaky : 1 = 2"]
    ++ gotoLine 17 ++ [ctrl "a", ctrl "k", .type "  sorry"]
    ++ gotoLine 12 ++ [ctrl "a", ctrl "k", .type "  induction t <;> simp [size] <;> omega",
    ctrl "x", ctrl "s", .wait 300, ctrl "c", ctrl "x", .type "t", .wait 6000, .shot "e5-trust-diff",
    .expect "(with-current-buffer \"*slender-trust*\" (buffer-string))"
      ["new axiom  Demo.sneaky", "now rests on sorry  Demo.chatty",
       "now uses Demo.sneaky  Demo.useMagic", "no longer rests on sorry  Demo.size_pos",
       "no longer rests on sorry  Demo.usesSorry", "removed  Demo.magic"],
    -- The fixture must come back as it was.
    .expect "(with-current-buffer \"craft.lean\" (let ((old (slender-trust--old-text))) (erase-buffer) (insert old) (save-buffer) (equal (buffer-string) (slender-trust--old-text))))" ["t"]]),
  ("jump", [.wait 5000] ++ gotoLine 5 ++ [ctrl "e", .chord ["alt"] "b", .chord ["alt"] ".", .wait 7000, .shot "f0-jump",
    .observe "(with-current-buffer (window-buffer (frame-first-window)) (list (buffer-name) (line-number-at-pos) buffer-read-only slender--attached (slender-conn-root slender--conn) (seq-count (lambda (d) (eql 1 (plist-get d :severity))) slender-diag--items) slender-tok-stats (hash-table-count slender--connections)))"]),
  ("pinned", [.wait 45000, .shot "f1-pinned",
    .observe "(with-current-buffer (window-buffer (frame-first-window)) (list major-mode slender--attached slender-tok-stats (and slender--conn (process-command (slender-conn-process slender--conn))) (with-current-buffer \" *slender-stderr*\" (buffer-substring-no-properties (max (point-min) (- (point-max) 700)) (point-max)))))"]),
  -- No server is there; the archive of a release is, in place of GitHub. Declined, then taken.
  ("offer", [.wait 3000, .shot "o0-offer",
    .expect "(prin1-to-string (slender--server-command (slender--root)))" ["lake", "serve"],
    -- Whoever goes on typing agrees to nothing.
    .type "de", .wait 300, .expect "(prin1-to-string (list slender-download--asked slender-download--running))" ["(t nil)"],
    .type "n", .wait 500, .expect "(prin1-to-string (slender-download-program))" ["nil"],
    .chord ["alt"] "x", .wait 300, .type "slender-download", .key "Return",
    .until_ "(with-current-buffer \"sample.lean\" (and slender--attached (slender-server-p)))", settled, .wait 500, .shot "o1-server",
    .expect "(prin1-to-string (list slender-program (process-command (slender-conn-process (buffer-local-value 'slender--conn (get-buffer \"sample.lean\"))))))" ["slender/servers/slender-", "serve"]]),
  ("verso", [settled, ctrl "c", ctrl "o", .until_ "(get-buffer \"*slender-preview*\")", .wait 700, .shot "v0-verso",
    .expect "(with-current-buffer \"*slender-preview*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["Points of a plane", "documented in Verso, with strong words, a link and", "• Pt is the type", "Pt.y (self : Pt) : Nat", "How far up; see Nat.succ.",
       "Mirrors p at the diagonal. A 2 * 3 is no emphasis.", "example : Nat := 1 + 1", "A second part", "Pt.flip ⟨1, 2⟩ evaluates"],
    -- Semantic colours, in signatures and in what the text quotes.
    .expect "(with-current-buffer \"*slender-preview*\" (goto-char (point-min)) (search-forward \"Pt.flip (\") (prin1-to-string (get-text-property (match-beginning 0) 'face)))" ["slender-"],
    -- TAB to the declarations and the link, RET to the source.
    .chord ["alt"] ">", .chord ["shift"] "Tab", .wait 200, .key "Return", .wait 500, .shot "v1-source",
    .expect "(with-selected-window (selected-window) (list (buffer-name) (buffer-substring-no-properties (pos-bol) (pos-eol))))" ["verso.lean", "theorem Pt.flip_twice"]]),
  -- The first koan, answered wrongly and then rightly, and on to the second.
  ("koans", [settled, .chord ["alt"] "x", .wait 300, .type "slender-koans", .key "Return",
    .until_ "(with-current-buffer \"01-equality.lean\" (equal slender-koans--state '(open . 2)))", .wait 300, .shot "k0-koan",
    .chord ["alt"] "d", .type "rfl", .until_ "(with-current-buffer \"01-equality.lean\" (equal slender-koans--state '(open . 1)))",
    ctrl "s", .type "sorry", .key "Return", .chord ["alt"] "b", .chord ["alt"] "d", .type "5",
    .until_ "(with-current-buffer \"01-equality.lean\" (equal (car slender-koans--state) 'wrong))", .shot "k1-wrong",
    .expect "(with-current-buffer \"01-equality.lean\" (> (length (flymake-diagnostics)) 0))" ["t"],
    ctrl "c", .chord ["alt"] "h", .wait 300, .shot "k2-hint",
    .key "BackSpace", .type "4", .until_ "(with-current-buffer \"01-equality.lean\" (equal slender-koans--state '(solved)))", .wait 300, .shot "k3-solved",
    ctrl "c", .chord ["alt"] "n", .until_ "(with-current-buffer \"02-functions.lean\" (car slender-koans--state))",
    .expect "(list (buffer-name (window-buffer (selected-window))) (slender-koans--solved))" ["02-functions.lean", "01-equality.lean"]]),
  -- Every other koan, solved as one who gives up: all hints, then the solution copied over.
  ("koansall",
    let koan (name : String) (hints : Nat) : List Step :=
      let state (s : String) := .until_ s!"(with-current-buffer \"{name}.lean\" {s})"
      [state "(eq 'open (car slender-koans--state))"]
      ++ (List.replicate (hints + 1) [ctrl "c", .chord ["alt"] "h", .wait 200]).flatten
      ++ [.type "y", .until_ "(get-buffer-window \"*slender-koan-solution*\")", .wait 200, .shot s!"k-{name}",
        ctrl "x", .type "o", ctrl "x", .type "h", .chord ["alt"] "w", ctrl "x", .type "o", ctrl "x", .type "h", .key "BackSpace", ctrl "y",
        state "(equal slender-koans--state '(solved))", ctrl "x", .type "1", ctrl "c", .chord ["alt"] "n", .wait 300]
    [settled, .chord ["alt"] "x", .wait 300, .type "slender-koans", .key "Return"]
    ++ koan "01-equality" 2 ++ koan "02-functions" 2 ++ koan "03-cases" 2 ++ koan "04-recursion" 2
    ++ koan "05-implication" 2 ++ koan "06-and-or" 2 ++ koan "07-exists" 2 ++ koan "08-rewriting" 3
    ++ koan "09-induction" 3 ++ koan "10-automation" 1 ++ koan "11-together" 2
    ++ [.expect "(list (length (slender-koans--solved)) (current-message))" ["11 ", "All 11 koans are solved"], .shot "k4-all"]),
  ("graph", [settled, ctrl "c", ctrl "x", .type "g", .until_ "(get-buffer \"*slender-graph*\")", .wait 300, .shot "e4-graph",
    .observe "(with-current-buffer \"*slender-graph*\" (buffer-substring-no-properties (point-min) (point-max)))",
    -- The node of `magic`, as drawn in the screenshot above.
    -- wtype has no pointer, and a virtual pointer of wlrctl lives for one call, too short for
    -- the compositor to enter a surface. This event is the one Emacs builds from a click.
    .observe "(let* ((posn (posn-at-x-y 100 436 (selected-frame)))) (setq unread-command-events (list (list 'mouse-1 posn))) (list (posn-area posn) (posn-object posn)))",
    .wait 800, .shot "e5-graph-click",
    .observe "(with-selected-window (selected-window) (list (buffer-name) (line-number-at-pos) (buffer-substring-no-properties (line-beginning-position) (line-end-position))))",
    -- The keyboard way: into the graph window, RET, a name.
    .observe "(progn (select-window (get-buffer-window \"*slender-graph*\")) (goto-char (point-min)))",
    .key "Return", .wait 500, .type "Demo.typo", .key "Return", .wait 800, .shot "e6-graph-key",
    .observe "(with-selected-window (selected-window) (list (buffer-name) (line-number-at-pos) (buffer-substring-no-properties (line-beginning-position) (line-end-position))))"]),
  ("trace", [.wait 4000] ++ gotoLine 4 ++ [ctrl "c", ctrl "x", .type "d", .wait 300, .type "sumTo 3", .key "Return", .wait 3000, .shot "f5-trace",
    .observe "(with-current-buffer \"prog.lean\" (list slender-trace-mode slender-trace--index (length slender-trace--steps) (append slender-trace--steps nil)))",
    .type "n", .wait 200, .type "n", .wait 200, .type "n", .wait 300, .shot "f6-trace-step",
    .type "p", .wait 300,
    .observe "(with-current-buffer \"prog.lean\" (list slender-trace--index (line-number-at-pos) header-line-format))",
    .type ">", .wait 300, .shot "f7-trace-last",
    .observe "(with-current-buffer \"prog.lean\" (list slender-trace--index (line-number-at-pos)))",
    .type "q", .wait 300,
    .observe "(with-current-buffer \"prog.lean\" (list slender-trace-mode buffer-read-only (buffer-modified-p)))"]),
  ("complete", [.wait 5000] ++ gotoLine 6 ++ [.chord ["alt"] "f", .wait 1200, .shot "f8-scope",
    .observe "(with-current-buffer \"sample.lean\" (length slender--highlights))"]
    ++ [.chord ["alt"] ">", .key "Return", .type "example : Nat := Nat.su", .wait 1500, .chord ["alt"] "x", .wait 200, .type "completion-at-point", .key "Return", .wait 2000, .shot "f9-complete",
    .observe "(and (get-buffer \"*Completions*\") (with-current-buffer \"*Completions*\" (buffer-substring-no-properties (point-min) (min (point-max) 240))))"]),
  ("termgoal", [.wait 5000, ctrl "c", ctrl "i", .wait 400] ++ gotoLine 16 ++ [ctrl "e", ctrl "b", .wait 1500, .shot "f10-term-goal",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (min (point-max) 200)))"]),
  ("tracing", let state := "(with-current-buffer \"trace.lean\" (list slender-trace-mode (mapcar #'car (append slender-trace--steps nil)) slender-trace--ending header-line-format))"
    let run (line : Nat) (prefix_ : List Step) (expr : String) : List Step :=
      [.type "q", .wait 300] ++ gotoLine line ++ prefix_ ++ [ctrl "c", ctrl "x", .type "d", .wait 300, .type expr, .key "Return"]
    [.wait 4000] ++ gotoLine 8 ++ [ctrl "u", ctrl "c", ctrl "x", .type "d", .wait 300, .type "total 2", .key "Return", .wait 3500, .shot "g0-into-callee", .observe state]
    ++ run 18 [] "fails" ++ [.wait 3500, .chord ["alt"] ">", .type ">", .wait 300, .shot "g1-failed", .observe state]
    ++ [.observe "(setq slender-trace-seconds 2)"]
    ++ run 23 [] "spin" ++ [.wait 12000, .shot "g2-limit", .observe "(with-current-buffer \"trace.lean\" (list slender-trace-mode (length slender-trace--steps) slender-trace--ending))"]
    ++ [.type "q", .wait 300] ++ gotoLine 13 ++ [ctrl "c", ctrl "x", .type "d", .wait 300, .type "pureSum 2", .key "Return", .wait 1500,
        .observe "(with-current-buffer \"*Messages*\" (buffer-substring-no-properties (max (point-min) (- (point-max) 120)) (point-max)))"]),
  ("spec", [.wait 3500, ctrl "c", ctrl "x", .type "s", .wait 9000, .shot "g3-spec",
    .expect "(with-current-buffer \"*slender-spec*\" (buffer-substring-no-properties (point-min) (point-max)))"
      ["vacuous  vacuous", "unused   unusedHyp", "needless needless", "stronger weak",
       "stronger oneSide", "echo     echo", "known    known", "Nat.add_comm", "Nat.le_antisymm"],
    .expect "(with-current-buffer \"*slender-spec*\" (string-search \"unfinished\" (buffer-string)))" ["nil"],
    .type "q", .wait 200]),
  -- The strip above the text: marks where the problems are, and a click that goes to one. There
  -- is no pointer here (see `graph`), so what is bound at that place is called with the event.
  ("map",
    let runs := "(with-selected-window (frame-first-window) (delq nil (mapcar #'cdr (slender-map--runs 100 (buffer-size) (cons (window-start) (window-end)) nil slender-map--marks 1))))"
    let click (percent : Nat) := .observe s!"(let ((posn (posn-at-x-y (/ (* {percent} (window-body-width (frame-first-window) t)) 100) 4 (selected-frame)))) (funcall-interactively (key-binding (vector 'header-line (list 'mouse-1 posn)) nil nil posn) (list 'mouse-1 posn)))"
    let line := "(with-selected-window (frame-first-window) (line-number-at-pos))"
    [settled, ctrl "c", ctrl "x", .type "M", .wait 800, .shot "map-0-top",
     -- A false statement without variables has no values to name.
     .until_ "(with-current-buffer \"map.lean\" (seq-some (lambda (o) (equal (overlay-get o 'after-string) \"  ✗ false\")) slender-refute--overlays))",
     .expect runs ["(slender-map-visible error slender-sorry warning)"],
     click 33, .wait 600, .shot "map-1-error", .expect line ["81"],
     click 65, .wait 600, .expect line ["161"],
     .chord ["alt"] ">", .wait 400, .shot "map-2-end", .expect runs ["(error slender-sorry "],
     ctrl "c", ctrl "x", .type "M", .wait 300, .expect "(with-current-buffer \"map.lean\" (list header-line-format))" ["(nil)"]]),
  -- By itself: a false statement is marked while its proof is open, and no longer once it is right.
  ("refute",
    let shown := "(with-current-buffer \"refute.lean\" (mapcar (lambda (o) (cons (line-number-at-pos (overlay-start o)) (substring-no-properties (overlay-get o 'after-string)))) (seq-filter (lambda (o) (overlay-get o 'after-string)) slender-refute--overlays)))"
    [settled, .until_ shown, .wait 300, .shot "rf-0-found",
     .expect shown ["(3 . \"  ✗ false for a = 0, b = 1\")", "(6 . \"  ✗ false for α = Nat, xs = [0], ys = [0, 1]\")",
       "(15 . \"  ✗ false for t = Tree.leaf\")"],
     -- What is true or proved, or cannot be evaluated, has no mark.
     .expect shown ["(29 . \"  ✗ false for h = 0\")", "(31 . \"  ✗ false for q = 1 / 2\")"],
     .expect s!"(length {shown})" ["5"]]
    -- An edit takes the mark away at once; the new statement is false too, and then it is true.
    ++ gotoLine 3 ++ [ctrl "s", .type "a - b", .key "Return", .key "BackSpace", .wait 100,
     .expect s!"(list (assq 3 {shown}))" ["(nil)"], .type "a", .until_ s!"(assq 3 {shown})", .wait 300, .shot "rf-1-edited",
     .expect shown ["(3 . \"  ✗ false for a = 0, b = 1\")", "(6 . ", "(15 . "],
     ctrl "e"] ++ gotoLine 3 ++ [ctrl "s", .type "= a", .key "Return", .key "BackSpace", .type "b",
     .until_ "(with-current-buffer \"refute.lean\" (eql slender-refute--done (buffer-chars-modified-tick)))", .wait 300,
     .expect s!"(list (assq 3 {shown}))" ["(nil)"], .shot "rf-2-true"]),
  ("harden", let text := "(with-current-buffer \"harden.lean\" (buffer-string))"
    let run (line : Nat) : List Step := gotoLine line ++ [ctrl "c", ctrl "x", .type "h", .wait 2500]
    -- The engine under all of this must reject what is wrong, whatever command comes after.
    let verdict (text : String) :=
      "(with-current-buffer \"harden.lean\" (save-excursion (goto-char (point-min)) (forward-line 6) (let ((pos (slender-doc-position)) got) (slender-rpc-call \"Slender.eval\" (list :position pos :text \"#check 1\" :logpoints (vector (list :line 6 :text \"" ++ text ++ "\")))  pos (lambda (r) (setq got (list :verdict (plist-get r :ok))))) (while (not got) (accept-process-output nil 0.05)) got)))"
    [settled, .expect (verdict "  no_such_tactic") [":verdict nil"],
     .expect (verdict "  [apply] simp") [":verdict nil"],
     .expect (verdict "  have _x : 1 = 1 := rfl") [":verdict t"]]
    ++ run 7 ++ run 10 ++ run 14 ++ run 17 ++ [.wait 2500, .shot "g4-harden",
      .expect "(with-current-buffer \"harden.lean\" (seq-count (lambda (d) (eql 2 (plist-get d :severity))) slender-diag--items))" ["0"],
      .expect text ["simp only [", "simp only [Nat.add_zero] at h", "simp only [Nat.add_zero]\\n", "grind only"],
      .expect "(with-current-buffer \"harden.lean\" (seq-count (lambda (d) (eql 1 (plist-get d :severity))) slender-diag--items))" ["0"]]),
  ("watch", let state := "(with-current-buffer \"prog.lean\" (mapcar (lambda (w) (mapcar #'cdr (slender-watch-values w))) slender-watches))"
    [.wait 4000] ++ gotoLine 7 ++ [ctrl "c", ctrl "x", .type "w", .wait 300, ctrl "a", ctrl "k", .type "sumTo 3", .key "Return", .wait 2500,
      .expect state ["\"3\""]] ++ gotoLine 4 ++ [ctrl "e", .type " + 1", .wait 3000, .shot "g5-watch",
      .expect state ["\"6\" \"3\""],
      .expect "(with-current-buffer \"*slender-watch*\" (buffer-string))" ["sumTo 3", "6", "3"],
      .key "BackSpace", .key "BackSpace", .key "BackSpace", .key "BackSpace", .wait 3000,
      .expect state ["(\"3\" \"6\" \"3\")"],
      .expect "(with-current-buffer \"prog.lean\" (buffer-modified-p))" ["t"]]),
  ("diff", let edit (old new : String) := s!"(with-current-buffer \"craft.lean\" (goto-char (point-min)) (search-forward \"{old}\") (replace-match \"{new}\" t t) (save-buffer) (buffer-modified-p))"
    [.wait 4500, .observe (edit "| .leaf => 1" "| .leaf => 2"), .observe (edit "  skip\\n" ""),
     .observe (edit "n + 0 = n := by\\n  have" "0 + n = n := by\\n  have"),
     ctrl "c", ctrl "x", .type "=", .wait 5000, .shot "g6-diff",
     .expect "(with-current-buffer \"*slender-diff*\" (buffer-string))"
       ["Demo.size definition changed", "Demo.usesSorry same text, new meaning: rests on",
        "Demo.chatty statement changed", "0 + n = n"],
     -- The fixture must come back as it was.
     .expect "(with-current-buffer \"craft.lean\" (let ((old (slender-trust--old-text))) (erase-buffer) (insert old) (save-buffer) (equal (buffer-string) (slender-trust--old-text))))" ["t"]]),
  ("profile", [.wait 7000] ++ gotoLine 3 ++ [ctrl "c", ctrl "x", .type "p", .wait 5000, .shot "g7-profile",
    .expect "(with-current-buffer \"profile.lean\" (mapcar (lambda (o) (list (line-number-at-pos (overlay-start o)) (substring-no-properties (overlay-get o 'after-string)) (get-text-property 2 'face (overlay-get o 'after-string)))) (reverse slender-profile--overlays)))"
      ["ms", "k hb", "slender-profile-worst"],
    .expect "(with-current-buffer \"profile.lean\" (let ((worst (cl-find 'slender-profile-worst slender-profile--overlays :key (lambda (o) (get-text-property 2 'face (overlay-get o 'after-string)))))) (line-number-at-pos (overlay-start worst))))" ["3"],
    -- Time and heartbeats of the line in the echo area, beside the hover of the tactic.
    ctrl "e", .wait 1500, .shot "g7-profile-eldoc",
    .expect "(current-message)" ["Elaboration:", "heartbeats"],
    ctrl "c", ctrl "x", .type "p", .wait 300,
    .expect "(with-current-buffer \"profile.lean\" (list (length slender-profile--overlays) eldoc-documentation-strategy))"
      ["(0 eldoc-documentation-default)"]]),
  ("manual", [.wait 3000, ctrl "c", ctrl "x", .type "m", .wait 1500, .shot "g8-manual",
    .expect "(with-current-buffer \"*info*\" (list Info-current-node (buffer-substring-no-properties (point-min) (point-max))))"
      ["Top", "Introduction", "Installation", "The first ten minutes", "Troubleshooting", "Limits"],
    .type "n", .wait 500, .type "n", .wait 500, .type "n", .wait 700, .shot "g9-manual-page",
    .expect "(with-current-buffer \"*info*\" (list Info-current-node (buffer-string)))" ["first ten minutes", "tour.lean"]]),
  -- The tutorial of the manual, step by step. If this fails, the manual is lying to a beginner.
  ("tour", let buffer := "(with-current-buffer \"tour.lean\" (buffer-string))"
    let errors := "(with-current-buffer \"tour.lean\" (seq-count (lambda (d) (eql 1 (plist-get d :severity))) slender-diag--items))"
    ([settled] : List Step) ++ gotoLine 4 ++ ([ctrl "e", ctrl "b", ctrl "c", ctrl "i",
      .until_ "(and (get-buffer \"*slender-goal*\") (with-current-buffer \"*slender-goal*\" (string-search \"double n\" (buffer-string))))", .shot "h0-tour-panel",
      .expect "(with-current-buffer \"*slender-goal*\" (buffer-string))" ["double n = 2 * n"],
      ctrl "c", ctrl "g", .until_ "(and (active-minibuffer-window) t)", .wait 300, .shot "h1-tour-next", .key "Return", .wait 2500, .shot "h2-tour-done",
      .expect buffer ["grind [double]"], .expect errors ["0"]] : List Step)
    ++ gotoLine 3 ++ ([ctrl "a", ctrl "s", .type "double n", .key "Return", .chord ["alt"] "b", .chord ["alt"] "b",
      .chord ["alt"] "d", .type "doubel", .wait 2500, .shot "h3-tour-typo", .expect buffer ["doubel n"],
      ctrl "c", ctrl "a", .until_ "(and (active-minibuffer-window) t)", .wait 300, .shot "h4-tour-fix", .key "Return", .wait 2500,
      .expect buffer ["theorem double_eq (n : Nat) : double n = 2 * n"], .expect errors ["0"],
      .chord ["alt"] ">", .key "Return", .type "theorem silly (n : Nat) (h : n < 0) : n = 5 := by omega", .key "Return", .wait 2500,
      ctrl "c", ctrl "x", .type "s", .wait 4000, .shot "h5-tour-spec",
      .expect "(with-current-buffer \"*slender-spec*\" (buffer-string))" ["silly", "the hypotheses contradict each other"],
      .chord ["alt"] ">",
      ctrl "c", ctrl "x", .type "w", .wait 300, ctrl "a", ctrl "k", .type "double 4", .key "Return", .wait 2500,
      .expect "(with-current-buffer \"tour.lean\" (mapcar (lambda (w) (mapcar #'cdr (slender-watch-values w))) slender-watches))" ["\"8\""]] : List Step)
    ++ gotoLine 1 ++ ([ctrl "e", .type " + 1", .wait 3000, .shot "h6-tour-watch",
      .expect "(with-current-buffer \"tour.lean\" (mapcar (lambda (w) (mapcar #'cdr (slender-watch-values w))) slender-watches))" ["(\"9\" \"8\")"],
      -- The proof of `double_eq` is broken now, and no mark may say otherwise.
      .expect "(with-current-buffer \"tour.lean\" (memq 3 (mapcar (lambda (o) (line-number-at-pos (overlay-start o))) slender-diag--marks)))" ["nil"]] : List Step)),
  ("abort", [.wait 7000, .shot "f2-running",
    .observe "(with-current-buffer \"slow.lean\" (list slender-progress (mapcar #'process-id (process-list))))",
    ctrl "c", ctrl "x", .type "a", .wait 4000, .shot "f3-stopped",
    .observe "(with-current-buffer \"slow.lean\" (list :progress slender-progress :limit (marker-position slender-doc--limit) :paused slender-doc--paused))",
    .observe "(with-current-buffer \"*Messages*\" (buffer-substring-no-properties (max (point-min) (- (point-max) 120)) (point-max)))",
    ctrl "e", .type "-", .key "BackSpace", .wait 1500,
    .observe "(with-current-buffer \"slow.lean\" (list :progress slender-progress :diagnostics (length slender-diag--items)))",
    ctrl "c", ctrl "x", .type "a", .wait 4000, .shot "f4-resumed",
    .observe "(with-current-buffer \"slow.lean\" (list :progress slender-progress :limit slender-doc--limit :paused slender-doc--paused))"]),
  ("stock", [.wait 4500, ctrl "c", ctrl "q", .wait 300, .type "Nat.add", .key "Return", .wait 1500, .shot "b0-stock",
    .observe "(with-current-buffer \"*Messages*\" (buffer-substring-no-properties (max (point-min) (- (point-max) 300)) (point-max)))"]),
  -- Two things broken, each put right by its button: underlines turned off, then a dead server.
  ("doctor",
    let report := "(with-current-buffer \"*slender-doctor*\" (buffer-string))"
    let file (e : String) := s!"(with-current-buffer \"fixme.lean\" {e})"
    [settled, .until_ (file "(flymake-diagnostics)"),
    .chord ["alt"] "x", .wait 300, .type "flymake-mode", .key "Return", .wait 300,
    .expect (file "(list (flymake-diagnostics))") ["(nil)"],
    .chord ["alt"] "x", .wait 300, .type "slender-doctor", .key "Return", .wait 800,
    .expect report ["✗ diagnostics through flymake: not shown", "Show them"],
    ctrl "x", .type "o", .key "Tab", .wait 200, .shot "doctor-0-broken", .key "Return",
    .until_ (file "(flymake-diagnostics)"), .type "g", .wait 800,
    .expect report ["✓ diagnostics through flymake: shown"],
    .expect (file "(progn (setq slender-restart-limit 0) (delete-process (slender-conn-process slender--conn)) 'dead)") ["dead"], .wait 500,
    .type "g", .wait 800, .shot "doctor-1-dead", .expect report ["✗ running nothing", "Restart the server"],
    .key "Tab", .key "Return", .until_ (file "(and slender--attached (flymake-diagnostics))"), .type "g", .wait 800,
    .expect report ["✓ running", "✓ document open on the server"], .shot "doctor-2-well",
    .type "w", .wait 300, .expect "(current-kill 0)" ["slender 0.", "Emacs ", "✓ running"]]),
  -- The server ends by itself while there are unsaved edits: they are there for the next one. The
  -- fourth end within a minute is the last.
  ("revive",
    let file (e : String) := s!"(with-current-buffer \"fixme.lean\" {e})"
    let died := "(progn (setq died slender--conn) (signal-process (slender-conn-process slender--conn) 'KILL) 'killed)"
    let back := "(and slender--attached (not (eq slender--conn died)) (slender-server-p) (null slender-progress) (flymake-diagnostics))"
    [settled] ++ gotoLine 2 ++ [ctrl "e", .type " -- unsaved", .wait 1000,
    .expect (file died) ["killed"], .until_ (file back), .wait 500, .shot "revive-0-back",
    .expect (file "(list (buffer-modified-p) (slender-tok-verify))") ["(t "],
    .expect (file died) ["killed"], .until_ (file back), .expect (file died) ["killed"], .until_ (file back),
    .expect (file died) ["killed"], .wait 2500, .expect (file "(list slender--conn (current-message))") ["(nil ", "slender-doctor explains"],
    .chord ["alt"] "x", .wait 300, .type "slender-restart-server", .key "Return", .until_ (file back)]),
  ("help", [.wait 5000, .observe "(with-current-buffer \"fixme.lean\" (mapcar (lambda (d) (plist-get d :code)) slender-diag--items))"]
    ++ gotoLine 4 ++ [ctrl "c", .type "?", .wait 5000, .shot "e0-explain",
    .observe "(with-current-buffer \"*Messages*\" (buffer-substring-no-properties (max (point-min) (- (point-max) 240)) (point-max)))",
    .observe "(and (get-buffer \"*slender-explain*\") (with-current-buffer \"*slender-explain*\" (buffer-substring-no-properties (point-min) (min (point-max) 260))))",
    .chord ["alt"] "x", .wait 300, .type "slender-doctor", .key "Return", .wait 800, .shot "e1-doctor",
    .observe "(with-current-buffer \"*slender-doctor*\" (buffer-substring-no-properties (point-min) (point-max)))",
    .chord ["alt"] "x", .wait 300, .type "slender-menu", .key "Return", .wait 800, .shot "e2-menu", ctrl "g", .wait 300,
    -- Rename no longer waits: it finishes after the command has returned.
    .observe "(with-current-buffer \"fixme.lean\" (buffer-modified-p))"]),
  ("query", [.wait 5000, ctrl "c", ctrl "i", .wait 300] ++ gotoLine 23 ++ [
    ctrl "a", .chord ["alt"] "m", .wait 2500, .shot "40-suggestions",
    .observe "(with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max)))",
    ctrl "c", ctrl "q", .wait 300, .type "Nat.add, comm", .key "Return", .wait 2000,
    .key "Tab", .wait 400, .key "Tab", .wait 700, .shot "41-query-results", ctrl "g", .wait 300,
    ctrl "c", ctrl "s", .wait 800, .shot "42-timing",
    .observe "(with-current-buffer \"*slender-timing*\" (buffer-substring-no-properties (point-min) (min (point-max) 400)))"]),
  -- Theorems found by what they can do for the goal at point, by pattern and by type.
  ("roles",
    let ask (q : String) (want : List String) (shot : String) : List Step :=
      [ctrl "c", ctrl "q", .wait 300, .type q, .key "Return", .until_ "(> (minibuffer-depth) 0)", .wait 2500,
       .key "Tab", .wait 400, .key "Tab", .wait 600, .shot shot,
       .expect "(with-current-buffer \"*Completions*\" (buffer-substring-no-properties (point-min) (point-max)))" want,
       ctrl "g", .wait 400]
    [settled] ++ gotoLine 4 ++ [ctrl "e"]
    ++ ask ":solves" ["Nat.le_of_lt "] "ro-0-solves"
    -- Not the theorem itself, which would prove it in a circle.
    ++ [.expect "(with-current-buffer \"*Completions*\" (list (string-search \"weaker\" (buffer-string))))" ["(nil)"]]
    ++ ask ":intro, trans" ["Nat.le_trans "] "ro-1-intro"
    ++ gotoLine 7 ++ [ctrl "e"] ++ ask ":elim" ["Or.elim "] "ro-2-elim"
    ++ ask "?a + ?b = ?b + ?a, Nat" ["Nat.add_comm "] "ro-3-pattern"
    ++ ask ": Nat → Nat → Bool" ["Nat.ble ", "Nat.beq "] "ro-4-type"
    ++ [ctrl "c", ctrl "q", .wait 300, .type ":nonsense", .key "Return", .wait 1000,
      .expect "(with-current-buffer \"*Messages*\" (buffer-string))" ["no role :nonsense"], ctrl "c", ctrl "q", .wait 300,
      .type "Nat.add, comm", .key "Return", .wait 1500, .type "Nat.add_comm", .key "Return", .wait 500,
      .expect "(with-current-buffer \"roles.lean\" (buffer-string))" ["sorryNat.add_comm"]]),
  ("typing", [.wait 5000] ++ gotoLine 13 ++ [
    ctrl "e", .type " ", .wait 50, .type "Point.add", .wait 20, .shot "20-typed-instant",
    .wait 1500, .shot "21-typed-settled",
    .observe "(with-current-buffer \"sample.lean\" slender-tok-stats)",
    .key "Return", .type "def nn : ", .type "\\", .type "nat", .type " := 0", .wait 2000,
    .shot "22-input-method",
    .observe "(with-current-buffer \"sample.lean\" (buffer-substring-no-properties (line-beginning-position) (line-end-position)))"]),
  ("basic", [
    .wait 6000, .shot "01-open",
    .observe "(with-current-buffer \"sample.lean\" slender-tok-stats)",
    ctrl "c", ctrl "i", .wait 300] ++ gotoLine 15 ++ [.wait 1500, .shot "02-goal"])
]

/-- What a desktop session has: no devShell, no Lake variables, and the PATH of a NixOS login, the
user's profile, then the system's. With `withLean`, also the `bin` of the Lean that built the
server, where an elan install would put Lean: a server built with `lake build` finds Lean there. -/
def desktopEnv (withLean := false) : IO (List String) := do
  let user := (← IO.getEnv "USER").getD "nobody"
  let prefix_ ← IO.Process.output { cmd := "lean", args := #["--print-prefix"] }
  let leanBin := if withLean then s!":{System.FilePath.mk prefix_.stdout.trimAscii.toString / "bin"}" else ""
  -- The server of this checkout, not the one the profile may have.
  let cwd ← IO.currentDir
  let own := if withLean then s!"{cwd / ".lake" / "build" / "bin"}:" else ""
  return ["env", "-u", "LEAN_SYSROOT", "-u", "LEAN_PATH", "-u", "LAKE", "-u", "LEAN_CC", "-u", "LEAN_AR",
   "-u", "ELAN_TOOLCHAIN", "-u", "LD_LIBRARY_PATH",
   s!"PATH={own}/etc/profiles/per-user/{user}/bin:/run/current-system/sw/bin{leanBin}"]

def drive (r : Report) (name : String) : IO Unit := do
  let some (_, steps) := scenarios.find? (·.1 == name)
    | r.fail s!"no scenario {name}"
  let file := if name.startsWith "fix" || name == "help" || name == "doctor" || name == "revive" then "test/fixme.lean"
    else if name == "proof2" || name == "termgoal" || name == "docgoals" then "test/proof.lean"
    else if name == "log" || name == "trace" || name == "watch" then "test/prog.lean"
    else if name == "abort" then "test/slow.lean"
    else if name == "tour" || name == "film" then "test/tour.lean"
    else if name == "profile" then "test/profile.lean"
    else if name == "harden" then "test/harden.lean"
    else if name == "echo" || name == "latency" then "test/hover.lean"
    else if name == "spec" then "test/spec.lean"
    else if name == "indent" then "test/indent.lean"
    else if name == "lemmasteps" then "test/steps.lean"
    else if name == "expand" || name == "seltype" then "test/expand.lean"
    else if name == "guards" then "test/guards.lean"
    else if name == "holes" then "test/holes.lean"
    else if name == "roles" then "test/roles.lean"
    else if name == "map" then "test/map.lean"
    else if name == "refute" then "test/refute.lean"
    else if name == "imports" then "test/imports.lean"
    else if name == "lint" then "test/lint.lean"
    else if name == "verso" then "test/verso.lean"
    else if name == "clause" then "test/clause.lean"
    else if name == "normal" then "test/normal.lean"
    else if name == "search" || name == "searchproject" || name == "replaceproject" then "test/search.lean"
    else if name == "inspect" then "test/inspect.lean"
    else if name == "run" then "test/run.lean"
    else if name == "repair" then "test/tour.lean"
    else if name == "prose" then "test/prose.lean"
    else if name == "tracing" then "test/trace.lean"
    -- A project pinned to another Lean than this binary, with that Lean in its own flake.
    else if name == "pinned" then "test/pinned/Main.lean"
    else if name == "craft" || name == "move" || name == "snippet" || name == "scope" || name == "describe" || name == "step" || name == "trust" || name == "graph" || name == "diff" then "test/craft.lean" else "test/sample.lean"
  let desktop ← desktopEnv
  let s ← startSession "test/drive-init.el" file
    (env := if name == "stock" then [("SLENDER_STOCK", "1")]
      else if name == "film" || name == "echo" then [("SLENDER_SHOTS", "1")]
      else if name == "offer" then [("SLENDER_OFFER", "1")]
      else if name == "pinned" then [("SLENDER_FIND_SERVER", "1")] else [])
    (prefixCmd := if name == "pinned" then desktop else [])
  try
    for st in steps do
      progress st.describe
      s.filmed r st
    progress "final check of handler errors"
    let sock := (s.runtime / "emacs" / "drive").toString
    let (_, out) ← (s.tool sh!"emacsclient -s {sock} --eval slender-rpc-errors").capture
    if out.trimAscii.toString != "nil" then r.fail s!"handler errors: {out}"
  finally
    s.child.kill

/-- Copies the benchmark file outside any Lake project, so no client picks up `lake`. -/
def benchFile (source := "Lean/Meta/SynthInstance.lean") : IO String := do
  let dir : System.FilePath := (← IO.getEnv "TMPDIR").getD "/tmp" ++ "/slender-bench"
  IO.FS.createDirAll dir
  let target := dir / (System.FilePath.mk source).fileName.get!
  -- The Lean package ships its sources, the same version the server runs.
  let prefix_ ← IO.Process.output { cmd := "lean", args := #["--print-prefix"] }
  let text ← IO.FS.readFile (System.FilePath.mk prefix_.stdout.trimAscii.toString / "src" / "lean" / source)
  IO.FS.writeFile target text
  return target.toString

def benchSteps (client : String) (settleMs lastLine : Nat) : List Step :=
  let report (label : String) := Step.observe s!"(bench-report \"{label}\")"
  [.wait 1200, .shot s!"{client}-checking", .wait 4800, report "open",
   .wait settleMs, report "settled", .shot s!"{client}-top"]
    ++ gotoLine lastLine
    ++ [.wait 4000, report "eof-before-edit", .shot s!"{client}-eof"]
    ++ (if client.startsWith "slender" then [.observe "(with-current-buffer (window-buffer (frame-first-window)) (list slender-progress (slender-tok-verify)))"] else [])
    ++ gotoLine 200
    ++ [ctrl "e", .wait 3000, report "reset", .observe "(profiler-start 'cpu)",
        .typeSlow " /- typing into a real buffer while the server rechecks everything below -/",
        .wait 2000, report "typing", .shot s!"{client}-typed",
        .observe "(bench-profile-report)"]

/-- Tasks that test something on their own, for the ledger. -/
def ledgerTasks : List String := ["check", "bench", "archive-check", "multi", "overview", "visible", "mcp", "mcp-agent"]

/-- The cells of each row of the Org tables in `text`, without rules and blank first cells. -/
def tableRows (text : String) : List (List String) :=
  (text.splitOn "\n").filterMap fun line =>
    if !line.startsWith "|" || line.startsWith "|-" then none else
    let cells := (line.splitOn "|").map (·.trimAscii.toString)
    match cells.drop 1 |>.dropLast with
    | [] => none
    | first :: rest => if first.isEmpty then none else some (first :: rest)

/--
Holds the matrix, the ledger and the suite to each other. Every claim names evidence, all
evidence exists, and every scenario is evidence for something. Reports all of it in one run.
-/
def ledger (r : Report) : IO Unit := do
  let headers := ["Feature", "PIDE feature", "Unique strength"]
  let claims := (tableRows (← IO.FS.readFile "docs/matrix.org")).filter fun row =>
    !headers.contains row.head! && !row.contains "-"
  let rows := (tableRows (← IO.FS.readFile "docs/ledger.org")).filter (·.head! != "Feature")
  let ertTests := ((← IO.FS.readFile "test/slender-tests.el").splitOn "(ert-deftest ").map
    fun s => ((s.splitOn " ").headD "")
  let names := rows.map (·.head!)
  for c in claims do
    unless names.contains c.head! do r.fail s!"ledger: no row for the claim {c.head!}"
  let claimed := claims.map (·.head!)
  let mut used : List String := []
  let mut unbacked : List String := []
  for row in rows do
    let feature := row.head!
    unless claimed.contains feature do r.fail s!"ledger: {feature} claims nothing in the matrix"
    for ev in (row.getD 1 "").splitOn "," do
      let ev := ev.trimAscii.toString
      match ev.splitOn ":" with
      | ["none"] => unbacked := feature :: unbacked
      | ["drive", n] =>
        used := n :: used
        unless scenarios.any (·.1 == n) do r.fail s!"ledger: no scenario {n}"
      | ["ert", n] =>
        unless ertTests.contains n do r.fail s!"ledger: no ERT test {n}"
      | ["unit", n] =>
        unless ← System.FilePath.pathExists s!"test/{n}.lean" do r.fail s!"ledger: no test/{n}.lean"
      | ["task", n] =>
        unless ledgerTasks.contains n do r.fail s!"ledger: no task {n}"
      | _ => r.fail s!"ledger: unreadable evidence {ev} for {feature}"
  for (n, _) in scenarios do
    unless used.contains n do r.fail s!"ledger: scenario {n} backs no claim"
  IO.println s!"ledger: {rows.length} claims, {rows.length - unbacked.length} with tests"
  for f in unbacked.reverse do IO.println s!"  no test: {f}"

/-- Lean sees a long file only as far as it was shown, and jumping extends it. -/
def visibleCheck (r : Report) : IO Unit := do
  let file ← benchFile
  let s ← startSession "test/bench-init.el" file
    [("BENCH_CLIENT", "slender"), ("SLENDER_VISIBLE", "1")]
  let state := "(with-current-buffer (window-buffer (frame-first-window)) (list :limit (and slender-doc--limit (marker-position slender-doc--limit)) :size (buffer-size) :checking slender-progress))"
  try
    for st in [.wait 5000, .observe state, .shot "visible-top"] ++ gotoLine 1040 ++
        [.wait 6000, .observe state, .shot "visible-eof",
         .observe "(with-current-buffer (window-buffer (frame-first-window)) (slender-tok-verify))"] do
      s.play r st
  finally
    s.child.kill

/-- A file outside any project, with a server started as an editor starts it: no Lake variables. -/
def standalone (r : Report) (emacs : String := "emacs") : IO Unit := do
  let dir : System.FilePath := "build/standalone-probe"
  IO.FS.removeDirAll dir <|> pure ()
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "lean-toolchain") ""
  IO.FS.writeFile (dir / "one.lean") "def standalone : Nat := 1\n#eval standalone\n"
  let cmd := (sh!"env -u LEAN_SYSROOT -u LEAN_PATH -u LAKE {emacs} --batch -l test/standalone.el").argv
    [(dir / "one.lean").toString]
  r.step "standalone file" cmd

/-- `slender version` and `slender help` in every spelling, and an unknown word. -/
def commandLine (r : Report) : IO Unit := do
  let ask (args : Array String) (code : UInt32) (wants : List String) : IO Unit := do
    let out ← IO.Process.output { cmd := ".lake/build/bin/slender", args }
    if out.exitCode != code then r.fail s!"slender {args}: exit {out.exitCode}, not {code}"
    for want in wants do
      unless ((if code == 0 then out.stdout else out.stderr).splitOn want).length > 1 do
        r.fail s!"slender {args} lacks {want}: {out.stdout}{out.stderr}"
  let some version := lineValue (← IO.FS.readFile "lisp/slender.el") ";; Version: " "\n"
    | r.fail "no version in lisp/slender.el"
  for word in ["version", "--version", "-version", "-V"] do
    ask #[word] 0 [s!"slender {version} (built in a checkout)", s!"Lean {Lean.versionString}", ".lake/build/bin/slender"]
  for word in ["help", "--help", "-help", "-h"] do ask #[word] 0 ["usage: slender", "serve", "--version"]
  ask #[] 2 ["usage: slender"]
  ask #["----help"] 0 ["usage: slender"]
  ask #["---version"] 0 [s!"slender {version}"]
  for typo in [#["--hepl"], #["--", "helpsl"]] do ask typo 2 ["Did you mean: slender --help"]
  for command in ["serve", "mcp", "audit", "lake", "lean", "keywords", "lean-version", "lean-commit", "version"] do
    ask #["help", command] 0 [s!"usage: slender {command}"]
    ask #[command, "--help"] 0 [match command with
      | "lean" => "--run" | "lake" => "USAGE" | _ => s!"usage: slender {command}"]
  ask #["audit"] 2 ["Did you mean: slender audit FILE"]
  ask #["nonsense"] 2 ["cannot make sense of: nonsense", "usage: slender"]

/-- Talks to `slender mcp` as an agent would and checks what comes back. -/
def mcpCheck (r : Report) : IO Unit := do
  let call (id : Nat) (name args : String) : String :=
    "{\"jsonrpc\":\"2.0\",\"id\":" ++ toString id ++ ",\"method\":\"tools/call\",\"params\":{\"name\":\"" ++ name ++ "\",\"arguments\":" ++ args ++ "}}"
  let file := "\"file\":\"test/craft.lean\""
  let lines := [
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}",
    "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}",
    call 3 "lean_check" ("{" ++ file ++ "}"),
    call 4 "lean_goal" ("{" ++ file ++ ",\"line\":12,\"column\":2}"),
    call 5 "lean_fixes" ("{" ++ file ++ ",\"line\":25,\"column\":45}"),
    call 6 "lean_next_step" ("{" ++ file ++ ",\"line\":31,\"column\":2}"),
    call 7 "lean_search" ("{" ++ file ++ ",\"line\":12,\"query\":\"Nat.add, comm\"}"),
    call 8 "lean_eval" ("{" ++ file ++ ",\"line\":23,\"text\":\"1 + 41\"}"),
    call 9 "lean_audit" ("{" ++ file ++ "}")]
  let child ← IO.Process.spawn {
    cmd := ".lake/build/bin/slender", args := #["mcp"], stdin := .piped, stdout := .piped }
  let (stdin, child) ← child.takeStdin
  stdin.putStr ("\n".intercalate lines ++ "\n")
  stdin.flush
  let out ← child.stdout.readToEnd
  discard child.wait
  for l in out.splitOn "\n" do
    IO.println (String.ofList (l.toList.take 300))
  for want in ["lean_next_step", "Unknown", "size t > 0", "Nat.add_comm", "42", "sorryAx", "simp"] do
    unless (out.find? want).isSome do r.fail s!"mcp output lacks {want}"

/--
A live agent session against the MCP server: the latest Claude Code, with no tool but those of
`slender mcp`, checks a file, reads a goal and asks for a fix. Not part of `check`, since it
costs model calls; the session is kept in `build/mcp-agent/session.jsonl`.
-/
def mcpAgent (r : Report) : IO Unit := do
  let dir : System.FilePath := "build/mcp-agent"
  IO.FS.createDirAll dir
  let cwd ← IO.currentDir
  let config := dir / "mcp.json"
  IO.FS.writeFile config <| "{\"mcpServers\":{\"slender\":{\"command\":\"" ++
    (cwd / ".lake/build/bin/slender").toString ++ "\",\"args\":[\"mcp\"]}}}\n"
  let file := (cwd / "test/craft.lean").toString
  let prompt := s!"Use only the tools of the slender MCP server, and do not edit any file. " ++
    s!"The file is {file}. 1) Call lean_check on it and list the errors. " ++
    "2) Call lean_goal at line 12, column 2 and give the goal. " ++
    "3) Call lean_fixes at line 25, column 44 and give the fix it offers. Answer in three short lines."
  let out ← IO.Process.output {
    cmd := "nix", cwd := dir,
    args := #["run", "github:sadjow/claude-code-nix", "--", "--dangerously-skip-permissions",
      "--strict-mcp-config", "--mcp-config", (cwd / config).toString,
      "--disallowedTools", "Edit Write Bash NotebookEdit",
      "--output-format", "stream-json", "--verbose", "-p", prompt] }
  IO.FS.writeFile (dir / "session.jsonl") out.stdout
  if out.exitCode != 0 then r.fail s!"mcp-agent: exit {out.exitCode}: {out.stderr.take 400}"
  for want in ["\"status\":\"connected\"", "mcp__slender__lean_check", "mcp__slender__lean_goal",
      "mcp__slender__lean_fixes", "Unknown identifier", "size t > 0", "Nat.add_comm"] do
    unless (out.stdout.find? want).isSome do r.fail s!"mcp-agent: the session lacks {want}"

/-- Saving a file rechecks what imports it, in a real two-file Lake project. -/
def multiFile (r : Report) : IO Unit := do
  let dir : System.FilePath := "build/multi"
  IO.FS.removeDirAll dir <|> pure ()
  IO.FS.createDirAll dir
  IO.FS.writeFile (dir / "lakefile.toml")
    "name = \"multi\"\n[[lean_lib]]\nname = \"Dep\"\n[[lean_lib]]\nname = \"Use\"\n"
  IO.FS.writeFile (dir / "Dep.lean") "def val : Nat := 1\n"
  IO.FS.writeFile (dir / "Use.lean") "import Dep\n\nexample : val = 1 := rfl\n"
  let code ← (sh!"lake build Dep").inDir dir |>.status
  if code != 0 then r.fail "lake build Dep"
  let s ← startSession "test/drive-init.el" (dir / "Use.lean").toString
  let diags := "(with-current-buffer \"Use.lean\" (mapcar (lambda (d) (plist-get d :message)) slender-diag--items))"
  try
    for st in [.wait 4000, .observe diags, ctrl "x", ctrl "f", .wait 400] ++
        [.type "Dep.lean", .wait 200, .key "Return", .wait 1500] ++
        -- Unsaved: the dependent must see it all the same.
        [.chord ["alt"] ">", ctrl "b", .key "BackSpace", .type "2", .wait 7000,
         .observe "(with-current-buffer \"Dep.lean\" (buffer-modified-p))", .observe diags,
         .shot "99-unsaved",
         -- Undo, still unsaved: the error must go away.
         .key "BackSpace", .type "1", .wait 7000, .observe diags,
         -- Saving for real ends the shadow.
         .key "BackSpace", .type "2", ctrl "x", ctrl "s", .wait 6000, .observe diags,
         .observe "(file-exists-p \".lake/slender-shadow/Dep.olean\")"] do
      s.play r st
    let sock := (s.runtime / "emacs" / "drive").toString
    let (_, out) ← (s.tool sh!"emacsclient -s {sock} --eval slender-rpc-errors").capture
    if out.trimAscii.toString != "nil" then r.fail s!"handler errors: {out}"
  finally
    s.child.kill

/-- The overview of a project whose files are open, built, failed and dependent on the failed one:
checked in the background, repaired and built, all with keys. -/
def overviewFile (r : Report) : IO Unit := do
  let dir : System.FilePath := "build/overview"
  IO.FS.removeDirAll dir <|> pure ()
  IO.FS.createDirAll (dir / "Lib")
  IO.FS.writeFile (dir / "lakefile.toml")
    "name = \"overview\"\ndefaultTargets = [\"Lib\"]\n[[lean_lib]]\nname = \"Lib\"\nglobs = [\"Lib.+\"]\n"
  IO.FS.writeFile (dir / "Lib" / "Base.lean") "def a : Nat := 1\n"
  IO.FS.writeFile (dir / "Lib" / "Hole.lean") "import Lib.Base\n\ntheorem t : a = 1 := sorry\n"
  IO.FS.writeFile (dir / "Lib" / "Bad.lean") "import Lib.Base\n\ntheorem u : a = 2 := rfl\n"
  IO.FS.writeFile (dir / "Lib" / "After.lean") "import Lib.Bad\n\ntheorem v : a = 2 := u\n"
  -- It fails, as it should: Bad is wrong.
  if (← (sh!"lake build").inDir dir |>.status) == 0 then r.fail "the broken project builds"
  let s ← startSession "test/drive-init.el" (dir / "Lib" / "Base.lean").toString
  let list := "(with-current-buffer \"*slender-overview: overview*\" (concat mode-line-process \"\\n\" (replace-regexp-in-string \" +\" \" \" (buffer-substring-no-properties (point-min) (point-max)))))"
  let has (row : String) := s!"(string-search \"{row}\" {list})"
  try
    for st in [settled, ctrl "c", ctrl "x", .type "O", .until_ (has "of 4 fine"), .wait 500, .shot "ov-0-built",
        .expect list ["1 of 4 fine, 1 sorry", "not built Lib/After.lean", "not built Lib/Bad.lean",
          "checked Lib/Base.lean", "built 1 Lib/Hole.lean"],
        -- Bad is the second row.
        .type "n", .type "c", .until_ (has "errors 2 Lib/Bad.lean"), .shot "ov-1-checked",
        .expect "(buffer-name (window-buffer (selected-window)))" ["*slender-overview: overview*"],
        .type "f", .wait 300, .expect s!"(list {has "Lib/Base.lean"} (natnump {has "Lib/Hole.lean"}))" ["(nil t)"],
        .type "f", .wait 300,
        -- Change the base, so that Bad is right and Hole is out of date.
        .chord ["alt"] "<", .type "n", .type "n", .key "Return", .wait 800,
        .chord ["alt"] ">", ctrl "b", .key "BackSpace", .type "2", ctrl "x", ctrl "s",
        .until_ (has "import changed 1 Lib/Hole.lean"), .until_ (has "checked Lib/Bad.lean"), .shot "ov-2-changed",
        ctrl "x", .type "o", .type "b", .until_ (has "\\n built Lib/After.lean"), .wait 500, .shot "ov-3-built",
        .expect list ["3 of 4 fine, 1 sorry", "checked Lib/Bad.lean", "checked Lib/Base.lean"],
        .expect "(with-current-buffer \"*compilation*\" (list (string-search \"\\e\" (buffer-string)) (natnump (string-search \"\\nwarning: Lib/Hole.lean:3:8:\" (buffer-string)))))" ["(nil t)"]] do
      s.play r st
    let sock := (s.runtime / "emacs" / "drive").toString
    let (_, out) ← (s.tool sh!"emacsclient -s {sock} --eval slender-rpc-errors").capture
    if out.trimAscii.toString != "nil" then r.fail s!"handler errors: {out}"
  finally
    s.child.kill

def bench (r : Report) (clients : List String) (settleMs : Nat)
    (source := "Lean/Meta/SynthInstance.lean") (inPlace : Option String := none) : IO Unit := do
  -- Eglot and lsp-mode run compiled, so compare like with like.
  let files ← lispFiles
  discard <| sh!"emacs --batch -L lisp -f batch-byte-compile {files}".capture
  for client in clients do
    IO.println s!"── {client}"
    -- A file of a Lake project, such as Mathlib, stays where it is, so its imports resolve.
    let file ← match inPlace with
      | some path => pure path
      | none => benchFile source
    let off := (← IO.getEnv "BENCH_OFF").getD ""
    let s ← startSession "test/bench-init.el" file [("BENCH_CLIENT", client), ("BENCH_OFF", off)]
    try
      let lines := (← IO.FS.lines file).size
      for st in benchSteps client settleMs (lines - 43) do s.play r st
    finally
      s.child.kill
      discard <| s.child.tryWait
    IO.sleep 1000
  for f in files do
    let elc := f ++ "c"
    if ← System.FilePath.pathExists elc then IO.FS.removeFile elc

/-- Regenerates the keyword table of the lexer tier from Lean's own grammar. -/
def genKeywords : IO UInt32 := do
  let words ← (sh!".lake/build/bin/slender keywords").lines
  let items := " ".intercalate (words.map (s!"\"{·}\""))
  IO.FS.writeFile "lisp/slender-keywords.el" s!";;; slender-keywords.el --- generated  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Wolfhard Prell
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Word-like tokens of Lean's grammar.  Generated by `lake exe tasks gen'; do not edit.

;;; Code:

(defconst slender-keywords-list
  '({items})
  \"Word-like tokens of the Lean grammar.\")

(defconst slender-keywords-regexp (regexp-opt slender-keywords-list 'symbols)
  \"Regexp matching `slender-keywords-list'.\")

(provide 'slender-keywords)
;;; slender-keywords.el ends here
"
  IO.println s!"{words.length} keywords"
  return 0

/-- Where the Doom under test lives: Doom from the flake in `build/doom/emacs`, its packages in
`build/doom/local`, the configuration in `test/doom`. `SLENDER_DOOM_SANDBOX` names another such
directory. None until `doom-setup` has run. -/
def doomEnv : IO (Option (List (String × String) × String)) := do
  let cwd ← IO.currentDir
  let root := (← IO.getEnv "SLENDER_DOOM_SANDBOX").getD (cwd / "build" / "doom").toString
  unless ← (System.FilePath.mk root / "emacs").pathExists do return none
  return some ([("EMACSDIR", s!"{root}/emacs/"), ("DOOMDIR", s!"{cwd / "test" / "doom"}/"),
    ("DOOMLOCALDIR", s!"{root}/local/")], s!"{root}/emacs")

/-- Builds the Doom under test: Doom and its modules pinned by the flake, then `doom sync`. -/
def doomSetup (r : Report) : IO Unit := do
  IO.FS.createDirAll "build/doom"
  r.step "doom: build" sh!"nix build .#doom -o build/doom/emacs"
  let some (env, emacsDir) ← doomEnv | r.fail "doom: build/doom/emacs is missing"
  let sync := env.foldl (fun c (k, v) => c.withEnv k v) sh!"{emacsDir}/bin/doom sync --force"
  r.step "doom: sync" sync

/-- The real module through a real `doom sync`, in the Doom of `doomEnv`. -/
def doomModule (r : Report) : IO Unit := do
  let some (env, emacsDir) ← doomEnv
    | r.fail "no Doom to test: run `lake exe tasks doom-setup`"
  let buf := "(with-current-buffer \"craft.lean\" "
  let steps : List Step := [
    .wait 16000, .shot "d0-open",
    .observe (buf ++ "(list major-mode slender--attached slender-program slender-diagnostics-ui (bound-and-true-p flycheck-mode) (bound-and-true-p flymake-mode) (bound-and-true-p evil-mode) (bound-and-true-p eglot--managed-mode) slender-tok-stats))"),
    .observe (buf ++ "(mapcar (lambda (e) (list (flycheck-error-line e) (flycheck-error-level e))) flycheck-current-errors))"),
    -- Goal panel from the localleader, in its popup.
    .type " ", .wait 300, .type "m", .wait 300, .type "i", .wait 900,
    .type "12G", .wait 300, .type "^", .wait 1500, .shot "d1-panel",
    .observe "(list (get-buffer-window \"*slender-goal*\") (with-current-buffer \"*slender-goal*\" (buffer-substring-no-properties (point-min) (point-max))))",
    -- SPC c a is Doom's own key and lands on a verified fix.
    .type "25G", .wait 300, .type "$", .type "B", .wait 300, .type "B", .wait 300, .type "B", .wait 500,
    .type " ", .wait 300, .type "c", .wait 300, .type "a", .wait 2500, .shot "d2-action", .key "Return", .wait 2500, .shot "d3-applied",
    .observe (buf ++ "(save-excursion (goto-char (point-min)) (forward-line 24) (buffer-substring-no-properties (pos-bol) (pos-eol))))"),
    -- Evil text object over a declaration.
    .type "16G", .wait 300, .type "vad", .wait 500, .shot "d4-textobj",
    .observe (buf ++ "(list (evil-visual-state-p) (buffer-substring-no-properties (region-beginning) (min (region-end) (+ 44 (region-beginning))))))"),
    .key "Escape", .wait 200,
    -- Motion, definition, folding.
    .type "]g", .wait 900, .observe (buf ++ "(line-number-at-pos))"),
    .type "19G", .wait 300, .type "$", .type "b", .wait 300, .type "gd", .wait 1500,
    .observe (buf ++ "(line-number-at-pos))"), ctrl "o", .wait 500,
    .type "15G", .wait 300, .type "za", .wait 900, .shot "d5-fold",
    .observe (buf ++ "(length slender--folds))"), .type "za", .wait 300,
    -- Live theorem search through Consult and Vertico.
    .type " ", .wait 300, .type "m", .wait 300, .type "/", .wait 700, .typeSlow "Nat.add, comm", .wait 2500, .shot "d6-consult",
    .observe "(with-current-buffer (window-buffer (minibuffer-window)) (minibuffer-contents))",
    .key "Escape", .wait 300, .key "Escape", .wait 300,
    -- REPL through Doom's own key.
    .type " ", .wait 300, .type "o", .wait 300, .type "r", .wait 900, .typeSlow "Demo.size Demo.Tree.leaf", .key "Return", .wait 2000, .shot "d7-repl",
    .observe "(with-current-buffer (seq-find (lambda (b) (string-prefix-p \"*slender-repl\" (buffer-name b))) (buffer-list)) (buffer-substring-no-properties (point-min) (point-max)))",
    .key "Escape", .wait 300, ctrl "w", .type "c", .wait 600,
    .type "7G", .wait 300, .type "K", .wait 1500, .shot "d81-docs",
    .observe "(buffer-name (window-buffer (selected-window)))",
    -- gr evaluates what a motion covers.
    .type "7G", .wait 300, .type "grr", .wait 1200, .shot "d8-gr",
    .type " ", .wait 300, .type "m", .wait 300, .type "c", .wait 300, .type "a", .wait 2500, .shot "d9-audit",
    .observe "(with-current-buffer \"*slender-audit*\" header-line-format)",
    .type "q", .wait 500,
    -- A snippet by its key, the way it is typed.
    .observe "(executable-find \"lean\")",
    .type "G", .wait 300, .type "o", .wait 300, .typeSlow "thm", .wait 300, .key "Tab", .wait 900, .shot "d10-snippet",
    .observe (buf ++ "(buffer-substring-no-properties (pos-bol) (pos-eol)))"), .key "Escape", .wait 400,
    -- The inbox report: both errors must show wherever the cursor is on the line, and RET fixes.
    .type "11G", .wait 300, .type "0f(", .wait 200, .type "l", .wait 1500, .shot "d105-occurrences",
    .observe (buf ++ "(list (thing-at-point 'symbol t) (length slender--highlights)))"),
    .type "ggdGi", .wait 400, .typeSlow "def foo (a : Nat) : String = \"42", .key "Escape", .wait 200,
    .type "0ft", .wait 3000, .shot "d11-point-anywhere",
    .observe (buf ++ "(list (mapcar #'flycheck-error-message (flycheck-overlay-errors-at (point))) (mapcar (lambda (d) (truncate-string-to-width (plist-get d :message) 60)) slender-diag--items)))"),
    .key "Return", .wait 3500, .shot "d12-fixed",
    .observe (buf ++ "(list (buffer-substring-no-properties (point-min) (point-max)) (current-message) (mapcar (lambda (d) (truncate-string-to-width (plist-get d :message) 50)) slender-diag--items)))")]
  let s ← startSession "test/doom-module-init.el" "test/craft.lean"
    env (bare := false) (extra := [s!"--init-directory={emacsDir}"]) (prefixCmd := (← desktopEnv (withLean := true)))
  try
    for st in steps do s.play r st
    let sock := (s.runtime / "emacs" / "drive").toString
    let (_, out) ← (s.tool sh!"emacsclient -s {sock} --eval slender-rpc-errors").capture
    if out.trimAscii.toString != "nil" then r.fail s!"handler errors: {out}"
  finally
    s.child.kill

/-- The commands of the localleader and the motions the module binds, by the keys a Doom user
presses, with what each must show. The scenarios check the same commands by their Emacs keys. -/
def doomCommands (r : Report) : IO Unit := do
  let some (env, emacsDir) ← doomEnv
    | r.fail "no Doom to test: run `lake exe tasks doom-setup`"
  let text (b : String) := s!"(with-current-buffer \"{b}\" (buffer-substring-no-properties (point-min) (point-max)))"
  let edit (file : String) : List Step :=
    [.key "Escape", .wait 300, .type s!":e {file}", .wait 300, .key "Return", .wait 6000]
  -- The leader, then the keys below it, one at a time as they are typed.
  let leader (keys : String) : List Step :=
    [.key "Escape", .wait 300] ++ (" m" ++ keys).toList.flatMap fun c => [.type c.toString, .wait 250]
  let answer (s : String) : List Step := [.wait 900, .type s, .wait 600, .key "Return"]
  let steps : List Step := [
    .wait 16000,
    .expect "(with-current-buffer \"craft.lean\" (list slender--attached (slender-server-p)))" ["(t t)"]]
    -- First, as `compile` in Doom saves every changed file.
    ++ edit "run.lean" ++ leader "x" ++ [.wait 1000, .shot "dc0-run-prompt", .key "Return", .wait 9000, .shot "dc11-run",
    .expect "(with-current-buffer (seq-find (lambda (b) (string-match-p \"compilation\\\\*\" (buffer-name b))) (buffer-list)) (buffer-substring-no-properties (point-min) (point-max)))"
      ["ran from the file"]]
    ++ edit "craft.lean" ++ [.type "19G", .wait 300, .type "$", .type "b"] ++ leader "K" ++ [.wait 2500, .shot "dc1-describe",
    .expect (text "*slender-describe*") ["Demo.size_pos  theorem  in this file"], .type "q", .wait 500,
    .type "19G", .wait 300, .type "$", .type "b"] ++ leader "y" ++ [.wait 1500,
    .expect "(current-message)" ["Demo.size_pos, written size_pos: namespace Demo"]]
    ++ leader "P" ++ [.wait 1500, .shot "dc2-peek",
    .expect "(with-current-buffer \"craft.lean\" (substring-no-properties (or (overlay-get slender--peek-overlay 'display) \"\")))"
      ["theorem size_pos (t : Tree) : size t > 0 := by"],
    .key "Escape", .wait 200, .type "16G", .wait 200, .type "^", .wait 200, .chord ["alt"] "Up", .wait 1800,
    .expect (text "craft.lean") ["by\\n  skip\\n  have h : 1 = 1 := rfl\\n  simp"],
    .type "9G", .wait 200, .type "$", .type "b", .type "b", .type "b", .wait 200] ++ leader "^" ++ [.wait 1800,
    .expect (text "craft.lean") ["| .node l r => l + size r"],
    .type "G", .type "o", .wait 300] ++ leader "&" ++ answer "namespace" ++ [.wait 1000, .typeSlow "Foo", .wait 500,
    .shot "dc3-snippet", .expect (text "craft.lean") ["namespace Foo\\n\\n\\n\\nend Foo"]]
    ++ edit "holes.lean" ++ [.type "gg", .wait 200, .type "]o", .wait 1500,
    .expect "(current-message)" ["Hole 1 of 3", "⊢ p"]] ++ leader "pi" ++ answer "exact hp" ++ [.wait 3000,
    .expect (text "holes.lean") ["  · exact hp\\n  · sorry"]]
    ++ leader "ph" ++ [.wait 2500, .shot "dc4-holes",
    .expect (text "*slender-holes: holes.lean*") ["2 hole(s) in holes.lean", "⊢ q"], .type "q", .wait 500]
    ++ edit "clause.lean" ++ [.type "4G"] ++ leader "pc" ++ [.wait 3000,
    .expect (text "clause.lean") ["List Bool → Color\\n  | c, n, xs => sorry\\n"]]
    ++ edit "normal.lean" ++ [.type "4G", .type "^"] ++ leader "pn" ++ answer "xs ++ []" ++ [.wait 3000, .shot "dc5-normal",
    .expect (text "*slender-normal*") ["Read in the goal at line 4", "simp\\n  xs\\n"]]
    ++ edit "inspect.lean" ++ [.type "G"] ++ leader "j" ++ answer "pair" ++ [.wait 3000, .key "Return", .wait 2000,
    .expect (text "*slender-inspect*") ["pair › fst", "Is     Shape.mk"], .type "u", .wait 2000, .shot "dc6-inspect",
    .expect (text "*slender-inspect*") ["pair\\n", "Is     Prod.mk"], .type "q", .wait 500]
    ++ edit "lint.lean" ++ leader "cL" ++ [.wait 3500, .shot "dc7-lint",
    .expect (text "*slender-lint*") ["6 finding(s) in lint.lean"], .type "q", .wait 500]
    ++ edit "guards.lean" ++ leader "cT" ++ [.wait 2500, .shot "dc8-tests",
    .expect (text "*slender-tests: guards.lean*") ["4 test(s), 2 failing"], .type "q", .wait 500]
    ++ edit "expand.lean" ++ [.type "3G", .type "$"] ++ leader "X" ++ [.wait 2000,
    .expect (text "*slender-expand*") ["2 + 2"]]
    ++ edit "imports.lean" ++ [.wait 9000] ++ leader "ci" ++ [.wait 4000, .shot "dc9-imports",
    .expect (text "*slender-imports: imports.lean*") ["4 import(s) in imports.lean"], .type "q", .wait 500]
    ++ leader "O" ++ [.wait 3000, .shot "dc10-overview",
    .expect "(with-current-buffer (window-buffer (selected-window)) (list major-mode (natnump (string-search \"imports.lean\" (buffer-string)))))" ["(slender-overview-mode t)"],
    .type "f", .wait 500, .expect "(current-message)" ["Only files with something left to do"], .type "q", .wait 500]
    ++ edit "search.lean" ++ leader "cQ" ++ answer "$a + 0" ++ [.wait 3000, .shot "dc10-search",
    .expect (text "*slender-search*") ["4 match(es) of $a + 0"], .type "q", .wait 500]
    ++ edit "search.lean" ++ leader "cq" ++ answer "$a + 0" ++ answer "$a" ++ [.wait 2500, .type "!", .wait 1500,
    .expect (text "search.lean") ["(x * y) + (y)", "s ++ \\\"x + 0\\\""]]
    -- Last, as `:e' is relative to the file shown.
    ++ leader "L" ++ [.until_ "(with-current-buffer \"01-equality.lean\" (equal slender-koans--state '(open . 2)))", .wait 500, .shot "dc12-koan",
    .type "cwrfl", .key "Escape", .until_ "(with-current-buffer \"01-equality.lean\" (equal slender-koans--state '(open . 1)))",
    .type "/sorry", .key "Return", .type "cw4", .key "Escape",
    .until_ "(with-current-buffer \"01-equality.lean\" (equal slender-koans--state '(solved)))", .wait 300, .shot "dc13-solved",
    ctrl "c", .chord ["alt"] "n", .until_ "(with-current-buffer \"02-functions.lean\" (equal slender-koans--state '(open . 2)))",
    .expect "(buffer-name (window-buffer (selected-window)))" ["02-functions.lean"]]
  let s ← startSession "test/doom-module-init.el" "test/craft.lean"
    env (bare := false) (extra := [s!"--init-directory={emacsDir}"]) (prefixCmd := (← desktopEnv (withLean := true)))
  try
    for st in steps do s.play r st
    let sock := (s.runtime / "emacs" / "drive").toString
    let (_, out) ← (s.tool sh!"emacsclient -s {sock} --eval slender-rpc-errors").capture
    if out.trimAscii.toString != "nil" then r.fail s!"handler errors: {out}"
  finally
    s.child.kill

/-- A flag combination of the module, after `doom sync`: what it must and must not do. -/
def doomFlags (r : Report) (label : String) : IO Unit := do
  let some (env, emacsDir) ← doomEnv
    | r.fail "no Doom to test: run `lake exe tasks doom-setup`"
  let s ← startSession "test/doom-module-init.el" (if label == "nofile" then "README.org" else "test/sample.lean")
    env (bare := false) (extra := [s!"--init-directory={emacsDir}"]) (prefixCmd := (← desktopEnv (withLean := true)))
  try
    for st in (if label == "nofile" then [Step.wait 12000,
        .observe "(list (featurep 'slender) (featurep 'slender-rpc) (featurep 'nael) doom-init-time)"] else []) ++ [Step.wait 14000,
        .observe "(with-current-buffer \"sample.lean\" (list major-mode (featurep 'slender) (featurep 'nael) (bound-and-true-p slender--attached) (bound-and-true-p eglot--managed-mode) (locate-library \"slender\") doom-init-time))",
        .shot s!"f-{label}",
        .observe "(with-current-buffer \"sample.lean\" (goto-char (point-max)) (evil-insert-state) (insert \"\\nthm\") (list (and (fboundp 'yas-expand) (yas-expand)) (buffer-substring-no-properties (pos-bol) (pos-eol))))"] do
      s.play r st
  finally
    s.child.kill

/-- Renders the social preview of the repository from its SVG source. -/
def social (r : Report) : IO Unit :=
  r.step "social preview" sh!"rsvg-convert --width 1280 --height 640 --output doc/img/social.png doc/social.svg"

/-- Builds the Info manual from its Org source, and fails on whatever makeinfo rejects. -/
def manual (r : Report) : IO Unit := do
  r.step "manual: export" <|
    sh!"emacs --batch --visit doc/slender.org --eval '(progn (require (quote ox-texinfo)) (org-texinfo-export-to-texinfo))'"
  r.step "manual: makeinfo" <| sh!"makeinfo --no-split --output=doc/slender.info doc/slender.texi"

/-- The scenario that shows a feature best, and the file its picture becomes. -/
def pictures : List (String × String × String) := [
  ("basic", "01-open", "semantic-tokens"), ("proof", "10-goal", "goal-panel"),
  ("nav", "62-pinned", "pinned-panels"), ("tour", "h4-tour-fix", "verified-fix"),
  ("fixpanel", "70-panel-suggestions", "suggestions"), ("query", "41-query-results", "theorem-search"),
  ("query", "42-timing", "timing"), ("complete", "f9-complete", "completion"),
  ("proof2", "91-counterexample", "counterexample"), ("proof2", "92-proof-tree", "proof-tree"),
  ("proof2", "94-mismatch-wrapped", "type-mismatch"), ("proof2", "96-trace-expanded", "trace"),
  ("eval", "97-eval", "eval"), ("echo", "echo-signature", "hover-tokens"), ("log", "88-logpoint", "logpoint"),
  ("craft", "a0-lens", "lens"), ("craft", "a5-audit", "audit"),
  ("step", "a6-steps", "next-step"), ("graph", "e4-graph", "graph"),
  ("help", "e1-doctor", "doctor"), ("help", "e2-menu", "menu"),
  ("jump", "f0-jump", "library-source"), ("trace", "f6-trace-step", "recorded-run"),
  ("spec", "g3-spec", "statement-check"), ("harden", "g4-harden", "harden"),
  ("watch", "g5-watch", "watch"), ("diff", "g6-diff", "semantic-diff"),
  ("profile", "g7-profile", "profile"), ("manual", "g9-manual-page", "manual")]

/-- Renders the pictures of the documentation in a real theme, from the scenarios themselves. -/
def shots (r : Report) : IO Unit := do
  IO.FS.createDirAll "doc/img"
  for name in (pictures.map (·.1)).eraseDups do
    let out ← IO.Process.output {
      cmd := (← IO.appPath).toString, args := #["drive", name]
      env := #[("SLENDER_SHOTS", some "1")], stdin := .null }
    -- Kept, so that a scenario that fails only here can be read afterwards.
    IO.FS.createDirAll "build/logs"
    IO.FS.writeFile s!"build/logs/shots-{name}.log" (out.stdout ++ out.stderr)
    if out.exitCode != 0 then r.fail s!"shots: {name} failed, see build/logs/shots-{name}.log"
    for (scenario, shot, target) in pictures do
      if scenario == name then
        try
          IO.FS.writeBinFile s!"doc/img/{target}.png" (← IO.FS.readBinFile s!"build/shots/{shot}.png")
        catch e => r.fail s!"shots: {shot}: {e}"

/-- Makes the tour, and sizes it in each format that could carry it. -/
def tour (r : Report) : IO Unit := do
  let dir : System.FilePath := "build/film"
  IO.FS.removeDirAll dir <|> pure ()
  IO.FS.createDirAll dir
  film.set (some (dir, #[]))
  drive r "film"
  let some (_, frames) ← film.get | return
  film.set none
  let mut list := ""
  for f in frames do
    list := list ++ s!"file '{f.path.fileName.get!}'\nduration {f.hold.toFloat / 1000}\n"
  -- The concat format ignores the duration of the last entry unless the file is named twice.
  if let some last := frames.back? then list := list ++ s!"file '{last.path.fileName.get!}'\n"
  IO.FS.writeFile (dir / "frames.txt") list
  IO.println s!"{frames.size} frames, {frames.foldl (· + ·.hold) 0 / 1000} s"
  let input := ["-y", "-loglevel", "error", "-f", "concat", "-safe", "0", "-i", (dir / "frames.txt").toString]
  -- No dithering: it is what turns sharp text into noise, and big files.
  let palette := "split[a][b];[a]palettegen=max_colors=96:stats_mode=full[p];[b][p]paletteuse=dither=none:diff_mode=rectangle"
  let raw := (dir / "raw.gif").toString
  let gif := (dir / "tour.gif").toString
  let webp := (dir / "tour.webp").toString
  let mp4 := (dir / "tour.mp4").toString
  r.step "tour: gif" (sh!"ffmpeg {input} -vf {palette} -fps_mode vfr {raw}")
  r.step "tour: optimise" (sh!"gifsicle -O3 --careful --no-comments {raw} -o {gif}")
  r.step "tour: webp" (sh!"ffmpeg {input} -c:v libwebp_anim -lossless 1 -loop 0 {webp}")
  r.step "tour: mp4" (sh!"ffmpeg {input} -c:v libx264 -crf 20 -preset veryslow -pix_fmt yuv420p -fps_mode vfr {mp4}")
  IO.FS.createDirAll "doc/img"
  IO.FS.writeBinFile "doc/img/tour.gif" (← IO.FS.readBinFile gif)
  for f in ["raw.gif", "tour.gif", "tour.webp", "tour.mp4"] do
    if ← (dir / f).pathExists then
      IO.println s!"{f}: {(← (dir / f).metadata).byteSize / 1024} KiB"

/--
Runs one item in a process of its own, with its output in `build/logs`. Many scenarios wait a
fixed time for a result, which a busy machine can miss, so a failure gets one more try. That is
reported, so that it stays visible: a retry is noise today and may be a defect tomorrow.
-/
partial def suiteItem (r : Report) (label : String) (args : List String) (seconds : Nat)
    (retry := true) : IO Unit := do
  IO.FS.createDirAll "build/logs"
  let path : System.FilePath := "build/logs" / s!"{label}.log"
  let log ← IO.FS.Handle.mk path .write
  let child ← IO.Process.spawn {
    cmd := (← IO.appPath).toString, args := args.toArray, setsid := true,
    stdout := .piped, stderr := .piped }
  let pump (h : IO.FS.Handle) : IO Unit := do
    repeat
      let line ← h.getLine
      if line.isEmpty then break
      log.putStr line
      log.flush
  discard <| IO.asTask (pump child.stdout)
  discard <| IO.asTask (pump child.stderr)
  let start ← IO.monoMsNow
  let mut code : Option UInt32 := none
  while code.isNone && (← IO.monoMsNow) - start < seconds * 1000 do
    code ← child.tryWait
    if code.isNone then IO.sleep 200
  let took := ((← IO.monoMsNow) - start) / 1000
  match code with
  | some 0 => IO.println s!"✓ {label} ({took}s)"
  | some c =>
    if retry then
      IO.FS.writeBinFile (path.withExtension "first.log") (← IO.FS.readBinFile path)
      IO.println s!"↻ {label}: exit {c}, trying again"
      suiteItem r label args seconds (retry := false)
    else
      r.fail s!"{label}: exit {c} ({took}s), see {path}"
  | none =>
    child.kill
    IO.sleep 500
    let lines := (← IO.FS.readFile path).splitOn "\n" |>.filter (·.startsWith "step: ")
    let last := lines.getLast?.getD "step: none"
    r.fail s!"{label}: no end after {seconds}s, last {last}"

/-- Everything that drives a real frame, each item alone, and all of it reported in one run. -/
def suite (r : Report) : IO Unit := do
  for (name, _) in scenarios do
    suiteItem r name ["drive", name] 130
  for t in ["multi", "overview", "visible", "mcp", "check"] do
    suiteItem r t [t] 200
  if (← doomEnv).isSome then
    suiteItem r "doom" ["doom"] 280
    suiteItem r "doom-commands" ["doom-commands"] 400
  else
    IO.println "skipped doom: run `lake exe tasks doom-setup` first"

def allChecks : IO UInt32 := do
  let r ← Report.new
  lint r
  lintProject r
  ert r
  leanTests r
  koans r
  standalone r
  commandLine r
  ledger r
  manual r
  -- The oldest Emacs supported, which the `ci` shell names.
  match ← IO.getEnv "SLENDER_OLDEST_EMACS" with
  | some emacs =>
    r.step "oldest Emacs" <| sh!"{emacs} --version"
    lint r emacs
    ert r emacs
    standalone r emacs
  | none => IO.println "skipped the oldest Emacs: only in `nix develop .#ci`"
  r.finish

def root : Command where
  name := "tasks"
  help := "slender project tasks"
  subcommands := [
    { name := "check", help := "byte-compile, ERT, Lean tests and the ledger", run := fun _ => allChecks },
    { name := "archive", help := "pack the server for a release, in the `release` shell after `lake build slender`",
      flags := [{ long := "tag", value := some "tag", help := "the release this is for, held to the version in the sources" }],
      run := fun p => do
        let r ← Report.new
        archive r ((p.flag? "tag").filter (!·.isEmpty))
        r.finish },
    { name := "archive-check", help := "use the archive as a new user would",
      args := [{ name := "source", help := "its directory, or `released` for the one on GitHub", required := false }],
      run := fun p => do
        let r ← Report.new
        archiveCheck r ((p.arg? "source").getD "dist")
        r.finish },
    { name := "suite", help := "run every scenario and task, with logs in build/logs",
      run := fun _ => do let r ← Report.new; suite r; r.finish },
    { name := "shots", help := "render the pictures of the documentation",
      run := fun _ => do let r ← Report.new; shots r; r.finish },
    { name := "tour", help := "make the tour film, one frame per action",
      run := fun _ => do let r ← Report.new; tour r; r.finish },
    { name := "manual", help := "build the Info manual",
      run := fun _ => do let r ← Report.new; manual r; r.finish },
    { name := "ledger", help := "hold the matrix, its ledger and the suite to each other",
      run := fun _ => do let r ← Report.new; ledger r; r.finish },
    { name := "bench", help := "compare clients in a real headless frame",
      flags := [{ long := "settle-ms", value := some "ms", help := "time given to checking" },
                { long := "source", value := some "path", help := "file below src/ of the Lean sources" },
                { long := "file", value := some "path", help := "absolute path of a file measured in place, inside its project" }],
      variadic := true,
      run := fun p => do
        let r ← Report.new
        let settle := ((p.flag? "settle-ms").bind String.toNat?).getD 30000
        let clients := if p.rest.isEmpty then
          ["slender", "slender-stock", "eglot", "lean4-mode"] else p.rest
        bench r clients settle ((p.flag? "source").getD "Lean/Meta/SynthInstance.lean") (p.flag? "file")
        r.finish },
    { name := "gen", help := "regenerate lisp/slender-keywords.el", run := fun _ => genKeywords },
    { name := "social", help := "render doc/img/social.png from doc/social.svg",
      run := fun _ => do let r ← Report.new; social r; r.finish },
    { name := "doom-setup", help := "build the Doom the doom tasks run in, pinned by the flake",
      run := fun _ => do let r ← Report.new; doomSetup r; r.finish },
    { name := "doom", help := "drive the Doom module in the Doom of doom-setup",
      run := fun _ => do let r ← Report.new; doomModule r; r.finish },
    { name := "doom-commands", help := "drive the module's commands by their Doom keys",
      run := fun _ => do let r ← Report.new; doomCommands r; r.finish },
    { name := "doom-flags", help := "observe one flag combination of the Doom module",
      args := [{ name := "label" }],
      run := fun p => do let r ← Report.new; doomFlags r ((p.arg? "label").getD "x"); r.finish },
    { name := "mcp", help := "talk to the MCP server as an agent would",
      run := fun _ => do let r ← Report.new; mcpCheck r; r.finish },
    { name := "mcp-agent", help := "a live Claude Code session using only the MCP server's tools",
      run := fun _ => do let r ← Report.new; mcpAgent r; r.finish },
    { name := "overview", help := "drive the overview of a small Lake project",
      run := fun _ => do let r ← Report.new; overviewFile r; r.finish },
    { name := "multi", help := "check cross-file rechecking in a Lake project",
      run := fun _ => do let r ← Report.new; multiFile r; r.finish },
    { name := "visible", help := "check visibility-driven checking on a long file",
      run := fun _ => do let r ← Report.new; visibleCheck r; r.finish },
    { name := "lint", help := "byte-compile with warnings as errors",
      run := fun _ => do let r ← Report.new; lint r; r.finish },
    { name := "drive", help := "run a scenario in a real headless frame",
      args := [{ name := "scenario" }],
      run := fun p => do
        let r ← Report.new
        drive r ((p.arg? "scenario").getD "")
        r.finish }]

def main (args : List String) : IO UInt32 := root.main args
