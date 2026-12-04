import Slender.Sh
import Lean.Data.Json
import Lean.Elab.Tactic.Omega
import Lean.Data.PersistentHashMap

open Slender.Sh Slender.Sh.Template in
def greeting := sh!"echo hi"

open Lean in
def answer : Json := Json.mkObj [("answer", 42)]

theorem small (n : Nat) (h : n < 3) : n < 5 := by omega
