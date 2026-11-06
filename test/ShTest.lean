-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
import Slender.Sh
open Slender.Sh Slender.Sh.Template

def file := "a name; rm -rf /"
def many := ["x y", "z"]
def none' : Option String := none

-- A hostile value stays one argument and nothing runs.
/-- info: [a name; rm -rf /] -/
#guard_msgs in
#eval do IO.println (← (sh!"printf '[%s]' {file}").text)

-- Lists splat, options vanish, inner values splice.
/-- info: [x y][z][prea name; rm -rf /.txt] -/
#guard_msgs in
#eval do IO.println (← (sh!"printf '[%s]' {many} {none'} pre{file}.txt").text)

/--
info: a
b
-/
#guard_msgs in
#eval do IO.println (← (sh!"printf 'b\na\n' | sort").text)

/-- info: yes -/
#guard_msgs in
#eval do IO.println (← (sh!"true && echo yes").text)

-- `&&` stops at the first failure, and the code survives.
/-- info: 1 -/
#guard_msgs in
#eval do IO.println (← (sh!"false && echo no").capture).1

-- A quoted operator is text.
/-- info: a | b | c > x.txt -/
#guard_msgs in
#eval IO.println (sh!"a '|' b | c > x.txt").show

-- Template mistakes are compile errors.
/-- error: sh!: empty command -/
#guard_msgs in
example := sh!"a | "

/-- error: sh!: unterminated quote -/
#guard_msgs in
example := sh!"a 'b"
