-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: Apache-2.0
import Slender.Server.Tokens
open Slender.Server.Tokens

#eval (resolveOverlaps #[{start := 0, stop := 3, type := 1}, {start := 5, stop := 8, type := 2}]).map (fun t => (t.start, t.stop, t.type))
#eval (resolveOverlaps #[{start := 0, stop := 10, type := 1}, {start := 2, stop := 4, type := 2, prio := 7}]).map (fun t => (t.start, t.stop, t.type))
#eval diff #[1,2,3,4,5] #[1,2,9,4,5] |> fun e => (e.start, e.deleteCount, e.data)

-- old lines: 0:a 1:b 2:c, the token on line 1 changes.
def rel (xs : List (Nat × Nat)) : Array Nat :=
  (xs.flatMap fun (dl, ty) => [dl, 0, 1, ty, 0]).toArray
/-- info: (1, some 2, false, #[0, 0, 1, 9, 0]) -/
#guard_msgs in
#eval linesPatch (rel [(0,1),(1,2),(1,3)]) (rel [(0,1),(1,9),(1,3)]) 3 3 true |> fun p => (p.start, p.stop?, p.toEnd, p.data)
-- a partial new result: nothing after line 1 is known yet.
/-- info: (1, none, false, #[0, 0, 1, 9, 0]) -/
#guard_msgs in
#eval linesPatch (rel [(0,1),(1,2),(1,3)]) (rel [(0,1),(1,9)]) 3 3 false |> fun p => (p.start, p.stop?, p.toEnd, p.data)

-- A partial result grows and the new tail repeats the old pattern: every new token must travel.
/-- info: (2, none, false, #[0, 0, 1, 1, 0, 1, 0, 1, 1, 0]) -/
#guard_msgs in
#eval linesPatch (rel [(0,1),(1,1)]) (rel [(0,1),(1,1),(1,1),(1,1)]) 9 9 false |> fun p => (p.start, p.stop?, p.toEnd, p.data)

-- With lines inserted above, the tail is the same text and stays out of the patch.
/-- info: (1, some 4, false, #[0, 0, 1, 7, 0, 2, 0, 1, 3, 0]) -/
#guard_msgs in
#eval linesPatch (rel [(0,1),(1,2),(1,3),(1,4)]) (rel [(0,1),(1,7),(2,3),(1,4)]) 4 5 true |> fun p => (p.start, p.stop?, p.toEnd, p.data)
