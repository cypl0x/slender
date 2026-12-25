/-!
# Both sides are the same

`rfl` proves that a thing equals itself. Lean computes both sides first, so `2 + 2` and `4` are
the same thing to it.

Replace each `sorry`. The mark in the fringe tells when Lean agrees.
-/

theorem two_and_two : 2 + 2 = 4 := /-(-/rfl/-)-/

theorem hello : "lean".length = /-(-/4/-)-/ := rfl

/-? `rfl` is short for "reflexivity". It is a complete proof by itself. -/
/-? The second one asks for a number: how many letters has "lean"? -/
