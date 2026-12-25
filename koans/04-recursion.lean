/-!
# Smaller each time

A list is empty, `[]`, or a head in front of a tail, `x :: xs`. A function on lists answers the
empty one and uses itself for the tail. The tail is shorter, so it comes to an end, and Lean checks
that it does.
-/

def total : List Nat → Nat
  | [] => /-(-/0/-)-/
  | x :: xs => /-(-/x + total xs/-)-/

example : total [1, 2, 3] = 6 := rfl
example : total [] = 0 := rfl

/-? Adding nothing at all gives `0`. -/
/-? The total of `x :: xs` is `x` and the total of the rest: `total xs`. -/
