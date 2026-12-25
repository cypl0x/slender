/-!
# One answer for each case

A `Bool` is `true` or `false`, and `match` answers each case. Lean insists that none is left out.
-/

def not' (b : Bool) : Bool :=
  match b with
  | true => /-(-/false/-)-/
  | false => /-(-/true/-)-/

/-- In a proof, `cases` does what `match` does in a function: one goal for each case. -/
theorem not_not' (b : Bool) : not' (not' b) = b := by
  cases b
  · rfl
  · /-(-/rfl/-)-/

/-? The opposite of `true` is `false`. -/
/-? `C-c C-i` shows the goal. In each case `b` is known, so both sides compute to the same. -/
