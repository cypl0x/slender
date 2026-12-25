/-!
# From one to the next

`0 + n = n` does not hold by computation: `+` looks at its second argument, and `n` is unknown.
`induction` proves it for `0`, and then for `n + 1` from the proof for `n`, which is called `ih`.
-/

theorem zero_add' (n : Nat) : 0 + n = n := by
  induction n with
  | zero => /-(-/rfl/-)-/
  | succ n ih => /-(-/rw [← Nat.add_assoc, ih]/-)-/

/-? For `0` both sides are numbers. -/
/-? The goal is `0 + (n + 1) = n + 1`, and `ih` is about `0 + n`. Move the parentheses. -/
/-? `Nat.add_assoc` says `a + b + c = a + (b + c)`. You need it from right to left, then `ih`. -/
