def twice (n : Nat) : Nat := n + n

@[simp] theorem twice_zero : twice 0 = 0 := rfl

theorem usesSimp (xs : List Nat) (n : Nat) :
    (xs ++ []).length + twice 0 + (n + 0) = xs.length + n := by
  simp

theorem atHypothesis (n : Nat) (h : n + 0 = 3) : n = 3 := by
  simp at h
  exact h

theorem already (n : Nat) : n + 0 = n := by
  simp only [Nat.add_zero]

theorem withArith (a b : Nat) (h : a ≤ b) : a < b + 1 := by
  grind
