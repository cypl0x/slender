theorem costly (n : Nat) (h : n = 40) : n + 0 = 40 := by
  have quick : 1 = 1 := rfl
  have slow : (List.range 60).length = 60 := by decide
  simp only [Nat.add_zero]
  omega
