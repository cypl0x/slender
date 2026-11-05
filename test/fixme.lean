theorem a1 (n : Nat) : n + 0 = n := by
  sorry

def f : Nat := Nat.succc 1

theorem a3 (p q : Prop) (h : p) (hq : q) : p ∧ q := by
  constructor
  · exact h
