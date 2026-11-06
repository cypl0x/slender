theorem vacuous (n : Nat) (h : n < 0) : n = 5 := by omega

theorem unusedHyp (a b : Nat) (h : a = b) : a + 0 = a := by simp

theorem needless (a : Nat) (h : a > 0) : a + 1 > 0 := by omega

theorem weak (a : Nat) : a ≤ a + 1 := by omega

theorem oneSide (a : Nat) : a = a ∨ a = 0 := by simp

theorem echo (p q : Prop) (h : p) (_k : q) : p := h

theorem known (a b : Nat) : a + b = b + a := by omega

theorem honest (a b : Nat) (h : a ≤ b) (k : b ≤ a) : a = b := by omega

theorem unfinished (a : Nat) : a = a + 1 := by sorry
