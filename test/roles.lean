/-! Theorem search by what a theorem can do: each goal here is asked for its rules. -/

theorem weaker (a b : Nat) (h : a < b) : a ≤ b := by
  sorry

theorem swap (p q : Prop) (h : p ∨ q) : q ∨ p := by
  sorry
