/-- Whether `a` and `b` are equal under `Nat.add`, by **deciding** it with `decide`. -/
def same {α : Type} [DecidableEq α] (a b : α) : Bool := decide (a = b)

theorem same_comm (n m : Nat) (xs : List Nat) (h : n = m) : same n m = same (m + 1) xs.length := by
  sorry

#check same
