def double (n : Nat) : Nat := n + n

theorem t (xs : List Nat) (h : xs = [1, 2]) : (xs ++ []).length = double 1 := by
  subst h
  rfl
