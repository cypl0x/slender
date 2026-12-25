/-!
# Let Lean do it

- `omega` settles equations and inequalities of whole numbers, with `+` and with fixed factors.
- `simp` rewrites with everything that is known to make a goal simpler.
- `decide` computes the answer when there are finitely many cases.

A proof that Lean finds is checked like any other.
-/

theorem between (a b : Nat) (h : a < b) : 2 * a + 1 < 2 * b := by
  /-(-/omega/-)-/

theorem append_nothing (xs : List Nat) : (xs ++ []).length = xs.length := by
  /-(-/simp/-)-/

theorem every_bool : ∀ a b : Bool, (a && b) = (b && a) := by
  /-(-/decide/-)-/

/-? The three tactics above fit the three theorems in the same order. -/
