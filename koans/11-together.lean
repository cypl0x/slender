/-!
# A program and its proof

Here is a function, and what makes it right: turning a list round keeps its length. The proof
follows the function: one case for the empty list and one for the tail.
-/

def reverse' : List Nat → List Nat
  | [] => []
  | x :: xs => reverse' xs ++ [x]

theorem length_reverse' (xs : List Nat) : (reverse' xs).length = xs.length := by
  induction xs with
  | nil => /-(-/rfl/-)-/
  | cons x xs ih => /-(-/simp [reverse', ih]/-)-/

/-? `reverse' []` computes to `[]`. -/
/-? `simp [f, h]` may also unfold `f` and use `h`. What is needed here is `reverse'` and `ih`. -/
