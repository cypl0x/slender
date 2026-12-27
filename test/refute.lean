/-! Statements that are false, and some that are not, all without a proof. -/

theorem minus (a b : Nat) : a - b + b = a := by
  sorry

theorem swapped.{u} {α : Type u} [DecidableEq α] (xs ys : List α) :
    xs ++ ys = ys ++ xs := by simp

inductive Tree | leaf | node (l r : Tree)

def Tree.size : Tree → Nat
  | .leaf => 0
  | .node l r => l.size + r.size + 1

theorem size_pos (t : Tree) : t.size > 0 := by
  cases t <;> simp [Tree.size]

theorem true_one (a b : Nat) : a + b = b + a := by sorry

theorem beyond : ∃ n : Nat, n * n = 2 := by sorry

theorem proved (a : Nat) (h : a < 0) : a = 7 := by omega
