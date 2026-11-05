namespace Demo

inductive Tree where
  | leaf
  | node (l r : Tree)

def size : Tree → Nat
  | .leaf => 1
  | .node l r => size l + size r

theorem size_pos (t : Tree) : size t > 0 := by
  sorry

theorem chatty (n : Nat) : n + 0 = n := by
  have h : 1 = 1 := rfl
  skip
  simp

theorem usesSorry (t : Tree) : size t ≥ 1 := size_pos t

axiom magic : 1 = 1

theorem useMagic : 1 = 1 := magic

theorem typo (a b : Nat) : a + b = b + a := add_comm a b

end Demo

/-- The usual `x` -/
example (b : Bool) : (b && true) = b := by
  sorry
