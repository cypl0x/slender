import Lean

/-- A point. -/
structure Point where
  x : Nat
  y : Nat
  deriving Repr

inductive Color where
  | red | green

def Point.add (p q : Point) : Point :=
  { x := p.x + q.x, y := p.y + q.y }

theorem add_zero' (n : Nat) : n + 0 = n := by
  simp

def double {α : Type} [Add α] (a : α) : α := a + a

example : (Point.add ⟨1, 2⟩ ⟨3, 4⟩).x = 4 := rfl

theorem broken : 1 = 2 := by
  sorry
