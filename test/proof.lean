theorem conj (p q : Prop) (hp : p) (hq : q) : p ∧ q := by
  constructor
  · exact hp
  · exact hq

theorem addz (n m : Nat) (h : n = m) : n + 0 = m := by
  simp
  exact h

theorem falsy (n : Nat) : n + 1 = n := by
  sorry

example : Nat := "x"

set_option trace.Meta.synthInstance true in
example : Inhabited Nat := inferInstance

def useInlay (x : Nat) :=
  let y := x + 1
  y * 2

set_option autoImplicit true in
def idf (x : α) : α := x

example : 2 + 2 = 4 := by exact?
