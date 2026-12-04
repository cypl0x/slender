structure Point where
  x : Nat
  y : Nat

structure Shape where
  name : String
  corners : List Point
  closed : Bool

inductive Tree where
  | leaf
  | node (left : Tree) (value : Nat) (right : Tree)

def square : Shape :=
  { name := "square", corners := [⟨0, 0⟩, ⟨2, 0⟩, ⟨2, 1 + 1⟩, ⟨0, 2⟩], closed := true }

def grow : Nat → Tree
  | 0 => .leaf
  | n + 1 => .node (grow n) n .leaf

def pair := (square, grow 2)
