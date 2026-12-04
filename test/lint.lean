/-- Twice a number. -/
def twice (n : Nat) (spare : Nat) : Nat := n + n

def Even (n : Nat) : Prop := n % 2 = 0

def evenZero : Even 0 := rfl

theorem plain (n : Nat) (h : n > 0) (_unused : n > 1) : n = n := rfl

namespace Shop.Shop

/-- A price in cents. -/
def price (item : Nat) : Nat := item * 100

end Shop.Shop

/-- The sum of a list: recursion by clauses uses its argument. -/
def total : List Nat → Nat
  | [] => 0
  | x :: xs => x + total xs

/-- A match uses what it matches on and what its arms name. -/
def pick (b : Bool) (n m : Nat) : Nat :=
  match b with
  | true => n
  | false => m

/-- An argument used only in a later type is used. -/
def first (n : Nat) (v : Fin (n + 1)) : Nat := v.val

/-- A structure and its fields are not findings. -/
structure Box where
  /-- What is inside. -/
  content : Nat

instance : Inhabited Box := ⟨⟨0⟩⟩
