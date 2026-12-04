theorem a (x : Nat) : x + 0 = x := by simp

def f (x y : Nat) : Nat := (x * y + 0) + (y + 0)

-- x + 0 in a comment is no sum
def g (s : String) : String := s ++ "x + 0"

def h (x : Nat) : Nat :=
  x * 2 +
    0
