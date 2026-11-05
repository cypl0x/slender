def sumTo (n : Nat) : IO Nat := do
  let mut acc := 0
  for i in [0:n] do
    acc := acc + i
  return acc

def done' := 0
