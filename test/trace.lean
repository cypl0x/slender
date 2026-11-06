def step (acc i : Nat) : IO Nat := do
  let next := acc + i
  return next

def total (n : Nat) : IO Nat := do
  let mut acc := 0
  for i in [0:n] do
    acc ← step acc i
  return acc

def pureSum (n : Nat) : Nat := Id.run do
  let mut s := 0
  for i in [0:n] do
    s := s + i
  return s

def fails : IO Nat := do
  let x := 1
  throw (IO.userError s!"boom {x}")

def spin : IO Nat := do
  let mut k := 0
  repeat
    k := k + 1
  return k
