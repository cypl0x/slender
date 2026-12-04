macro "twice " t:term : term => `($t + $t)

def four : Nat := twice 2

example : four = 4 := by decide
