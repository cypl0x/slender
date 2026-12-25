/-!
# A function is what it returns

`def` names a function, with its arguments before the colon and the type of the result after it.
A function is applied by writing the argument behind it: `double 4`.

`C-c C-e` evaluates an expression where you are. Try `double 4`.
-/

def double (n : Nat) : Nat := /-(-/n + n/-)-/

example : double 4 = 8 := rfl
example : double 0 = 0 := rfl

def twice (f : Nat → Nat) (n : Nat) : Nat := /-(-/f (f n)/-)-/

example : twice double 3 = 12 := rfl

/-? `double n` is `n` added to itself. -/
/-? `twice` applies `f` to the result of applying `f`. Parentheses group: `f (f n)`. -/
