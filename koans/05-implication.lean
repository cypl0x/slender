/-!
# A proof is a function

`p → q` says: given a proof of `p`, here is one of `q`. So its proof is a function. `intro h` takes
the argument and names it, and `exact h` gives it back where it fits.

`C-c C-g` proposes next steps, each one tried first.
-/

theorem same (p : Prop) : p → p := by
  intro h
  /-(-/
  exact h
  /-)-/

theorem chain (p q r : Prop) (hpq : p → q) (hqr : q → r) : p → r := by
  intro hp
  /-(-/
  exact hqr (hpq hp)
  /-)-/

/-? The goal is `p`, and `h` is a proof of `p`. -/
/-? `hpq hp` is a proof of `q`: a function applied to its argument. What takes one of `q`? -/
