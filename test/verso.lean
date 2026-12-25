set_option doc.verso true
set_option doc.verso.suggestions false

/-!
# Points of a plane

A module documented in _Verso_, with *strong* words, a [link](https://lean-lang.org) and
code that Lean checks. Below:

* {lit}`Pt` is the type
* a list has more than one item
-/

/-- A point, given by two natural numbers. -/
structure Pt where
  /-- How far to the right. -/
  x : Nat
  /-- How far up; see {name}`Nat.succ`. -/
  y : Nat

/--
Mirrors {name}`p` at the diagonal. A 2 \* 3 is no emphasis.

```lean
example : Nat := 1 + 1
```
-/
def Pt.flip (p : Pt) : Pt := ⟨p.y, p.x⟩

/-!
## A second part

The text goes on after the declarations.
-/

/-- Twice {name}`Pt.flip` is nothing. {lean}`Pt.flip ⟨1, 2⟩` evaluates. -/
theorem Pt.flip_twice (p : Pt) : p.flip.flip = p := rfl
