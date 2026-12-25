/-!
# And, or

A proof of `p ∧ q` is a pair: `⟨hp, hq⟩` makes one, and `h.1` and `h.2` are its halves. Type `\<` and
`\>` for the brackets.

A proof of `p ∨ q` is one of two: `Or.inl hp` or `Or.inr hq`. To use one, answer both cases.
-/

theorem and_swap' (p q : Prop) (h : p ∧ q) : q ∧ p := /-(-/⟨h.2, h.1⟩/-)-/

theorem or_swap' (p q : Prop) (h : p ∨ q) : q ∨ p := by
  cases h with
  | inl hp => /-(-/exact Or.inr hp/-)-/
  | inr hq => /-(-/exact Or.inl hq/-)-/

/-? `h.2` proves `q`, and that is the first half of what is wanted. -/
/-? In the case `inl` you have `hp : p`, and `p` is on the right of `q ∨ p`. -/
