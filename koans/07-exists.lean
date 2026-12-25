/-!
# Here is one

`∃ n, …` is proved by showing one: `⟨the number, the proof that it does⟩`. From such a proof,
`obtain ⟨n, hn⟩ := h` gets both back.
-/

theorem bigger_than_ten : ∃ n : Nat, n > 10 := ⟨/-(-/11/-)-/, by decide⟩

theorem even_double (n : Nat) (h : ∃ k, n = k + k) : ∃ k, n + n = k + k := by
  obtain ⟨k, hk⟩ := h
  exact ⟨/-(-/n/-)-/, rfl⟩

/-? Any number above ten will do. `decide` checks it. -/
/-? `rfl` has to prove `n + n = k + k` for the `k` you give. -/
