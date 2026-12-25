/-!
# Equal things can be exchanged

`rw [h]`, with `h : a = b`, turns every `a` in the goal into `b`, and `rw [← h]` goes the other way
(`\l` types the arrow). `rw` tries `rfl` at the end by itself.

`C-c C-v` shows beside each tactic what it leaves.
-/

theorem replace_it (a b : Nat) (h : a = b) : a + 1 = b + 1 := by
  rw [/-(-/h/-)-/]

theorem turn_round (a b c : Nat) (h : b = a) (g : b = c) : a = c := by
  rw [/-(-/← h, g/-)-/]

theorem swap_sum (a b c : Nat) : a + b + c = b + a + c := by
  rw [/-(-/Nat.add_comm a b/-)-/]

/-? `h` says `a = b`, and the goal has an `a` to replace. -/
/-? The goal is `a = c`, but `h` is about `b = a`: use it from right to left. -/
/-? `Nat.add_comm a b` says `a + b = b + a`. `C-c C-q` searches for such theorems. -/
