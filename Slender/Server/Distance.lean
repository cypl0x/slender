-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
Levenshtein distance, for names close to an unknown identifier.

The rows of the usual table are lists computed alongside the row before, so nothing is indexed and
nothing needs a bounds check. What the result needs is proved: every row has one entry more than
the second word has characters, so the last entry, the distance, always exists.
-/

namespace Slender.Server.Distance

/-- The row of the table for character `x`, from the row `prev` above it. `left` is the entry
left of the next one, `diag` the one above `left`. -/
def nextRow (x : Char) : List Char → List Nat → Nat → Nat → List Nat
  | y :: ys, up :: ups, left, diag =>
    let v := min (min (up + 1) (left + 1)) (diag + if x == y then 0 else 1)
    v :: nextRow x ys ups v up
  | _, _, _, _ => []

theorem nextRow_length (x : Char) (ys : List Char) (ups : List Nat) (left diag : Nat)
    (h : ups.length = ys.length) : (nextRow x ys ups left diag).length = ys.length := by
  induction ys generalizing ups left diag with
  | nil => cases ups <;> simp [nextRow]
  | cons y ys ih =>
    cases ups with
    | nil => simp at h
    | cons up ups => simp at h; simp [nextRow, ih ups _ _ h]

/-- The full row for character `x` at row number `i`, from the row above it. -/
def row (x : Char) (ys : List Char) (i : Nat) (prev : List Nat) : List Nat :=
  match prev with
  | diag :: ups => (i + 1) :: nextRow x ys ups (i + 1) diag
  | [] => [i + 1]

theorem row_length (x : Char) (ys : List Char) (i : Nat) (prev : List Nat)
    (h : prev.length = ys.length + 1) : (row x ys i prev).length = ys.length + 1 := by
  cases prev with
  | nil => simp at h
  | cons diag ups => simp at h; simp [row, nextRow_length x ys ups _ _ h]

/-- The last row of the table for `xs` against `ys`, starting from row `prev` numbered `i`. -/
def lastRow (ys : List Char) : List Char → Nat → List Nat → List Nat
  | [], _, prev => prev
  | x :: xs, i, prev => lastRow ys xs (i + 1) (row x ys i prev)

theorem lastRow_length (ys xs : List Char) (i : Nat) (prev : List Nat)
    (h : prev.length = ys.length + 1) : (lastRow ys xs i prev).length = ys.length + 1 := by
  induction xs generalizing i prev with
  | nil => simpa [lastRow]
  | cons x xs ih => exact ih _ _ (row_length x ys i prev h)

/-- Levenshtein distance between the characters of `xs` and `ys`. -/
def levenshtein (xs ys : List Char) : Nat :=
  let table := lastRow ys xs 0 (List.range (ys.length + 1))
  have : table.length = ys.length + 1 := lastRow_length _ _ _ _ (by simp)
  table[ys.length]

/-- From nothing to `ys` takes one insertion per character. -/
theorem levenshtein_nil (ys : List Char) : levenshtein [] ys = ys.length := by
  simp [levenshtein, lastRow]

/-- Levenshtein distance, cut off above `limit`: a pair of words whose lengths alone differ by
more is not compared at all. -/
def distance (a b : String) (limit : Nat) : Nat :=
  let xs := a.toList
  let ys := b.toList
  if (xs.length - ys.length) + (ys.length - xs.length) > limit then limit + 1
  else levenshtein xs ys

end Slender.Server.Distance
