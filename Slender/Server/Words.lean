-- Copyright (C) 2026 Wolfhard Prell
-- SPDX-License-Identifier: MIT
/-
The words of a piece of text, for tokens outside a buffer: hovers, signatures, docstrings.

Written as structural recursion over the characters, with no indexing, so it needs no bounds
checks. What the painting relies on is proved below: no word is empty, every word lies inside
the text, and the words come in order without overlapping, as LSP asks of semantic tokens.
-/

namespace Slender.Server.Words

/-- Characters that stand alone and never start a word. -/
def brackets : List Char :=
  ['(', ')', '[', ']', '{', '}', '⟨', '⟩', ',', ';', '`']

/-- Characters that end a run of symbols. -/
def stops (c : Char) : Bool :=
  c.isWhitespace || Lean.isIdFirst c || c.isDigit || c == '"' || brackets.contains c

/-- The rest of an identifier, `.` included where another identifier follows. -/
def identTail : List Char → List Char × List Char
  | [] => ([], [])
  | c :: rest =>
    let more := match rest with
      | d :: _ => Lean.isIdFirst d
      | [] => false
    if Lean.isIdRest c || (c == '.' && more) then
      let p := identTail rest
      (c :: p.1, p.2)
    else ([], c :: rest)

/-- The rest of a number: letters, digits and dots, as in `0x1F` or `1.5`. -/
def numTail : List Char → List Char × List Char
  | [] => ([], [])
  | c :: rest =>
    if c.isAlphanum || c == '.' then
      let p := numTail rest
      (c :: p.1, p.2)
    else ([], c :: rest)

/-- The rest of a string literal after its opening quote, the closing quote included. A
backslash takes the character after it along. -/
def strTail : List Char → List Char × List Char
  | [] => ([], [])
  | '"' :: rest => (['"'], rest)
  | '\\' :: d :: rest =>
    let p := strTail rest
    ('\\' :: d :: p.1, p.2)
  | c :: rest =>
    let p := strTail rest
    (c :: p.1, p.2)

/-- The rest of a run of symbols, such as `→` or `<;>`. -/
def symTail : List Char → List Char × List Char
  | [] => ([], [])
  | c :: rest =>
    if stops c then ([], c :: rest)
    else
      let p := symTail rest
      (c :: p.1, p.2)

theorem identTail_append (l : List Char) : (identTail l).1 ++ (identTail l).2 = l := by
  fun_induction identTail l <;> simp_all (config := { zetaDelta := true })

theorem numTail_append (l : List Char) : (numTail l).1 ++ (numTail l).2 = l := by
  fun_induction numTail l <;> simp_all (config := { zetaDelta := true })

theorem strTail_append (l : List Char) : (strTail l).1 ++ (strTail l).2 = l := by
  fun_induction strTail l <;> simp_all (config := { zetaDelta := true })

theorem symTail_append (l : List Char) : (symTail l).1 ++ (symTail l).2 = l := by
  fun_induction symTail l <;> simp_all (config := { zetaDelta := true })

/-- The length of a split adds up, whatever the split. -/
theorem length_split {l : List Char} {p : List Char × List Char} (h : p.1 ++ p.2 = l) :
    p.1.length + p.2.length = l.length := by
  rw [← h, List.length_append]

/-- Characters skipped between words. None of them starts a word. -/
def skip (c : Char) : Bool := c.isWhitespace || brackets.contains c

/-- The rest of the word that `c` starts, and what follows it. -/
def tail (c : Char) (rest : List Char) : List Char × List Char :=
  if Lean.isIdFirst c then identTail rest
  else if c.isDigit then numTail rest
  else if c == '"' then strTail rest
  else symTail rest

theorem tail_length (c : Char) (rest : List Char) :
    (tail c rest).1.length + (tail c rest).2.length = rest.length := by
  apply length_split
  unfold tail
  repeat' split
  all_goals first
    | exact identTail_append rest | exact numTail_append rest
    | exact strTail_append rest | exact symTail_append rest

/-- Words of `cs`, a text that starts at character `pos`, each with where it starts. -/
def scan (cs : List Char) (pos : Nat) : List (Nat × List Char) :=
  match cs with
  | [] => []
  | c :: rest =>
    if skip c then scan rest (pos + 1)
    else
      have := tail_length c rest
      (pos, c :: (tail c rest).1) :: scan (tail c rest).2 (pos + 1 + (tail c rest).1.length)
termination_by cs.length
decreasing_by all_goals (simp <;> omega)

/-- Every word lies inside the text. -/
theorem scan_bounds (cs : List Char) (pos : Nat) :
    ∀ w ∈ scan cs pos, pos ≤ w.1 ∧ w.1 + w.2.length ≤ pos + cs.length := by
  fun_induction scan cs pos with
  | case1 => simp
  | case2 pos c rest _ ih =>
    intro w hw
    have := ih w hw
    simp; omega
  | case3 pos c rest _ _ ih =>
    have := tail_length c rest
    intro w hw
    simp only [List.mem_cons] at hw
    rcases hw with rfl | hw
    · simp; omega
    · have := ih w hw
      simp; omega

/-- No word is empty. -/
theorem scan_nonempty (cs : List Char) (pos : Nat) : ∀ w ∈ scan cs pos, w.2 ≠ [] := by
  fun_induction scan cs pos with
  | case1 => simp
  | case2 _ _ _ _ ih => exact ih
  | case3 _ _ _ _ _ ih =>
    intro w hw
    simp only [List.mem_cons] at hw
    rcases hw with rfl | hw
    · simp
    · exact ih w hw

/-- The words come in order and do not overlap. -/
theorem scan_ordered (cs : List Char) (pos : Nat) :
    (scan cs pos).Pairwise (fun a b => a.1 + a.2.length ≤ b.1) := by
  fun_induction scan cs pos with
  | case1 => simp
  | case2 => assumption
  | case3 pos c rest _ _ ih =>
    have := tail_length c rest
    refine List.Pairwise.cons ?_ ih
    intro w hw
    have := (scan_bounds _ _ w hw).1
    simp; omega

/-- The words of `s`, with the character each starts at. -/
def words (s : String) : Array (Nat × String) :=
  (scan s.toList 0).toArray.map fun (i, w) => (i, String.ofList w)

end Slender.Server.Words
