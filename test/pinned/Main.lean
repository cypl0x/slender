-- SPDX-License-Identifier: MIT
/-- Opened with a Lean other than slender's, so slender builds itself for this one. -/
def greeting (name : String) : String := s!"Hello, {name}"

theorem greeting_ne_empty (name : String) : greeting name ≠ "" := by
  simp [greeting]

def main : IO Unit := IO.println (greeting "pinned")
