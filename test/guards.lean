def greet (n : String) : String := s!"Hello, {n}!"

/-- info: "Hello, Lean!" -/
#guard_msgs in
#eval greet "Lean"

/-- info: "Hi, Emacs!" -/
#guard_msgs in
#eval greet "Emacs"

#guard greet "x" = "Hello, x!"

#guard greet "y" = "Hi"
