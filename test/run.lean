/-- A program to run from the editor. -/
def main (args : List String) : IO Unit :=
  IO.println s!"ran from the file{args.foldl (· ++ " " ++ ·) ""}"
