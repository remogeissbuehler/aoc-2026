import Aoc2026

def day := 2

structure PuzzleInput where
deriving Repr

instance : ToString PuzzleInput where
  toString pi := sorry

def PuzzleInput.parse (input : String) : PuzzleInput :=
  sorry


def PuzzleInput.solve1 (puzzle : PuzzleInput) : Int :=
  0

def PuzzleInput.solve2 (puzzle : PuzzleInput) : Int :=
  0

def main (args : List String): IO Unit := do
  let filename := 
    if args[0]?.isEqSome "--test"
    then sampleFileName day
    else inputFileName day

  let handle ← IO.FS.Handle.mk filename IO.FS.Mode.read
  let content <- handle.readToEnd
  let puzzle := PuzzleInput.parse content

  let solution1 := puzzle.solve1
  IO.println solution1

  let solution2 := puzzle.solve2
  IO.println solution2
