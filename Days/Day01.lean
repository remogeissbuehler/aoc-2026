import Aoc2026

def day := 1

structure PuzzleInput where
  ids : List Int
deriving Repr

instance : ToString PuzzleInput where
  toString pi := pi.ids.toString

def PuzzleInput.parse (input : String) : PuzzleInput :=
  let lines := input.splitOn "\n"
  let lines := lines.filter (· != "")
  let ids := lines.map (fun s => s.toInt!)
  { ids := ids }

def mergeCounts [BEq α] (acc : List (α × Nat)) (el : α )  : List (α × Nat) :=
  let idx := acc.findFinIdx? (·.fst == el)
  match idx with
  | none => acc ++ [(el, 1)]
  | some i =>
      let (el', currentCount) := acc[i]
      acc.set i (el', currentCount+1)

#eval mergeCounts [('a', 1), ('b', 2)] 'a'
#eval mergeCounts [('a', 1), ('b', 2)] 'b'
#eval mergeCounts [('a', 1), ('b', 2)] 'c'


def countElements [BEq α] (xs : List α) : List (α × Nat) :=
  xs.foldl mergeCounts [] 

def PuzzleInput.top3 (puzzle : PuzzleInput) : List Int :=
  let counts := countElements puzzle.ids
  let sorted := counts.mergeSort (fun l r => l.snd <= r.snd)
  let reversed := sorted.reverse
  let ids := reversed.map Prod.fst

  ids.take 3

def PuzzleInput.bottom3 (puzzle : PuzzleInput) : List Int :=
  let counts := countElements puzzle.ids
  let sorted := counts.mergeSort (fun l r => l.snd <= r.snd)
  let ids := sorted.map Prod.fst

  ids.take 3

def PuzzleInput.solve1 (puzzle : PuzzleInput) : Int :=
  puzzle.top3.foldl (· * ·) 1

def PuzzleInput.solve2 (puzzle : PuzzleInput) : Int :=
  puzzle.bottom3.foldl (· * ·) 1

def main (args : List String): IO Unit := do
  let filename := 
    if args[0]?.isEqSome "--test"
    then sampleFileName day
    else inputFileName day

  let handle ← IO.FS.Handle.mk filename IO.FS.Mode.read
  let content <- handle.readToEnd
  -- IO.println (content.splitOn "\n")
  let puzzle := PuzzleInput.parse content

  let solution1 := puzzle.solve1
  IO.println solution1

  let solution2 := puzzle.solve2
  IO.println solution2
