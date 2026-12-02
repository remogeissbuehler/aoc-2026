import Aoc2026

def filename := "data/input/01.txt"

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

def PuzzleInput.solve1 (puzzle : PuzzleInput) : Int :=
  puzzle.top3.foldl (· * ·) 1

def main : IO Unit := do
  let handle ← IO.FS.Handle.mk filename IO.FS.Mode.read
  let content <- handle.readToEnd
  -- IO.println (content.splitOn "\n")
  let puzzle := PuzzleInput.parse content
  let solution := puzzle.solve1

  IO.print solution
