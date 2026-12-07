import Aoc2026

def day := 3

structure Puzzle where
  map : List (List Bool)
deriving Repr

instance : ToString Puzzle where
  toString p := p.map.toString

def Puzzle.parse (input: String) : Puzzle :=
  let lines := input.splitOn "\n"
  let lines := lines.filter (· != "")
  let cells := lines.map (fun l => l.chars.toList)
  let map := cells.map (fun line => line.map (fun cell => cell == '#'))
  { map }

def Puzzle.isSquareWithSizeAt? (p : Puzzle) (i : Nat) (j : Nat) (size : Nat) : Bool :=
  p.map[i]![j]! && p.map[i+size]![j]! && p.map[i]![j+size]! && p.map[i+size]![j+size]!

def Puzzle.nRows (p : Puzzle) : Nat :=
  p.map.length

def Puzzle.nCols (p : Puzzle) : Nat :=
  match p.map[0]? with
    | none => 0
    | some row => row.length


def Puzzle.solve1 (puzzle : Puzzle) : Int :=
  let rowIdxs := List.range (puzzle.nRows)
  let colIdxs := List.range (puzzle.nCols)
  let possibleSizes := List.range' 1 (min puzzle.nRows puzzle.nCols) 1

  let squares := rowIdxs.map (fun i =>
    colIdxs.map (fun j =>
      possibleSizes.map (fun s =>
      if (i + s < puzzle.nRows) && (j+s < puzzle.nCols)
      then
        puzzle.isSquareWithSizeAt? i j s
      else
        false
      )
    )
  )

  let squares := squares.flatten.flatten
  let bla := squares.map (fun b => if b then 1 else 0)
  bla.sum

def Puzzle.solve2 (puzzle : Puzzle) : Int :=
  0

def main (args : List String): IO Unit := do
  let isTest := args[0]?.isEqSome "--test"
  let filename :=
    if isTest
    then sampleFileName day
    else inputFileName day

  let handle ← IO.FS.Handle.mk filename IO.FS.Mode.read
  let content <- handle.readToEnd
  let puzzle := Puzzle.parse content

  if isTest
  then
    IO.println puzzle
    IO.println (puzzle.isSquareWithSizeAt? 0 0 4)

  let solution1 := puzzle.solve1
  IO.println solution1

  let solution2 := puzzle.solve2
  IO.println solution2
