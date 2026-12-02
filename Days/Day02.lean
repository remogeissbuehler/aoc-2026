import Aoc2026

def day := 2

inductive Color
| red
| orange
| yellow
| green
| blue
| violet
deriving Repr

instance : ToString Color where
  toString
  | Color.red => "r"
  | Color.orange=> "o"
  | Color.yellow => "y"
  | Color.green => "g"
  | Color.blue => "b"
  | Color.violet => "v"

def Color.fromChar : Char -> Option Color
  | 'r' => Color.red
  | 'o' => Color.orange
  | 'y' => Color.yellow
  | 'g' => Color.green
  | 'b' => Color.blue
  | 'v' => Color.violet
  | _ => none

structure PuzzleInput where
  program : List Color
deriving Repr 

instance : ToString PuzzleInput where
  toString := toString ∘ PuzzleInput.program

def PuzzleInput.parse (input : String) : PuzzleInput :=
  let program := input.chars.filterMap Color.fromChar
  ⟨ program.toList ⟩

def waypoint (n : Fin 6) : Color :=
  match n with
  | 0 => Color.red
  | 1 => Color.orange
  | 2 => Color.yellow
  | 3 => Color.green
  | 4 => Color.blue 
  | 5 => Color.violet

def Color.idx : Color → Fin 6
  | Color.red => 0
  | Color.orange => 1
  | Color.yellow => 2
  | Color.green => 3
  | Color.blue  => 4
  | Color.violet => 5

abbrev Position := Color
abbrev Distance := Int

/-- Clockwise steps from `self` to `next`; same color is a full lap (6). -/
def Color.distance (self next : Color) : Nat :=
  6 - (self.idx - next.idx).val

-- def PuzzleInput.distance (current : Position) (next : Position) : Int :=
--   Int.natAbs (6 - (current.idx - next.idx : Fin 6))

#eval Color.distance Color.red Color.orange
#eval Color.distance Color.orange Color.blue
#eval Color.distance Color.red Color.red
#eval Color.distance Color.blue Color.violet
#eval Color.distance Color.violet Color.blue



-- maps program × current state × accumulator to (new state, dist)
def totalDistance' : List Color → Position → Distance → (Position × Distance)
  | [], pos, acc => (pos, acc)
  | x::xs, pos, acc => totalDistance' xs x (acc + pos.distance x)
    
def PuzzleInput.totalDistance (p : PuzzleInput) : Distance :=
  let (_, dist) := totalDistance' p.program Color.red 0
  dist

-- def List.argMaxAndMax (xs : List α) (f : α → Int) : (α × Nat) :=
--   let bla := xs.maxIdxOn? 

def maxDistanceSum' :  List Color → Position → Distance
  | [], _ => 0
  | x::xs, pos =>
      let list := x::xs
      let h : list ≠ [] := by simp
      let idx := list.maxIdxOn pos.distance h
      have hi : idx < list.length := List.maxIdxOn_lt_length h
      let bestMove := list[idx]
      let dist := pos.distance bestMove
      let remainder := list.eraseIdx idx

      have hlen : remainder.length < list.length := by
        rw [List.length_eraseIdx_of_lt hi]
        omega

      dist + maxDistanceSum' remainder bestMove
termination_by l _ => l.length

def PuzzleInput.maxDistance (p : PuzzleInput) : Int :=
  maxDistanceSum' p.program Color.red

def PuzzleInput.solve1 (puzzle : PuzzleInput) : Int :=
  puzzle.totalDistance 

def PuzzleInput.solve2 (puzzle : PuzzleInput) : Int :=
  puzzle.maxDistance 

def main (args : List String): IO Unit := do
  let isTest := args[0]?.isEqSome "--test"
  let filename := 
    if isTest
    then sampleFileName day
    else inputFileName day

  let handle ← IO.FS.Handle.mk filename IO.FS.Mode.read
  let content <- handle.readToEnd
  let puzzle := PuzzleInput.parse content

  if isTest
  then
    IO.println puzzle

  let solution1 := puzzle.solve1
  IO.println solution1

  let solution2 := puzzle.solve2
  IO.println solution2
