def padDay (day : Nat) : String :=
  if day < 10
  then s!"0{day}"
  else s!"{day}"


def samplePrefix := "data/samples"

def sampleFileName (day: Nat) : String :=
  s!"{samplePrefix}/{padDay day}.txt"

def inputPrefix := "data/inputs"

def inputFileName (day: Nat) : String :=
  s!"{inputPrefix}/{padDay day}.txt"
