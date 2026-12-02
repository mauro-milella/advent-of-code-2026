def colors : List Char := "roygbv".toList
def colorIndex (c : Char) : Nat := (colors.idxOf? c).getD 0

def stepDistance (curr target : Char) : Nat :=
  let indexCurr := colorIndex curr
  let indexTarget := colorIndex target 
  let diff := (indexTarget + 6 - indexCurr) % 6
  if diff == 0 then 6 else diff

-- compute the total distance given a list of instruction characters
def solve (chars : List Char) : Nat :=
  -- we use the next target character to update a local status (accum and char)
  let (totalDist, _) := chars.foldl
    (fun (acc, curr) target => (acc + stepDistance curr target, target))
    (0, 'r')
  totalDist

def sortThenSolve (chars : List Char) : Nat :=
  let reverseRank (c : Char) : Nat := (6 - colorIndex c) % 6
  let condition (a b : Char) : Bool := reverseRank a < reverseRank b
  solve (chars.toArray.qsort condition).toList

def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  -- combine all the lines into a single string, and convert it to a char list
  let content := String.join lines.toList
  let chars := content.toList

  IO.println s!"Part 1: {solve chars}"
  IO.println s!"Part 2: {sortThenSolve chars}"

  return 0
