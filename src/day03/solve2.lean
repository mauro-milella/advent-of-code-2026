-- example of how to take a single cell
-- let cell := (grid[2]? >>= (·[1]?)).getD '.'

def isHash (grid : Array (Array Char)) (r c : Nat) : Bool :=
  -- "some" wraps '#' within an Option
  (grid[r]? >>= (·[c]?)) == some '#'

def checkSquare (grid : Array (Array Char)) (r c d rows cols : Nat) : Bool := 
  r + d < rows && 
  c + d < cols &&
  isHash grid r c && 
  isHash grid r (c + d) && 
  isHash grid (r + d) c && 
  isHash grid (r + d) (c + d)  

def solve (grid : Array (Array Char)) : Nat := Id.run do
  let rows := grid.size
  let cols := if h : 0 < rows then grid[0].size else 0
  let maxSide := min rows cols
  let mut count := 0 -- this is mutable

  for r in [0:rows] do 
    for c in [0:cols] do 
      for d in [1:maxSide] do
        if checkSquare grid r c d rows cols then 
          count := count + 1

  return count

def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  -- combine all the lines into a single string, and convert it to a char list
  let grid : Array (Array Char) := lines.map (fun line => line.toList.toArray)

  IO.println s!"Part 1: {solve grid}"

  return 0
