
def isHash (grid : Array (Array Char)) (r c : Int) : Bool :=
  -- when r is negative and you do r.toNat, it clamps to 0
  if r < 0 || c < 0 then false
  else (grid[r.toNat]? >>= (·[c.toNat]?)) == some '#'

def solve (grid : Array (Array Char)) : Nat := Id.run do
  let mut hashes : Array (Int × Int) := #[] -- #[] is the empty array

  -- find the cells that contains #
  for r in [0:grid.size] do
    for c in [0:grid[r]!.size] do
      if grid[r]![c]! == '#' then
        hashes := hashes.push (r, c)

  let n := hashes.size
  let mut count := 0

  -- pick every pair of '#' as a suitable side of a square
  for i in [0:n] do
    let (r1, c1) := hashes[i]!
    for j in [i+1:n] do
      let (r2, c2) := hashes[j]!
      let dr := r2 - r1
      let dc := c2 - c1

      -- clockwise
      if isHash grid (r2 + dc) (c2 - dr) && isHash grid (r1 + dc) (c1 - dr) then
        count := count + 1

      -- counter clockwise
      if isHash grid (r2 - dc) (c2 + dr) && isHash grid (r1 - dc) (c1 + dr) then
        count := count + 1

  return count / 4 -- each square is counted 4 times

def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  -- combine all the lines into a single string, and convert it to a char list
  let grid : Array (Array Char) := lines.map (fun line => line.toList.toArray)

  IO.println s!"Part 2: {solve grid}"

  return 0
