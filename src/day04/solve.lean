
--- scratchpad section
-- def lines := ["rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???"]
--- end of scratchpad section

-- a sliding window could have worked too (edit: see fits)
def fitsNaive (chars : Array Char) (len : Nat) (width : Nat) : Bool :=
    (List.range len).all fun i =>
      (List.range len).all fun j =>
        -- we can have different slots, wildcards or match
        i % width != j % width
        || chars[i]! == '?'
        || chars[j]! == '?'
        || chars[i]! == chars[j]!

-- we keep a buffer of a certain width, filled with '?'
def fits (chars : Array Char) (width : Nat) : Bool := 
  let step (seen : Array Char) (i : Nat) : Option (Array Char) :=
    let c := chars[i]!
    let slot := i % width
    if c == '?' || seen[slot]! == c then some seen -- nothing new
    else if seen[slot]! == '?' then some (seen.set! slot c) -- update
    -- the pattern cannot be repeated; later, when questioning isSome
    -- it might be the case that the Option is none
    else none

  (List.range chars.size).foldlM step (Array.replicate width '?')
  |>.isSome

def _solve (line : String) : Nat := 
  let chars := line.toList.toArray
  let len := line.length

  (List.range' 1 len)
  |>.find? (fitsNaive chars len) -- pos is given by the find?
  |>.getD 0

def solve (lines : Array String) : Nat :=
  lines.foldl (fun x line => x + (_solve line)) 0

def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  IO.println s!"Part 1: {solve lines}"

  let linesJoined := String.join lines.toList
  IO.println s!"Part 2: {_solve linesJoined}"

  return 0

