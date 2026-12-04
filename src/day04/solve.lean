
--- scratchpad section
-- def lines := ["rgbrgbrgbr", "?rv", "o??v???y", "??bg?v??", "??b?????", "???"]
--- end of scratchpad section

-- a sliding window could have worked too
def fits (chars : Array Char) (len : Nat) (width : Nat) : Bool :=
    (List.range len).all fun i =>
      (List.range len).all fun j =>
        -- we can have different slots, wildcards or match
        i % width != j % width
        || chars[i]! == '?'
        || chars[j]! == '?'
        || chars[i]! == chars[j]!


def _solve (line : String) : Nat := 
  let chars := line.toList.toArray
  let len := line.length

  -- try periods 1, 2, 3, ... and keep the first one that fits
  (List.range' 1 len)
  |>.find? (fits chars len) -- pos is given by the find?
  |>.getD 0

def solve (lines : Array String) : Nat :=
  lines.foldl (fun x line => x + (_solve line)) 0

def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  IO.print s!"Part 1: {solve lines}"

  return 0

