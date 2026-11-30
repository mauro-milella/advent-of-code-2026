-- see https://github.com/rwbarton/advent-of-lean-4/blob/main/1/a.lean
-- run using the following from the same folder nesting level as the .lean file:
-- lean --run io_example.lean

def solve1(x0 : Int) : List Int → Option Int
| [] => Option.none
| (x :: xs) =>
  if x0 + x = 2020
  then Option.some (x0 * x)
  else solve1 x0 xs

-- recursively call solve1 picking the first element of the list and the rest,
-- or repeat on the rest
def solve : List Int → Option Int
| [] => Option.none
| (x :: xs) => solve1 x xs <|> solve xs -- <|> is try-left-else-right

def main (_ : List String) : IO UInt32 :=
do let input ← IO.FS.lines "input_example.txt"
  -- the dollar means "evaluate everything on the right, then print" 
  -- (I remember haskell having something similar) and getD means to extract
  -- a value or return 0 by default
   IO.print $ (solve (input.toList.map String.toInt!)).getD 0
   IO.print "\n"
   return 0
