import Regex

-- [*5] [oct] [7] [0->9] [bksp] [8] [1->9] [/3] [*6]
def inputExample := "[9] [*9] [/2] [1->9] [oct] [bksp]"

--- parsing ---

-- read a String, trimming out "[" and "]"
def bracketRegex := re! r"\[[^\]]*\]"
def parseBrackets (s : String) : List String :=
  (bracketRegex.extractAll s).toList.map fun m =>
    toString ((toString m).drop 1 |>.dropEnd 1)

def parsedInputExample := parseBrackets inputExample
#eval parsedInputExample[0]!

def pairs : List String -> List (String × String)
  | [] => []
  | x::xs => xs.map (fun y => (x, y)) ++ pairs xs

def triples : List String -> List (String × String × String)
  | [] => []
  | x :: xs => (pairs xs).map (fun (y, z) => (x, y, z)) ++ triples xs

def commands := inputExample |> parseBrackets |> triples
#eval commands[0]!

--- end of parsing ---

--- commands ---

def microwaveInsert (x n : Nat) : Nat := x * 10 + n
#eval microwaveInsert 0 9 -- 9
#eval microwaveInsert (microwaveInsert 0 9) 9 -- 99

def microwaveMultiplies (x n : Nat) : Nat := x * n
#eval microwaveMultiplies 0 9
#eval microwaveMultiplies 9 9

def microwaveDivides (x n : Nat) : Nat := x / n
#eval microwaveDivides 0 9
#eval microwaveDivides 11 9 -- 1

def microwaveReplace (x : Nat) (oldSymbol newSymbol : String): Nat := 
    ((toString x).replace oldSymbol newSymbol).toNat!
#eval microwaveReplace 0 "0" "8"
#eval microwaveReplace 909 "9" "1"

def microwaveOctal : Nat → Nat
  | 0 => 0
  | n + 1 => (n + 1) % 8 + 10 * microwaveOctal ((n+1) / 8)
#eval microwaveOctal 123 -- 173

def microwaveBackspace (x : Nat) : Nat :=
  (x - x % 10) / 10
#eval microwaveBackspace 8 -- 0
#eval microwaveBackspace 56 -- 5

--- end of commands ---


def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  let content := String.join lines.toList
  IO.println content

  return 0


