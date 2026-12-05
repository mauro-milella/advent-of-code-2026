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

def triples (xs : List String) : List (String × String × String) :=
  xs.flatMap fun a => xs.flatMap fun b => xs.map fun c => (a, b, c)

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

--- commands application ---

def applyCommand (x : Nat) (c : String) : Nat :=
  if c == "oct" then microwaveOctal x
  else if c == "bksp" then microwaveBackspace x 
  -- c.drop returns a String.Slice, hence the toString
  else if c.startsWith "*" then microwaveMultiplies x ((c.drop 1 |> toString |>.toNat!))
  else if c.startsWith "/" then microwaveDivides x ((c.drop 1 |> toString |>.toNat!))
  else match c.splitOn "->" with
    | [old, new] => microwaveReplace x old new
    | _ => microwaveInsert x c.toNat!

def applyCommandLimited (x : Nat) (c : String) : Nat :=
  let y := applyCommand x c
  if y > 9999 then x else y

def applyTriple (triple : String × String × String) : Nat :=
  let (a, b, c) := triple
  [a, b, c].foldl applyCommand 0

def applyAllTriples (commandTriples: List (String × String × String)) : Nat :=
  ((commandTriples.map applyTriple).eraseDups).sum

-- partial because Lean4 does not know about the termination of this
partial def bfs (commands : List String) (frontier : List Nat) (visited : Array Bool) : Array Bool :=
  if frontier.isEmpty then visited
  else
    let (next, visited) := frontier.foldl (fun (acc, vis) x =>
      commands.foldl (fun (acc, vis) b =>
        let y := applyCommandLimited x b
        if vis[y]! then (acc, vis)
        else (y :: acc, vis.set! y true)) (acc, vis)) ([], visited)
    bfs commands next visited

def sumReachable (commands : List String) : Nat :=
  let start := (Array.replicate 10000 false).set! 0 true
  let visited := bfs commands [0] start
  (List.range 10000).foldl (fun s i => if visited[i]! then s + i else s) 0

#eval sumReachable (parseBrackets inputExample) -- 35332647

--- end of commands application ---


def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"
  let commands := parseBrackets lines[0]!

  IO.println s!"Part 1: {applyAllTriples (triples commands)}"
  IO.println s!"Part 2: {sumReachable commands}"

  return 0


