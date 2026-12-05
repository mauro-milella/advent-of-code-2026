import Regex

-- def inputExample := [*5] [oct] [7] [0->9] [bksp] [8] [1->9] [/3] [*6]
-- def inputExample := "[9] [*9] [/2] [1->9] [oct] [bksp]"

-- read a String, trimming out "[" and "]"
def bracketRegex := re! r"\[[^\]]*\]"
def parseBrackets (s : String) : List String :=
  (bracketRegex.extractAll s).toList.map fun m =>
    toString ((toString m).drop 1 |>.dropEnd 1)

-- def parsedInputExample := parseBrackets inputExample
-- #eval parsedInputExample[0]!

def triples (xs : List String) : List (String × String × String) :=
  xs.flatMap fun a => xs.flatMap fun b => xs.map fun c => (a, b, c)

-- def commands := inputExample |> parseBrackets |> triples
-- #eval commands[0]!


