-- cd in this folder, then
-- lake -d ../.. exe day05

import day05.parsing
import day05.commands

def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"
  let commands := parseBrackets lines[0]!

  IO.println s!"Part 1: {applyAllTriples (triples commands)}"
  IO.println s!"Part 2: {sumReachable commands}"

  return 0


