import Std.Data.HashMap

def parseLine (s : String) : Nat × List Nat :=
  match s.trimAscii.copy.splitOn "-" with
  | [a, b] =>
    (a.trimAscii.copy.toNat!, (b.splitOn ",").map (·.trimAscii.copy.toNat!))
  | _ => panic! s!"Input is not formatted properly ({s})"

def buildAdjencyList (lines : Array String) : Std.HashMap Nat (List Nat) :=
  lines.foldl (fun m line =>
    let (u, vs) := parseLine line
    let m := m.insert u ((m.getD u []) ++ vs)
    vs.foldl (fun m' v => m'.insert v ((m'.getD v []) ++ [u])) m
  ) {}

-- #eval (buildAdjencyList ["6-9,8", "1-4,6"])[1]! -- [4, 6]

partial def bfs (graph : Std.HashMap Nat (List Nat)) (frontier : List Nat)
    (d : Nat := 0) (dist : Std.HashMap Nat Nat := {}) : Std.HashMap Nat Nat :=
  -- if the frontier is empty, there is no node onto which propagate
  if frontier.isEmpty then dist else
  -- dist[u] becomes d, where u is in the frontier and d is already incremented
  -- by the caller
  let dist := frontier.foldl (fun m u => m.insert u d) dist
  -- avoid visiting stuff again
  let next := (frontier.flatMap (graph.getD · [])).filter (fun v => !dist.contains v)
  bfs graph next (d + 1) dist


def main (_ : List String) : IO UInt32 := do
  let lines ← IO.FS.lines "input.txt"

  let graph := buildAdjencyList lines

  -- corners and edges
  let edges := graph.fold (fun acc u ns => if ns.length < 4 then u :: acc else acc) []
  let dist := bfs graph edges

  -- select the id that is further from each edge
  let maxD := dist.fold (fun m _ d => max m d) 0
  let deepest := dist.fold (fun acc u d => if d == maxD then u else acc) 0
  IO.println s!"Centre (max dist {maxD}): {deepest}"

  return 0


