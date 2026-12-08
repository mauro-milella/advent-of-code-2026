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
  let next := (frontier.flatMap (graph.getD · [])).eraseDups.filter (fun v => !dist.contains v)
  bfs graph next (d + 1) dist

def manhattan (a b : Int × Int) : Nat := (a.1 - b.1).natAbs + (a.2 - b.2).natAbs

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

  
  -- part 2
   -- id 1 is fixed at: 47,30.
   -- id 2 is fixed at: 29,59.
   -- id 3 is fixed at: 56,35.
   -- what is the coordinate for id 2026?

   -- the transformation should preserve the distances!

  let distA := (bfs graph [1]).getD 2026 0
  let distB := (bfs graph [2]).getD 2026 0
  let distC := (bfs graph [3]).getD 2026 0

  -- Dist(2026, 1): 37
  -- Dist(2026, 2): 10
  -- Dist(2026, 3): 41
  -- we could solve this pen and paper, yey
  IO.println s!"Dist(2026, 1): {distA}"
  IO.println s!"Dist(2026, 2): {distB}"
  IO.println s!"Dist(2026, 3): {distC}"

  -- Nat to Int conversion due to how Manhattan distance is implemented
  let p1 : Int × Int := (47, 30)   -- id 1
  let p2 : Int × Int := (29, 59)   -- id 2
  let p3 : Int × Int := (56, 35)   -- id 3




  return 0


