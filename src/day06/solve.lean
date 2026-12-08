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

def transforms : List (Int × Int→ Int × Int) :=
  [fun (a, b) => (a, b), fun (a, b) => (-a, b),  
  fun (a, b) => (a, -b), fun (a, b) => (-a, -b),
  fun (a, b) => (b, a),  fun (a, b) => (-b, a),  
  fun (a, b) => (b, -a), fun (a, b) => (-b, -a)]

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

  -- take two corners c0 and c1, with distances_c0 (d0) and distances_c1 (d1)
  let corners := graph.fold (fun acc u ns => if ns.length == 2 then u :: acc else acc) []
  let c0 := corners.head!
  let d0 := bfs graph [c0]
  let others := corners.filter (· != c0)

  let c1 := others.foldl (fun b c => if d0.getD c 0 < d0.getD b 0 then c else b) others.head!
  let d1 := bfs graph [c1]

  -- side length (this is 40 in my personal input)
  let L : Int := d0.getD c1 0 
  -- leverage the rays casted from the two corners to identify a spot
  let pos (n : Nat) : Int × Int :=
    let a : Int := d0.getD n 0
    let b : Int := d1.getD n 0
    let x := (a - b + L) / 2
    (x, a - x)

  -- try all 8 placements of the grid
  -- keep the one that puts 1, 2, 3 where they belong with only legal transforms
  for f in transforms do
    let q := f (pos 1)
    let shift := (p1.1 - q.1, p1.2 - q.2)
    let place := fun n => let v := f (pos n); (v.1 + shift.1, v.2 + shift.2)
    if place 2 == p2 && place 3 == p3 then
      IO.println s!"2026 is at {place 2026}"

  -- naive solution with final guess
  -- let r := distA
  -- let mut sols := []
  -- for i in [0 : 2 * distA + 1] do
  --   for j in [0 : 2 * distA + 1] do
  --     let p : Int × Int := (p1.1 - r + i, p1.2 - r + j)
  --     if manhattan p p1 == distA && manhattan p p2 == distB && manhattan p p3 == distC then
  --       sols := p :: sols
  --
  -- -- Solutions: [(39, 59), (38, 58), (37, 57), (36, 56), (35, 55), (34, 54), (33, 53), (32, 52), (31, 51), (30, 50), (29, 49)]
  -- -- only one solution should derive from a legal transformation (flips and rotations)
  -- IO.println s!"Solutions: {sols}"

  return 0


