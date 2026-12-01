import Std.Data.HashMap

-- count how many times a key appears (quadratic naive solution)
def countKeys (xs : List Int) : Std.HashMap Int Nat :=
  -- {} is the starting accumulator (an hash map)
  -- for each element in the list, we lookup the key x in the map m 
  -- with m.getD x 0 we are saying "m[x] if this exists, otherwise default to 0" 
  xs.foldl (fun m x => m.insert x (m.getD x 0 + 1)) {}

-- get the three top 
def top3 (xs : List Int) : List (Int × Nat) :=
  -- toArray converts the hash map from countKeys to a list of (key, val) pairs
  let sorted := (countKeys xs).toArray.qsort
    -- sorting logic and tie breaking
    (fun a b => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)) 
  sorted.toList.take 3


def solve : List Int -> Option Int
  | [] => Option.none
  | xs => (top3 xs).head?.map (fun (_, n) => (n : Int) )

def main (_ : List String) : IO UInt32 :=
do let input ← IO.FS.lines "input.txt"
   let nums := input.toList.filterMap (fun s => s.trimAscii.copy.toInt?)
   for (k, n) in top3 nums do
      IO.println s!"{k}: {n}"
   return 0

