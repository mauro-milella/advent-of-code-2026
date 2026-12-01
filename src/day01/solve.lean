import Std.Data.HashMap -- see https://lean4.dev/language/data-modeling/collections

-- count how many times a key appears (quadratic naive solution)
def countKeys (xs : List Int) : Std.HashMap Int Nat :=
  -- for each element in xs, we lookup the key x in the map m (defaulted to {})
  -- m.getD x 0 is "m[x] if this exists, otherwise default to 0" 
  xs.foldl (fun m x => m.insert x (m.getD x 0 + 1)) {}

-- get the three top 
def topK (xs : List Int) (k : Nat := 3) (ascending : Bool := true) : Array (Int × Nat) :=
  let condition := fun (a b : Int × Nat) => 
    (if ascending then a.2 < b.2 else a.2 > b.2) || (a.2 == b.2 && a.1 < b.1)
  ((countKeys xs).toArray.qsort condition).take k

def main (_ : List String) : IO UInt32 :=
do let input ← IO.FS.lines "input.txt"
   let nums := input.toList.filterMap (fun s => s.trimAscii.copy.toInt?)

   IO.println "Top most common: "
   for (k, n) in topK nums (ascending := false) do
      IO.println s!"{k}: {n}"

   IO.println "\nTop least common: "
   for (k, n) in topK nums do
      IO.println s!"{k}: {n}"

   return 0

