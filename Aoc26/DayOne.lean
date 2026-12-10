import Std.Data.HashMap
import Batteries.Data.BinaryHeap.Basic

local instance : Ord (Int × Int) := lexOrd

def makeMaxHeap (counts : Std.HashMap Int Int) : Batteries.BinaryHeap (Int × Int) :=
  (counts.toArray.map fun (number, count) => (count, number)).toBinaryHeap

def makeMinHeap (counts : Std.HashMap Int Int) : Batteries.BinaryHeap (Int × Int) :=
  (counts.toArray.map fun (number, count) => (-count, number)).toBinaryHeap


-- Take in list, count most common, multiply em
def solve (nums : List Int)
  (makeHeap : Std.HashMap Int Int → Batteries.BinaryHeap (Int × Int))
  : Int := Id.run do
  let mut counts : Std.HashMap Int Int := {}
  for n in nums do
    counts := counts.insert n (counts.getD n 0 + 1)
  
  let mut heap := makeHeap counts 
  let mut top3 : List Int := []
  for _ in [0:3] do
    let (entry, rest) := heap.extractMax
    heap := rest
    match entry with
    | some (_, num) => top3 := num :: top3
    | none => break

  return top3.iter.fold (fun x y => x * y) 1

def solve_1 (nums : List Int): Int := Id.run do
  solve nums makeMaxHeap

def solve_2 (nums : List Int): Int := Id.run do
  solve nums makeMinHeap
