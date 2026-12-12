import Std.Data.HashMap

/- 
So this seems like rotation in a ring, and we want to count overlaps.

E.g., the ring is roygbv (0..6), we start at 0 and our input seeks us to 
that point in the ring from our current position.


so start at 0, your next input is 0, you add 6
start at 2, the next input is 1 you add 6 - 1.
start at 3, next input is 2, you add 6 - (old - new)

we want to maximize based on what we have, which probably means moving to
the same one as much as possible, and the one closest to the left if not, so
maybe just a reverse sort would work? 
-/ 

private def parseLine (program : String) : List Int := Id.run do
  let mut out : List Int := []
  for c in program.toList do 
    let x : Int ← match c with
      | 'r' => pure 0
      | 'o' => pure 1
      | 'y' => pure 2
      | 'g' => pure 3
      | 'b' => pure 4
      | 'v' => pure 5
      | _ => break

    -- prepend is faster
    out := x :: out

  return out.reverse

private def move_score (curr: Int) (move: Int) : Int :=
  if move > curr then
    move - curr 
  else
    6 - curr + move

private def solve (program: List Int) : Int := Id.run do
  let mut old := 0
  let mut result := 0
  for move in program do
    let add := move_score old move
    result := result + add 
    old := move 
  return result

def solve_day_two_p1 (input : String) : Int :=
   let program := parseLine input 
   solve program

def solve_day_two_p2 (input : String) : Int := Id.run do
  let mut move_map : Std.HashMap Int Int := {}
  let moves := parseLine input
  for n in moves do
    move_map := move_map.insert n (move_map.getD n 0 + 1)
  
  let mut old := 0 
  let mut result := 0
  -- take the max that there is left and then decrement
  while (!move_map.isEmpty) do
    let move := (move_map.keysIter.map (fun x => (move_score old x, x))).fold 
      (fun x y => if x.fst > y.fst then x else y) (0, 0)
    result := result + move.fst
    old := move.snd
    -- TODO: figure out proving the move must be in the map because of ^
    move_map := move_map.insert move.snd ((move_map.get! move.snd) - 1)
    move_map := move_map.filter (fun _ y => y > 0)
  result
  

