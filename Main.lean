import Aoc26.DayOne
import Aoc26.DayTwo

def parseNumbers (contents : String) : IO (List Int) := do
  let lines := (contents.split '\n').toList 
  let lines := lines.filter (fun line => !line.trimAscii.isEmpty)
  lines.mapM fun line =>
    match line.trimAscii.toInt? with
    | some n => pure n
    | none => throw (IO.userError s!"Invalid number: {line}")

def main (args: List String): IO Unit := do
  match args with 
  | ["1", input_file] =>
    let contents ← IO.FS.readFile input_file
    let nums ← parseNumbers contents
    let answer := solve_1 nums
    IO.println answer
    let answer := solve_2 nums
    IO.println answer
  | ["2", input_file] =>
    let program ← IO.FS.readFile input_file
    let answer := solve_day_two_p1 program
    IO.println answer
    let answer := solve_day_two_p2 program
    IO.println answer
  | _ =>
    throw (IO.userError "Usage: aoc-26 <input-file>")
