import Aoc

open Aoc

/-- Zero-pad a day number to two digits, for example 3 becomes "03". -/
def pad2 (n : Nat) : String :=
  if n < 10 then s!"0{n}" else toString n

def runPart (label : String) (part : String → Option String) (input : String) : IO Unit := do
  let start ← IO.monoNanosNow
  -- `lazyPure` stops the compiler from running the part before the clock starts.
  let answer ← IO.lazyPure fun _ => part input
  let elapsed := (← IO.monoNanosNow) - start
  let ms := Float.ofNat elapsed / 1000000.0
  match answer with
  | some a => IO.println s!"{label}: {a}  ({ms}ms)"
  | none   => IO.println s!"{label}: ✖ not solved yet"

def main (args : List String) : IO UInt32 := do
  let some day := args.head? >>= String.toNat?
    | IO.eprintln "usage: lake exe aoc2025 <day>"; return 1
  let some solution := days.lookup day
    | IO.eprintln s!"Day {day} is not scaffolded yet. Run: ./scripts/scaffold.sh {day}"; return 1
  let path := s!"data/inputs/{pad2 day}.txt"
  unless ← System.FilePath.pathExists path do
    IO.eprintln s!"Missing input file {path}"; return 1
  let input ← IO.FS.readFile path
  IO.println s!"🎄 Day {pad2 day}"
  runPart "Part 1" solution.partOne input
  runPart "Part 2" solution.partTwo input
  return 0
