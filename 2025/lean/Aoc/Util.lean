/-! Small parsing helpers shared by every day. Add your own as you go. -/

namespace Aoc

/-- Drop trailing newlines and spaces, keeping leading whitespace (it can matter in grids). -/
def chomp (input : String) : String :=
  input.trimAsciiEnd.toString

/-- The lines of the input, without the trailing empty line. -/
def lines (input : String) : List String :=
  (chomp input).splitOn "\n"

/-- Blocks of lines separated by blank lines. -/
def blocks (input : String) : List String :=
  (chomp input).splitOn "\n\n"

/-- Whitespace-separated words, ignoring repeated spaces. -/
def words (s : String) : List String :=
  (s.splitToList Char.isWhitespace).filter (· ≠ "")

/-- Every natural number in the whitespace-separated words of `s`. -/
def nats (s : String) : List Nat :=
  (words s).filterMap String.toNat?

#guard lines "a\nb\n\n" = ["a", "b"]
#guard blocks "1\n2\n\n3\n" = ["1\n2", "3"]
#guard nats " 1 2  x 30 " = [1, 2, 30]

end Aoc
