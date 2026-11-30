import Aoc.Solution
import Aoc.Util

open Aoc

namespace DayNN

/-- Paste the example input from the puzzle page between the quotes. -/
def sample := r#""#

def partOne (_input : String) : Option Nat :=
  none

def partTwo (_input : String) : Option Nat :=
  none

def solution : Solution := .of partOne partTwo

-- Tests. When you start a part:
--   1. rename its `_input` parameter to `input`
--   2. replace `none` below with `some <answer from the puzzle page>`
-- Use `#eval partOne sample` to see what your code returns.
#guard partOne sample = none
#guard partTwo sample = none

end DayNN
