namespace Aoc

/-- Both parts of a day, with answers already turned into text for printing. -/
structure Solution where
  partOne : String → Option String
  partTwo : String → Option String

/-- Build a `Solution` from two part functions with any printable answer type. -/
def Solution.of {α β : Type} [ToString α] [ToString β]
    (partOne : String → Option α) (partTwo : String → Option β) : Solution where
  partOne input := (partOne input).map toString
  partTwo input := (partTwo input).map toString

end Aoc
