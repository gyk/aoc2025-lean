def adjacentPaperCount (grid : Array (Array Char)) (r c : Nat) : Nat := Id.run do
  let mut count := 0
  for rr in [r - 1, r, r + 1] do
    for cc in [c - 1, c, c + 1] do
      if rr == r && cc == c then continue
      if grid[rr]![cc]! != '.' then count := count + 1
  return count

def isAccessible (grid : Array (Array Char)) (r c : Nat) : Bool :=
  grid[r]![c]! != '.' && adjacentPaperCount grid r c < 4

def solve1 (grid : Array (Array Char)) : Nat := Id.run do
  let mut total := 0
  for r in 1 ... (grid.size - 1) do
    for c in 1 ... (grid[r]!.size - 1) do
      if isAccessible grid r c then
        total := total + 1
  return total

def removeAccessible (grid : Array (Array Char)) : Array (Array Char) × Nat := Id.run do
  let mut grid := grid
  let mut removed := 0
  for r in 1 ... (grid.size - 1) do
    for c in 1 ... (grid[r]!.size - 1) do
      if isAccessible grid r c then
        grid := grid.modify r (·.set! c '.')
        removed := removed + 1
  return (grid, removed)

def solve2 (grid : Array (Array Char)) : Nat := Id.run do
  let mut grid := grid
  let mut total := 0
  while true do
    let (nextGrid, removed) := removeAccessible grid
    if removed == 0 then break
    grid := nextGrid
    total := total + removed
  return total

def readAndBuildGrid (stdin : IO.FS.Stream) (wall : Char := '.') : IO (Array (Array Char)) := do
  let mut grid := #[]
  let rawLine ← stdin.getLine
  let mut line := rawLine.trimAscii

  let row := Array.replicate (line.chars.count + 2) wall
  grid := grid.push row

  while true do
    let mut row := #[wall]
    for ch in line.chars do
      row := row.push ch
    row := row.push wall

    grid := grid.push row

    let rawLine ← stdin.getLine
    if rawLine.isEmpty then break
    line := rawLine.trimAscii

  grid := grid.push row
  pure grid

def main : IO Unit := do
  let stdin ← IO.getStdin
  let input ← readAndBuildGrid stdin
  IO.println s!"{solve1 input}"
  IO.println s!"{solve2 input}"
