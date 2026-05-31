def split1 (curr : Array Bool) (line : Array Char) : Array Bool × Nat := Id.run do
  let mut row := curr
  let mut count := 0
  for (ch, i) in line.zipIdx do
    if ch == '^' && row[i]! then
      count := count + 1
      row := row
        |>.set! (i - 1) true
        |>.set! i false
        |>.set! (i + 1) true
  (row, count)

def solve1Impl (input : Array String) : Option Nat := do
  let first := (← input[0]?).chars.toArray
  let n := first.size
  let init := Array.ofFn (λ i : Fin n => first[i]! == 'S')
  let (_row, count) := input.foldl (init := (init, 0)) (start := 1) (λ (row, total) line =>
    let (row', count) := split1 row line.chars.toArray
    (row', total + count))
  some count

def split2 (curr : Array Nat) (line : Array Char) : Array Nat := Id.run do
  let mut row := curr
  for (ch, i) in line.zipIdx do
    let x := row[i]!
    if ch == '^' && x > 0 then
      row := row
        |>.modify (i - 1) (· + x)
        |>.set! i 0
        |>.modify (i + 1) (· + x)
  row

def solve2Impl (input : Array String) : Option Nat := do
  let first := (← input[0]?).chars.toArray
  let n := first.size
  let init := Array.ofFn (λ i : Fin n => if first[i]! == 'S' then 1 else 0)
  let row := input.foldl (init := init) (start := 1) (λ row line =>
    split2 row line.chars.toArray)
  some row.sum

def solve1 (input : Array String) : Nat := solve1Impl input |>.get!
def solve2 (input : Array String) : Nat := solve2Impl input |>.get!

#eval solve2
  #[".......S.......",
    "...............",
    ".......^.......",
    "...............",
    "......^.^......",
    "...............",
    ".....^.^.^.....",
    "...............",
    "....^.^...^....",
    "...............",
    "...^.^...^.^...",
    "...............",
    "..^...^.....^..",
    "...............",
    ".^.^.^.^.^...^.",
    "...............",]

def main : IO Unit := do
  let stdin ← IO.getStdin
  let input ← stdin.lines
  IO.println s!"{solve1 input}"
  IO.println s!"{solve2 input}"
