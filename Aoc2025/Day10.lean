import Std.Data.HashSet

import Aoc2025.Helpers

abbrev Row := Array Rat
abbrev Matrix := Array Row

local instance : HSMul Rat Row Row := ⟨λ c v => v.map (c * ·)⟩
local instance : Sub Row := ⟨λ u v => u.zipWith (· - ·) v⟩

structure Machine where
  lights : Array Bool
  buttons : Array (Array Nat)
  joltages : Array Nat
deriving Repr

namespace Machine

def getAugmentedMatrix (m : Machine) : Matrix := Id.run do
  let nRows := m.joltages.size
  let nCols := m.buttons.size + 1
  let mut matrix := Array.ofFn (λ _row : Fin nRows => Array.replicate nCols (0 : Rat))
  for h : c in 0...(nCols - 1) do
    let button := m.buttons[c]
    for wiring in button do
      matrix := matrix.modify wiring (λ row => row.set! c 1)
  for h : r in 0...nRows do
    matrix := matrix.modify r (λ row => row.set! (nCols - 1) m.joltages[r])
  return matrix

end Machine

def pushButtonForLights (lights : Array Bool) (button : Array Nat) : Array Bool :=
  button.foldl (init := lights) (λ lights wiring => lights.modify wiring not)

def pushButtonForJoltage (joltage : Array Nat) (button : Array Nat) : Array Nat :=
  button.foldl (init := joltage) (λ joltage wiring => joltage.modify wiring (· + 1))

def parseButtons : Parser.Parser (Array Nat) := do
  Parser.skipChar '('
  let wiring ← Parser.natList
  Parser.skipChar ')'
  return wiring

def machineParser : Parser.Parser Machine := do
  Parser.skipChar '['
  let lightChars ← Parser.many1 (Parser.satisfy λ c => c == '.' || c == '#')
  Parser.skipChar ']'
  Parser.ws
  let buttons ← Parser.many1 (parseButtons <* Parser.ws)
  Parser.skipChar '{'
  let joltages ← Parser.natList
  Parser.skipChar '}'
  Parser.ws
  Parser.eof
  return {
    lights := lightChars.map (λ c => c == '#'),
    buttons := buttons,
    joltages := joltages,
  }

def parse (line : String) : Option Machine := (machineParser.run line).toOption

def solve1 (m : Machine) : Option Nat := Id.run do
  let initState := Array.replicate m.lights.size false
  let mut q : Std.Queue (Array Bool × Nat) := Std.Queue.empty.enqueue (initState, 0)
  let capacity := min (2 ^ m.lights.size) 1024
  let mut visited : Std.HashSet (Array Bool) := Std.HashSet.emptyWithCapacity capacity

  repeat
    match q.dequeue? with
    | some ((lights, depth), q') =>
      if lights == m.lights then
        return some depth
      q := q'
      let newStates := m.buttons.map (pushButtonForLights lights ·, depth + 1)
      for (newLights, newDepth) in newStates do
        if !visited.contains newLights then
          visited := visited.insert newLights
          q := q.enqueue (newLights, newDepth)
    | none => return none

-- Reduced row echelon form
def rref0 (m : Matrix) : Matrix := Id.run do
  let mut m := m
  let some row0 := m[0]? | return m
  let mut row := 0
  for col in 0...row0.size do
    let some p := (List.range' row (m.size - row)).find? (m[·]![col]! != 0) | continue
    m := m.swapIfInBounds row p
    let pivot := m[row]![col]!⁻¹ • m[row]!
    m := m.set! row pivot
    m := m.mapIdx <| λ r v => if r = row then v else v - v[col]! • pivot
    row := row + 1
  return m

structure RrefResult where
  matrix : Matrix
  pivotCols : List Nat
  freeCols : List Nat
  deriving Repr

-- Reduced row echelon form
def rref (m : Matrix) : RrefResult := Id.run do
  let mut m := m
  let mut pivotCols := []
  let mut freeCols := []
  let some row0 := m[0]? | return { matrix := m, pivotCols, freeCols }
  let mut row := 0

  for col in 0...(row0.size - 1) do
    let some p := (List.range' row (m.size - row)).find? (m[·]![col]! != 0)
    | freeCols := freeCols.cons col
      continue
    m := m.swapIfInBounds row p
    let pivotXs := m[row]![col]!⁻¹ • m[row]!
    m := m.mapIdx <| λ r v => if r = row then pivotXs else v - v[col]! • pivotXs
    pivotCols := pivotCols.cons col
    row := row + 1
  return { matrix := m, pivotCols := pivotCols.reverse, freeCols := freeCols.reverse }

#guard
  let m := #[
    #[2, 1, -1, 8],
    #[-3, -1, 2, -11],
    #[-2, 1, 2, -3],
  ]
  (rref m).matrix == #[
    #[1, 0, 0, 2],
    #[0, 1, 0, 3],
    #[0, 0, 1, -1],
  ]

#eval
  let m := #[
    #[1, 0, 1, 1, 0, 7],
    #[0, 0, 0, 1, 1, 5],
    #[1, 1, 0, 1, 1, 12],
    #[1, 1, 0, 0, 1, 7],
    #[1, 0, 1, 0, 1, 2],
  ]
  rref m

#eval parse "[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}"
#eval parse "[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}"
#eval parse "[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}"

def findFreeBounds (m : Machine) (freeCols : List Nat) : List Nat :=
  freeCols.map λ c =>
    let btn := m.buttons[c]!
    btn.map (λ wiring => m.joltages[wiring]!) |>.min? |>.getD 0

def solveFree (freeBounds : List Nat) (check : List Nat → Option Nat) : Option Nat :=
  let rec dfs (remainingBounds : List Nat) (currentAssign : List Nat)
      (used : Nat) (best : Option Nat) : Option Nat :=
    match remainingBounds with
    | [] =>
      match check currentAssign.reverse with
      | none => best
      | some cost => some <|
        match best with
        | none => cost
        | some b => min b cost
    | u :: us =>
      (List.range (u + 1)).foldl (fun acc val =>
        let used' := used + val
        match acc with
        | some b => if used' >= b then acc else dfs us (val :: currentAssign) used' acc
        | none => dfs us (val :: currentAssign) used' acc
      ) best
  dfs freeBounds [] 0 none

def checkSolution (res : RrefResult) (assign : List Nat) : Option Nat := do
  let m := res.matrix
  let nButtons := m[0]!.size - 1

  let mut totalPresses : Nat := assign.sum

  for r in 0...m.size do
    let mut val : Rat := m[r]![nButtons]! -- constant
    for (fc, ass) in res.freeCols.zip assign do
      val := val - m[r]![fc]! * ass

    if val.den == 1 && val.num >= 0 then
      totalPresses := totalPresses + val.num.toNat
    else
      failure

  return totalPresses

def solve2 (m : Machine) : Option Nat := Id.run do
  let matrix := m.getAugmentedMatrix
  let res@{ freeCols, .. } := rref matrix
  let freeBounds := findFreeBounds m freeCols
  return solveFree freeBounds (λ assign => checkSolution res assign)

def main : IO Unit := do
  let stdin ← IO.getStdin
  let input ← stdin.lines
  let machines := input.map parse
  let presses1 := machines
    |>.filterMap (λ m => m.map solve1)
    |>.map (λ n => n.getD 0) |>.sum
  IO.println s!"{presses1}"
  let presses2 := machines
    |>.filterMap (λ m => m.map solve2)
    |>.map (λ n => n.getD 0) |>.sum
  IO.println s!"{presses2}"
