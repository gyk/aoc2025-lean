structure Position where
  x : Int
  y : Int
deriving Repr

def area (a b : Position) : Nat :=
  let w := (b.x - a.x).natAbs + 1
  let h := (b.y - a.y).natAbs + 1
  w * h

def parse (input : Array String) : Array Position :=
  input.filterMap (λ line =>
    match line.split "," |>.toList with
    | [x, y] => Position.mk <$> x.toInt? <*> y.toInt?
    | _ => none)

-- The data is small enough to brute force it
def solve1 (positions : Array Position) : Int := Id.run do
  let mut maxSoFar := 0
  for h1 : i in 0...(positions.size - 1) do
    for h2 : j in (i + 1)...(positions.size) do
      let a := positions[i]
      let b := positions[j]
      let areaAB := area a b
      if areaAB > maxSoFar then
        maxSoFar := areaAB
  return maxSoFar

structure Rectangle where
  x1 : Int
  y1 : Int
  x2 : Int
  y2 : Int
  h_x : x1 < x2
  h_y : y1 < y2
deriving Repr

inductive Segment where
  | horizontal (y : Int) (x1 x2 : Int) (h : x1 < x2)
  | vertical (x : Int) (y1 y2 : Int) (h : y1 < y2)
deriving Repr

def doesSegIntersectRect (seg : Segment) (rect : Rectangle) : Bool :=
  let intersectsWith (x1 y1 x2 y2 : Int) : Bool :=
    (x1 < rect.x2 && x2 > rect.x1) && (y1 < rect.y2 && y2 > rect.y1)
  match seg with
  | .horizontal y x1 x2 _h => intersectsWith x1 y x2 y
  | .vertical x y1 y2 _h => intersectsWith x y1 x y2


def isRectInsidePolygon (rect : Rectangle) (segments : Array Segment) : Bool :=
  let float := Float.ofInt
  -- Ray casting using half-integer coordinates to avoid edge cases
  let (px, py) := (float rect.x1 + 0.5, float rect.y1 + 0.5)
  let count := segments.countP <|
    λ seg =>
      match seg with
      | .horizontal _ _ _ _ => false
      | .vertical x y1 y2 _h => float x > px && float y1 < py && float y2 > py
  count % 2 == 1

def isValidRect (rect : Rectangle) (segments : Array Segment) : Bool :=
  let noIntersection := segments.all (λ seg => not <| doesSegIntersectRect seg rect)
  let insidePolygon := isRectInsidePolygon rect segments
  noIntersection && insidePolygon

def segmentsFromPositions (positions : Array Position) : Array Segment := Id.run do
  let mut segments : Array Segment := #[]
  if positions.size < 2 then
    return segments
  for h : i in 0...positions.size do
    have hi : i < positions.size := by
      exact h.2
    have hlt : (i + 1) % positions.size < positions.size :=
      Nat.mod_lt _ (by omega)
    let a := positions[i]
    let b := positions[(i + 1) % positions.size]
    if a.x == b.x then
        if hab : a.y < b.y then
          segments := segments.push (.vertical a.x a.y b.y hab)
        else if hba : b.y < a.y then
          segments := segments.push (.vertical a.x b.y a.y hba)
    else if a.y == b.y then
        if hab : a.x < b.x then
          segments := segments.push (.horizontal a.y a.x b.x hab)
        else if hba : b.x < a.x then
          segments := segments.push (.horizontal a.y b.x a.x hba)
  return segments

 -- Tiles that are adjacent in your list will always be on either the same row or the same column.
def solve2 (positions : Array Position) : IO Int := do
  if h : positions.size < 2 then
    return 0
  let segments := segmentsFromPositions positions
  let mut maxArea := 0
  for h1 : i in 0...(positions.size - 1) do
    let p1 := positions[i]
    for h2 : j in (i + 1)...positions.size do
      let p2 := positions[j]
      let x1 := min p1.x p2.x
      let y1 := min p1.y p2.y
      let x2 := max p1.x p2.x
      let y2 := max p1.y p2.y
      if h : x1 < x2 ∧ y1 < y2 then
        let rect : Rectangle := { x1, y1, x2, y2, h_x := h.1, h_y := h.2 }
        if isValidRect rect segments then
          maxArea := max maxArea (area p1 p2)
  return maxArea

#eval #[
    "7,1",
    "11,1",
    "11,7",
    "9,7",
    "9,5",
    "2,5",
    "2,3",
    "7,3",
  ] |> parse |> solve2

def main : IO Unit := do
  let stdin ← IO.getStdin
  let input ← stdin.lines
  let positions := parse input
  IO.println s!"{solve1 positions}"
  IO.println s!"{← (solve2 positions)}"
