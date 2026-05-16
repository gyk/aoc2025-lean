inductive Operator where
  | Add
  | Mul
  | Noop

instance : Inhabited Operator := ⟨Operator.Noop⟩

def parseOperators (line : String) : Array Operator :=
  let expressios := line.split (·.isWhitespace) |>.filter (!·.isEmpty)
  let operators := expressios.map (λ s : String.Slice =>
    if s == "+" then Operator.Add
    else if s == "*" then Operator.Mul
    else Operator.Noop)
  operators.toArray

def parse1(lines : Array String) : Array (Array Nat) × Array Operator :=
  let operators := parseOperators lines.back!
  let operands := lines.pop.filterMap (fun line =>
    let expressions := line.split (·.isWhitespace) |>.filter (!·.isEmpty)
    (expressions.map (·.toNat!)).toArray)

  (operands, operators)

def solve1 (expressions : Array (Array Nat) × Array Operator) : Nat :=
  let (operands, operators) := expressions
  let nColumns := operators.size
  (0...=(nColumns - 1)).toList.foldl (init := 0) (fun acc c =>
    let (op, id) := match operators[c]! with
      | Operator.Add => ((· + ·), 0)
      | Operator.Mul => ((· * ·), 1)
      | Operator.Noop => panic! "unexpected operator"
    acc + (0...operands.size).toList.foldl (init := id) (fun acc r =>
      op acc operands[r]![c]!))

def parse2(lines : Array String) : Option (Array Operator × Array (Array Nat)) := do
  let operatorLine ← lines.back?
  let operators := parseOperators operatorLine
  let operandLines := lines.pop.map (λ line => line.chars.toArray)

  let numberList := (List.range operatorLine.length).map (λ c =>
    (List.range operandLines.size).foldl (init := none) (λ acc r =>
      let ch := operandLines[r]![c]!
      if ch.isDigit then
        some <| (acc.getD 0) * 10 + ch.toNat - '0'.toNat
      else acc))

  let chunks := numberList.splitOn none
    |> List.map (λ l => (l.filterMap id).toArray)
    |> List.toArray

  some (operators, chunks)

def solve2 (expressions : Array Operator × Array (Array Nat)) : Nat :=
  let (operators, operands) := expressions
  let res := Array.zipWith
    (λ operator operands =>
      let (op, id) := match operator with
        | Operator.Add => ((· + ·), 0)
        | Operator.Mul => ((· * ·), 1)
        | Operator.Noop => panic! "unexpected operator"
      operands.foldl (init := id) (fun acc r =>
        op acc r))
    operators
    operands
  res.sum


def main : IO Unit := do
  let stdin ← IO.getStdin
  let lines ← stdin.lines
  let input1 := parse1 lines
  IO.println s!"{solve1 input1}"

  -- For Part 2, beware of editor's auto-trimming of trailing whitespace in the input file.
  let input2 := parse2 lines
  IO.println s!"{solve2 input2.get!}"
