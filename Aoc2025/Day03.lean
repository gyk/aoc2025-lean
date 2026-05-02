def Subarray.getMaxIdx? (as : Subarray Nat) : Option (Nat × Nat) :=
  if h : as.size = 0 then none
  else
    let (maxVal, maxIdx, _) := as.foldl (init := (as[0], 0, 0)) λ (m, mIdx, i) x =>
      let i' := i + 1
      if x > m then (x, i, i') else (m, mIdx, i')
    some (maxVal, maxIdx)

def findLargest2 (bank : Array Nat) : Option Nat :=
  if bank.size < 2
  then none
  else
    let butLast := bank[0:bank.size - 1]
    let (max1, i1) := butLast.getMaxIdx?.get!

    let rest := bank[i1 + 1:]
    let (max2, _) := rest.getMaxIdx?.get!

    some <| max1 * 10 + max2

def findLargestK (bank : Subarray Nat) : Nat → Option (List Nat)
  | 0 => some []
  | n + 1 => do
      let rest := bank[0:bank.size - n]
      let (max1, i1) ← rest.getMaxIdx?
      let next := bank[i1 + 1:]
      let xs ← findLargestK next n
      pure (max1 :: xs)

def findLargest12 (bank : Array Nat) : Option Nat := do
  let xs ← findLargestK bank.toSubarray 12
  some <| xs.foldl (init := 0) (λ acc x => acc * 10 + x)


def solve1 (batteries : List (Array Nat)) : Nat :=
  List.filterMap findLargest2 batteries |> List.sum

def solve2 (batteries : List (Array Nat)) : Nat :=
  List.filterMap findLargest12 batteries |> List.sum

def parse (input : String) : List (Array Nat) :=
  input.splitOn "\n"
  |> List.map (λ line =>
    line.foldl (init := #[]) (λ acc c =>
      if c.isDigit then acc.push (c.toNat - '0'.toNat) else acc))
  |> List.filter (!·.isEmpty)

#eval "987654321111111
811111111111119
234234234234278
818181911112111" |> parse |> solve2


def main : IO Unit := do
  let stdin ← IO.getStdin
  let rawInput ← stdin.readToEnd
  let input := parse rawInput
  IO.println s!"{solve1 input}"
  IO.println s!"{solve2 input}"
