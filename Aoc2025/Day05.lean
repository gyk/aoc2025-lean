structure Input where
  ranges : Array (Std.Rcc Nat)
  available : Array Nat

def mergeRanges (ranges : Array (Std.Rcc Nat)) : Array (Std.Rcc Nat) :=
  let sorted := ranges.qsort (λ r1 r2 =>
    Prod.lexLt (r1.lower, r1.upper)
               (r2.lower, r2.upper))
  sorted.foldl
    (init := #[])
    (fun merged r =>
      match merged.back? with
      | none => #[r]
      | some last =>
        if r.lower <= last.upper + 1 then
          let last' := Std.Rcc.mk last.lower (max last.upper r.upper)
          merged.set! (merged.size - 1) last'
        else
          merged.push r)

def Input.preprocessed : Input → Input
  | ⟨ranges, available⟩ => ⟨mergeRanges ranges, available.qsort (· < ·)⟩

def parseRanges (input : List String.Slice) : Array (Std.Rcc Nat) := Id.run do
  input
    |> List.filterMap (fun line =>
      match (line.trimAscii.split "-").toList with
      | [a, b] => Std.Rcc.mk <$> a.toNat? <*> b.toNat?
      | _ => none)
    |> List.toArray

def parseAvailable (input : List String.Slice) : Array Nat :=
  (input.filterMap (·.trimAscii.toNat?)).toArray

def parse (input : List String.Slice) : Input :=
  let (part1, part2) := input.span (fun line => !line.trimAscii.isEmpty)
  let ranges := parseRanges part1
  let available := parseAvailable part2.tail
  Input.mk ranges available

def solve1 (input : Input) : Nat :=
  let { ranges, available } := input
  let (_, count) :=
    ranges.foldl (init := (available.toList, 0)) (fun state r =>
      let (remaining, acc) := state
      let remaining := remaining.dropWhile (· < r.lower)
      let (hits, remaining) := remaining.span (· <= r.upper)
      (remaining, acc + hits.length))
  count

def solve2 (input : Input) : Nat :=
  let { ranges, available: _ } := input
  ranges.foldl (init := 0) (fun acc r => acc + r.upper - r.lower + 1)

def main : IO Unit := do
  let stdin ← IO.getStdin
  let rawInput ← stdin.readToEnd
  let input := (parse rawInput.lines.toList).preprocessed

  IO.println s!"{solve1 input}"
  IO.println s!"{solve2 input}"
