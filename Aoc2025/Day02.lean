import Mathlib.Data.List.Defs
import Mathlib.Data.Nat.Log

instance : Repr (Std.Rco Nat) where
  reprPrec r _ := Std.Format.text s!"{r.lower}...<{r.upper}"

instance {α : Type _} [BEq α] : BEq (Std.Rco α) where
  beq a b := a.lower == b.lower && a.upper == b.upper

def splitRanges (r : Std.Rcc Nat) : List (Std.Rco Nat) :=
  let low := r.lower
  let high := r.upper

  let lowN := Nat.clog 10 low
  let highN := Nat.log 10 high
  let stop := high + 1 -- The output ranges are half-open

  let splitPoints := (lowN...=highN).toList.map (fun n => 10^n)
  let splitPoints := if splitPoints.head? == some low
    then splitPoints else low :: splitPoints
  let splitPoints := splitPoints.filter (· < stop) ++ [stop]
  List.map (fun (l, h) => Std.Rco.mk l h) (splitPoints.zip splitPoints.tail)

#guard splitRanges (10...=1337) == [10...<100, 100...<1000, 1000...<1338]
#guard splitRanges (42...=1337) == [42...<100, 100...<1000, 1000...<1338]
#guard splitRanges (42...=10000) == [42...<100, 100...<1000, 1000...<10000, 10000...<10001]

def findRepeatedTwice (r : Std.Rco Nat) : List Nat :=
  let n := Nat.log 10 r.lower
  if n % 2 == 0
  then []
  else
    let k := 10^((n + 1) / 2) + 1
    let l := r.lower / k + if r.lower % k == 0 then 0 else 1
    let r := r.upper / k
    List.map (· * k) (l...=r).toList

def findRepeated (r : Std.Rco Nat) : List Nat :=
  let n := 1 + Nat.log 10 r.lower
  (2...=n).toList
    |> List.filter (· ∣ n)
    |> List.map (fun repeats =>
      let len := n / repeats
      let k := (List.range repeats).foldl (fun acc _ => acc * 10^len + 1) 0
      let low := r.lower / k + if r.lower % k == 0 then 0 else 1
      let high := r.upper / k
      List.map (· * k) (low...=high).toList)
    |> List.flatten
    |> List.dedup

def solve1 (ranges : List (Std.Rcc Nat)) : Nat :=
  ranges
    |> List.map splitRanges
    |> List.map (fun rs => List.map findRepeatedTwice rs |> List.flatten |> List.sum)
    |> List.sum

def solve2 (ranges : List (Std.Rcc Nat)) : Nat :=
  ranges
    |> List.map splitRanges
    |> List.map (List.sum ∘ List.flatten ∘ List.map findRepeated)
    |> List.sum

def parse(input : String) : List (Std.Rcc Nat) :=
  input
    |> (·.splitOn ",") ∘ (·.replace Char.isWhitespace "")
    |> List.filterMap (fun s =>
      match s.splitOn "-" with
      | [a, b] => Std.Rcc.mk <$> a.toNat? <*> b.toNat?
      | _ => none)

#eval "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,
1698522-1698528,446443-446449,38593856-38593862,565653-565659,
824824821-824824827,2121212118-2121212124"
  |> parse
  |> λ x => (solve1 x, solve2 x)

def main : IO Unit := do
  let stdin ← IO.getStdin
  let rawInput ← stdin.readToEnd
  let input := parse rawInput
  IO.println s!"{solve1 input}"
  IO.println s!"{solve2 input}"
