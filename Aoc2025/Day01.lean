import Mathlib.Data.ZMod.Basic

structure Position where
  val : ZMod 100
deriving Repr, DecidableEq

instance : Inhabited Position := ⟨⟨50⟩⟩

def Position.toNat (pos : Position): Nat := ZMod.val pos.val

inductive Rotation where
  | Left : Nat → Rotation
  | Right : Nat → Rotation
deriving Inhabited, Repr

def Rotation.toInt (r : Rotation): Int :=
  match r with
  | .Left d => -d
  | .Right d => d

def Position.rotate (p : Position) : Rotation → Position
  | .Left d  => ⟨p.val - d⟩
  | .Right d => ⟨p.val + d⟩

instance : ToString Rotation := ⟨reprStr⟩

instance : HAdd Position Rotation Position := ⟨Position.rotate⟩

def parseRotation (line : String) : Option Rotation :=
  let dir := line.front?
  let rest := line.drop 1
  match dir with
  | some 'L' => Rotation.Left <$> rest.toNat?
  | some 'R' => Rotation.Right <$> rest.toNat?
  | _ => none

def solve1 (lines : Array String) : Nat :=
  let parse! := Option.get! ∘ parseRotation
  let positions := lines.scanl (λ acc x => acc + parse! x) (default : Position)
  Array.count ⟨0⟩ positions

def solve2 (lines : Array String) : Nat :=
  let rotations := lines.filterMap parseRotation
  let (count, _) := rotations.foldl
    (fun (acc, pos) x =>
      -- `Int.div` uses Euclidean division
      let zeroes := match x with
        | .Right d => (pos.toNat + d) / 100
        | .Left d => ((-pos.val).toNat + d) / 100
      (acc + zeroes, pos + x))
    (0, (default : Position))
  count

def main : IO Unit := do
  let stdin ← IO.getStdin
  let lines ← stdin.lines
  IO.println s!"{solve1 lines}"
  IO.println s!"{solve2 lines}"
