import Std.Data.HashMap
import Std.Data.HashSet

structure Coord where
  x : Int
  y : Int
  z : Int
deriving Repr

instance : Inhabited Coord := ⟨⟨0, 0, 0⟩⟩

def dist2 (a b : Coord) : Int :=
  (a.x - b.x) ^ 2 + (a.y - b.y) ^ 2 + (a.z - b.z) ^ 2


structure DisjointSet where
  parents : Array Nat
  ranks : Array Nat

namespace DisjointSet
  def of (n : Nat) : DisjointSet :=
    { parents := Array.ofFn (n := n) (fun i => i)
    , ranks := Array.replicate n 0 }

  -- `find` with path compression (halving)
  partial def find (ds : DisjointSet) (x : Nat) : DisjointSet × Nat := Id.run do
    let mut x := x
    let mut ds := ds
    while ds.parents[x]! != x do
      let p := ds.parents[x]!
      let gp := ds.parents[p]!
      -- dbgTraceIfShared shows there is no sharing here
      ds := { ds with parents := ds.parents.set! x gp }
      x := gp
    (ds, x)

  def union (ds : DisjointSet) (x y : Nat) : DisjointSet :=
    let (ds, rootX) := ds.find x
    let (ds, rootY) := ds.find y
    if rootX == rootY then
      ds
    else
      let ⟨parents, ranks⟩ := ds
      let rankX := ds.ranks[rootX]!
      let rankY := ds.ranks[rootY]!
      let (rootX, rootY) := if rankX >= rankY then (rootX, rootY) else (rootY, rootX)
      let rank' := if rankX == rankY then rankX + 1 else max rankX rankY
      let parents := parents.set! rootY rootX
      let ranks := ranks.set! rootX rank'
      ⟨parents, ranks⟩

  def isConnected (ds : DisjointSet) (x y : Nat) : DisjointSet × Bool :=
    let (ds, rootX) := ds.find x
    let (ds, rootY) := ds.find y
    (ds, rootX == rootY)

  /-- Extract non-trivial sets from the disjoint set, sorted by size descendingly -/
  def extactNonTrivialSets (ds : DisjointSet) : DisjointSet × Array (Std.HashSet Nat) := Id.run do
    let mut ds := ds
    let mut setMap : Std.HashMap Nat (Std.HashSet Nat) := ∅
    let n := ds.parents.size
    for i in 0...n do
      let (ds', root) := ds.find i
      ds := ds'
      setMap := setMap.alter root <| λ
        | none => ({i} : Std.HashSet _)
        | some s => s.insert i

    let nonTrivial := setMap.valuesIter.filter (fun s => s.size > 1) |>.toArray
    (ds, nonTrivial.qsort (fun s1 s2 => s1.size >= s2.size))
end DisjointSet


def parse (input : Array String) : Array Coord :=
  input.filterMap (λ line => show Option _ from do
    let parts := line.split "," |>.toArray
    match parts with
    | #[x, y, z] =>
      let x := ← x.toNat?
      let y := ← y.toNat?
      let z := ← z.toNat?
      pure { x, y, z }
    | _ => none)

structure Edge where
  a : Nat
  b : Nat
  d2 : Int

/-- Get all edges, sorted by distance squared ascendingly -/
def getEdges (coords : Array Coord) : Array Edge := Id.run do
  let mut edges := #[]
  for h1 : i in 0...(coords.size - 1) do
    let c1 := coords[i]
    for h2 : j in (i + 1)...coords.size do
      let c2 := coords[j]
      let d2 := dist2 c1 c2
      edges := edges.push { a := i, b := j, d2 }
  edges.qsort (fun e1 e2 => e1.d2 <= e2.d2)

def solve1 (edges : Array Edge) : Int := Id.run do
  let mut ds := DisjointSet.of 1000
  for edge in Array.take edges 1000 do
    ds := ds.union edge.a edge.b
  let (_, nonTrivial) := ds.extactNonTrivialSets
  let res : Int := nonTrivial |>.take 3 |>.foldl (init := 1) (λ acc s => acc * s.size)
  res

def solve2 (coords : Array Coord) (edges : Array Edge) : Int := Id.run do
  let mut ds := DisjointSet.of coords.size
  let mut nRemaining := coords.size - 1
  for edge in edges do
    let (ds', isConnected) := ds.isConnected edge.a edge.b
    ds := ds'
    if not isConnected then
      ds := ds.union edge.a edge.b
      nRemaining := nRemaining - 1
    if nRemaining == 0 then
      return coords[edge.a]!.x * coords[edge.b]!.x

  let (_, nonTrivial) := ds.extactNonTrivialSets
  let res : Int := nonTrivial |>.take 3 |>.foldl (init := 1) (λ acc s => acc * s.size)
  res

#eval let coords := parse #[
  "162,817,812",
  "57,618,57",
  "906,360,560",
  "592,479,940",
  "352,342,300",
  "466,668,158",
  "542,29,236",
  "431,825,988",
  "739,650,466",
  "52,470,668",
  "216,146,977",
  "819,987,18",
  "117,168,530",
  "805,96,715",
  "346,949,466",
  "970,615,88",
  "941,993,340",
  "862,61,35",
  "984,92,344",
  "425,690,689",
]
let edges := getEdges coords
solve2 coords edges

def main : IO Unit := do
  let stdin ← IO.getStdin
  let input ← stdin.lines
  let coords := parse input
  let edges := getEdges coords

  IO.println s!"{solve1 edges}"
  IO.println s!"{solve2 coords edges}"
