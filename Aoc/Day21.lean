import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashMap


partial def parseInput (ls : List String) : List ((List Char) × Int) :=
  ls.filterMap fun line =>
    if line.trim.isEmpty then none
    else
      let chars := line.trim.toList
      let firstThree := line.trim.take 3
      match firstThree.toInt? with
      | some num => some (chars, num)
      | none => none

def largeKeypadChars := ['0', '1', '2', '3', '4', '5', '6', '7', '8', '9', 'A']
def smallKeypadChars := ['^', 'v', '<', '>', 'A']

def charToPos (c : Char) (isLarge : Bool) : Option (Int × Int) :=
  if isLarge then
    match c with
    | '7' => some (0, 0) | '8' => some (0, 1) | '9' => some (0, 2)
    | '4' => some (1, 0) | '5' => some (1, 1) | '6' => some (1, 2)
    | '1' => some (2, 0) | '2' => some (2, 1) | '3' => some (2, 2)
    | '0' => some (3, 1) | 'A' => some (3, 2)
    | _ => none
  else
    match c with
    | '^' => some (0, 1) | 'A' => some (0, 2)
    | '<' => some (1, 0) | 'v' => some (1, 1) | '>' => some (1, 2)
    | _ => none

def posToChar (pos : Int × Int) (isLarge : Bool) : Option Char :=
  if isLarge then
    match pos with
    | (0, 0) => some '7' | (0, 1) => some '8' | (0, 2) => some '9'
    | (1, 0) => some '4' | (1, 1) => some '5' | (1, 2) => some '6'
    | (2, 0) => some '1' | (2, 1) => some '2' | (2, 2) => some '3'
    | (3, 1) => some '0' | (3, 2) => some 'A'
    | _ => none
  else
    match pos with
    | (0, 1) => some '^' | (0, 2) => some 'A'
    | (1, 0) => some '<' | (1, 1) => some 'v' | (1, 2) => some '>'
    | _ => none

def manhattanDistance (c1 c2 : Char) (isLarge : Bool) : Int :=
  match charToPos c1 isLarge, charToPos c2 isLarge with
  | some (r1, c1), some (r2, c2) => (r1 - r2).natAbs + (c1 - c2).natAbs
  | _, _ => 0

/-
+---+---+---+
| 7 | 8 | 9 |
+---+---+---+
| 4 | 5 | 6 |
+---+---+---+
| 1 | 2 | 3 |
+---+---+---+
    | 0 | A |
    +---+---+
-/
def transitionLarge (curr : Char) (dir : Char) : Char :=
  match charToPos curr true with
  | none => 'x'
  | some (row, col) =>
    let newPos := match dir with
      | '^' => (row - 1, col)
      | 'v' => (row + 1, col)
      | '<' => (row, col - 1)
      | '>' => (row, col + 1)
      | _ => (-1, -1)
    match posToChar newPos true with
    | some c => c
    | none => 'x'

/-
    +---+---+
    | ^ | A |
+---+---+---+
| < | v | > |
+---+---+---+
-/
def transitionSmall (curr : Char) (dir : Char) : Char :=
  match charToPos curr false with
  | none => 'x'
  | some (row, col) =>
    let newPos := match dir with
      | '^' => (row - 1, col)
      | 'v' => (row + 1, col)
      | '<' => (row, col - 1)
      | '>' => (row, col + 1)
      | _ => (-1, -1)
    match posToChar newPos false with
    | some c => c
    | none => 'x'

def isValid (curr : Char × Char × Char) : Bool :=
  let (a, b, c) := curr
  a != 'x' && b != 'x' && c != 'x'

def transition (curr : Char × Char × Char) (dirOrA : Char) : Char × Char × Char :=
  let (a, b, c) := curr
  if dirOrA = 'A' then
    let dirOrA_2 := a
    if dirOrA_2 = 'A' then
      let dirOrA_3 := b
      if dirOrA_3 = 'A' then
        (a, b, c)
      else
        (a, b, transitionLarge c dirOrA_3)
    else
      (a, transitionSmall b dirOrA_2, c)
  else
    (transitionSmall a dirOrA, b, c)


def getAllShortestPaths (start : Char) (target : Char) (isLarge : Bool) : List (List Char) :=
  if start = target then
    [[]]
  else
    match charToPos start isLarge, charToPos target isLarge with
    | some (sr, sc), some (tr, tc) =>
      let dr := tr - sr
      let dc := tc - sc
      let vertMoves := if dr > 0 then List.replicate dr.natAbs 'v' else List.replicate (-dr).natAbs '^'
      let horizMoves := if dc > 0 then List.replicate dc.natAbs '>' else List.replicate (-dc).natAbs '<'

      let rec interleave (list1 : List Char) (list2 : List Char) : List (List Char) :=
        match list1, list2 with
        | [], [] => [[]]
        | [], l2 => [l2]
        | l1, [] => [l1]
        | h1 :: t1, h2 :: t2 =>
          let withFirst := interleave t1 (h2 :: t2) |>.map (h1 :: ·)
          let withSecond := interleave (h1 :: t1) t2 |>.map (h2 :: ·)
          withFirst ++ withSecond

      let allPaths := if vertMoves.isEmpty then [horizMoves]
                     else if horizMoves.isEmpty then [vertMoves]
                     else interleave vertMoves horizMoves
      allPaths.filter fun path =>
        let rec isValidPath (currPos : Int × Int) (remaining : List Char) : Bool :=
          match remaining with
          | [] => true
          | dir :: rest =>
            let newPos := match dir with
              | '^' => (currPos.1 - 1, currPos.2)
              | 'v' => (currPos.1 + 1, currPos.2)
              | '<' => (currPos.1, currPos.2 - 1)
              | '>' => (currPos.1, currPos.2 + 1)
              | _ => currPos
            match posToChar newPos isLarge with
            | some _ => isValidPath newPos rest
            | none => false
        isValidPath (sr, sc) path
    | _, _ => []


def initializeCostMaps (d : Nat) : IO (Array (Std.HashMap (Char × Char) Int)) := do
  let mut layer0Map : Std.HashMap (Char × Char) Int := Std.HashMap.emptyWithCapacity 25
  for c1 in smallKeypadChars do
    for c2 in smallKeypadChars do
      layer0Map := layer0Map.insert (c1, c2) (manhattanDistance c1 c2 false + 1)

  let mut costMaps := Array.mkEmpty d
  costMaps := costMaps.push layer0Map

  for _ in [1:d] do
    let mut layerMap : Std.HashMap (Char × Char) Int := Std.HashMap.emptyWithCapacity 25
    for c1 in smallKeypadChars do
      for c2 in smallKeypadChars do
        layerMap := layerMap.insert (c1, c2) 0
    costMaps := costMaps.push layerMap

  return costMaps

def calculateNextLayer (costMaps : Array (Std.HashMap (Char × Char) Int)) (k : Nat) : IO (Std.HashMap (Char × Char) Int) := do
  let mut nextLayerMap : Std.HashMap (Char × Char) Int := Std.HashMap.emptyWithCapacity 25

  for s in smallKeypadChars do
    for e in smallKeypadChars do
      if s = e then
        nextLayerMap := nextLayerMap.insert (s, e) 1
      else
        let allPaths := getAllShortestPaths s e false
        let mut minCost : Int := 100 ^ 100

        for path in allPaths do
          let mut pathCost : Int := 0
          let mut current := 'A'

          for move in path do
            let layerMap := costMaps[k]!
            match layerMap[(current, move)]? with
            | some cost => pathCost := pathCost + cost
            | none => pathCost := 100 ^ 100
            current := move

          let layerMap := costMaps[k]!
          match layerMap[(current, 'A')]? with
          | some cost => pathCost := pathCost + cost
          | none => pathCost := 100 ^ 100

          -- Add the final press
          pathCost := pathCost

          if pathCost < minCost then
            minCost := pathCost

        if minCost < 100 ^ 100 then
          nextLayerMap := nextLayerMap.insert (s, e) minCost
        else
          nextLayerMap := nextLayerMap.insert (s, e) (100 ^ 100)

  return nextLayerMap

def computeAllLayers (d : Nat) : IO (Array (Std.HashMap (Char × Char) Int)) := do
  let mut costMaps ← initializeCostMaps d

  for k in [0:d-1] do
    let nextLayer ← calculateNextLayer costMaps k
    costMaps := costMaps.set! (k+1) nextLayer

  return costMaps

def calculateTransitionCost (start : Char) (target : Char) (finalLayer : Std.HashMap (Char × Char) Int) : IO Int := do
  if start = target then
    return 1
  else
    let allPaths := getAllShortestPaths start target true
    let mut minCost : Int := 100 ^ 100

    for path in allPaths do
      let mut pathCost : Int := 0
      let mut current := 'A'

      for move in path do
        match finalLayer[(current, move)]? with
        | some cost => pathCost := pathCost + cost
        | none => pathCost := 100 ^ 100
        current := move

      match finalLayer[(current, 'A')]? with
      | some cost => pathCost := pathCost + cost
      | none => pathCost := 100 ^ 100

      if pathCost < minCost then
        minCost := pathCost

    return minCost

def calculateComplexity (problems : List ((List Char) × Int)) (d : Nat) : IO Int := do
  let costMaps ← computeAllLayers d
  let finalLayer := costMaps[d-1]!
  let mut result := 0

  for (l, num) in problems do
    let mut steps : Int := 0
    let mut curr := 'A'

    for c in l do
      let dist ← calculateTransitionCost curr c finalLayer
      steps := steps + dist
      curr := c

    result := result + steps * num
  return result

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let problems := parseInput ls
    let res_1 ← calculateComplexity problems 2
    let res_2 ← calculateComplexity problems 25
    IO.println s!"Result_1={res_1}"
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day21 <input-file-path>"
    return 1
