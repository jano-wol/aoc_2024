import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet
open Std

def readInput (ls : List String) : List (List Char) × Int × Int :=
  let x := ls.length
  let y := ls[0]!.length
  let l := ls.map fun row =>
             row.data.map fun c =>
               c
  ⟨l, x, y⟩

def printTable (table : List (List Char)) : IO Unit := do
  for row in table do
    let rowStr := " ".intercalate (row.map toString)
    IO.println rowStr

def getNeighbors (x y : Int) (maxX maxY : Int) : List (Int × Int) :=
  let directions := [(-1, 0), (1, 0), (0, -1), (0, 1)]
  directions.filterMap fun (dx, dy) =>
    let newX := x + dx
    let newY := y + dy
    if newX >= 0 && newX < maxX && newY >= 0 && newY < maxY then
      some (newX, newY)
    else
      none

def getChar (grid : List (List Char)) (x y : Int) : Option Char :=
  grid[x.toNat]?.bind fun row => row[y.toNat]?

partial def dfsRegion (grid : List (List Char)) (startX startY : Int) (maxX maxY : Int)
              (visited : HashSet (Int × Int)) (targetChar : Char) :
              HashSet (Int × Int) × List (Int × Int) :=
  let rec loop (stack : List (Int × Int)) (visited : HashSet (Int × Int)) (region : List (Int × Int)) :
              HashSet (Int × Int) × List (Int × Int) :=
    match stack with
    | [] => (visited, region)
    | (x, y) :: rest =>
      if visited.contains (x, y) then
        loop rest visited region
      else
        let newVisited := visited.insert (x, y)
        let newRegion := (x, y) :: region
        let neighbors := getNeighbors x y maxX maxY
        let validNeighbors := neighbors.filter fun (nx, ny) =>
          match getChar grid nx ny with
          | some char => char == targetChar && !newVisited.contains (nx, ny)
          | none => false
        loop (validNeighbors ++ rest) newVisited newRegion
  loop [(startX, startY)] visited []

def findRegions (grid : List (List Char)) (maxX maxY : Int) : List (Char × List (Int × Int)) :=
  let allPositions := List.range maxX.toNat |>.flatMap fun x =>
    List.range maxY.toNat |>.map fun y => (Int.ofNat x, Int.ofNat y)
  let rec processPositions (positions : List (Int × Int)) (visited : HashSet (Int × Int))
                          (regions : List (Char × List (Int × Int))) : List (Char × List (Int × Int)) :=
    match positions with
    | [] => regions
    | (x, y) :: rest =>
      if visited.contains (x, y) then
        processPositions rest visited regions
      else
        match getChar grid x y with
        | some char =>
          let (newVisited, regionCells) := dfsRegion grid x y maxX maxY visited char
          let newRegion := (char, regionCells)
          processPositions rest newVisited (newRegion :: regions)
        | none => processPositions rest visited regions
  processPositions allPositions HashSet.emptyWithCapacity []

def calculatePerimeter (grid : List (List Char)) (region : List (Int × Int)) (targetChar : Char) (maxX maxY : Int) : Int :=
  region.foldl (fun acc (x, y) =>
    let allDirections := [(-1, 0), (1, 0), (0, -1), (0, 1)]
    let perimeterSides := allDirections.foldl (fun sideCount (dx, dy) =>
      let nx := x + dx
      let ny := y + dy
      if nx < 0 || nx >= maxX || ny < 0 || ny >= maxY then
        sideCount + 1
      else
        match getChar grid nx ny with
        | some char => if char != targetChar then sideCount + 1 else sideCount
        | none => sideCount + 1
    ) 0
    acc + perimeterSides
  ) 0

def countSegments (positions : List Nat) : Int :=
  match positions with
  | [] => 0
  | [_] => 1
  | first :: rest =>
    let (segments, _) := rest.foldl (fun (count, lastPos) pos =>
      if pos == lastPos + 1 then (count, pos)
      else (count + 1, pos)
    ) (1, first)
    segments

def calculatePerimeter2 (region : List (Int × Int)) (maxX maxY : Int) : Int :=
  let regionSet := HashSet.ofList region

  let northSides := List.range maxX.toNat |>.map fun row =>
    let rowInt := Int.ofNat row
    let northSegments := List.range maxY.toNat |>.filter fun col =>
      let colInt := Int.ofNat col
      let currentInRegion := regionSet.contains (rowInt, colInt)
      let northNeighborInRegion :=
        if rowInt > 0 then regionSet.contains (rowInt - 1, colInt) else false
      currentInRegion && !northNeighborInRegion
    countSegments northSegments

  let southSides := List.range maxX.toNat |>.map fun row =>
    let rowInt := Int.ofNat row
    let southSegments := List.range maxY.toNat |>.filter fun col =>
      let colInt := Int.ofNat col
      let currentInRegion := regionSet.contains (rowInt, colInt)
      let southNeighborInRegion :=
        if rowInt < maxX - 1 then regionSet.contains (rowInt + 1, colInt) else false
      currentInRegion && !southNeighborInRegion
    countSegments southSegments

  let westSides := List.range maxY.toNat |>.map fun col =>
    let colInt := Int.ofNat col
    let westSegments := List.range maxX.toNat |>.filter fun row =>
      let rowInt := Int.ofNat row
      let currentInRegion := regionSet.contains (rowInt, colInt)
      let westNeighborInRegion :=
        if colInt > 0 then regionSet.contains (rowInt, colInt - 1) else false
      currentInRegion && !westNeighborInRegion
    countSegments westSegments

  let eastSides := List.range maxY.toNat |>.map fun col =>
    let colInt := Int.ofNat col
    let eastSegments := List.range maxX.toNat |>.filter fun row =>
      let rowInt := Int.ofNat row
      let currentInRegion := regionSet.contains (rowInt, colInt)
      let eastNeighborInRegion :=
        if colInt < maxY - 1 then regionSet.contains (rowInt, colInt + 1) else false
      currentInRegion && !eastNeighborInRegion
    countSegments eastSegments

  northSides.sum + southSides.sum + westSides.sum + eastSides.sum

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨map, x_s, y_s⟩ := readInput ls
    let regions := findRegions map x_s y_s
    let mut totalCost1 := 0
    let mut totalCost2 := 0
    for ((char, coords), _) in regions.zipIdx do
      let area := coords.length
      let perimeter1 := calculatePerimeter map coords char x_s y_s
      let perimeter2 := calculatePerimeter2 coords x_s y_s
      let cost1 := area * perimeter1
      let cost2 := area * perimeter2
      totalCost1 := totalCost1 + cost1
      totalCost2 := totalCost2 + cost2
    IO.println s!"Result_1={totalCost1}"
    IO.println s!"Result_2={totalCost2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day12 <input-file-path>"
    return 1
