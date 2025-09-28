import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet
import Std.Data.HashMap
open Std

def findPos (mapLines : List String) (c : Char) : (Int × Int) :=
  (mapLines.zipIdx.filterMap fun (line, rowIdx) =>
    let pos := line.toList.zipIdx.find? fun (char, _) => char == c
    match pos with
    | some (_, colIdx) => some (Int.ofNat rowIdx, Int.ofNat colIdx)
    | none => none
  ).head!

partial def parseInput (ls : List String) : (Array (Array Int)) × (Int × Int) × (Int × Int) :=
  let startPos := findPos ls 'S'
  let endPos := findPos ls 'E'

  let mapArray := (ls.map fun line =>
    (line.toList.map fun char =>
      match char with
      | '#' => 1  -- wall
      | 'O' => 2  -- box
      | '@' | '.' => 0  -- empty
      | _ => 0
    ).toArray
  ).toArray
  (mapArray, startPos, endPos)

def printMap (map : Array (Array Int)) (startPos : Int × Int) (endPos : Int × Int) : IO Unit := do
  for (row, rowIdx) in map.zipIdx do
    let mut line := ""
    for (cell, colIdx) in row.zipIdx do
      let char := if (Int.ofNat rowIdx, Int.ofNat colIdx) == startPos then 'S'
      else if (Int.ofNat rowIdx, Int.ofNat colIdx) == endPos then 'E'
      else match cell with
        | 0 => '.'  -- empty
        | 1 => '#'  -- wall
        | _ => '?'  -- unknown
      line := line ++ char.toString
    IO.println line

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨map, startPos, endPos⟩ := parseInput ls

    let dir := [(-1, 0), (0, 1), (1, 0), (0, -1)]  -- up, right, down, left
    let rows := map.size
    let cols := map[0]!.size
    let bigNum := 10^12
    let mut distances : Array (Array (Array Int)) := #[]

    for _ in [0:4] do
      let mut dirArray : Array (Array Int) := #[]
      for _ in [0:rows] do
        let mut rowArray : Array Int := #[]
        for _ in [0:cols] do
          rowArray := rowArray.push bigNum
        dirArray := dirArray.push rowArray
      distances := distances.push dirArray

    distances := distances.modify 1 (·.modify startPos.1.natAbs (·.set! startPos.2.natAbs 0))

    let mut toVisit : List (Int × Int × Int × Int) := [(0, startPos.1, startPos.2, 1)]  -- (distance, row, col, direction)
    let mut visited : HashSet (Int × Int × Int) := HashSet.emptyWithCapacity

    while !toVisit.isEmpty do
      let mut minIdx := 0
      let mut minDist := toVisit[0]!.1
      for i in [1:toVisit.length] do
        if toVisit[i]!.1 < minDist then
          minDist := toVisit[i]!.1
          minIdx := i

      let (currentDist, currentRow, currentCol, currentDir) := toVisit[minIdx]!
      toVisit := toVisit.eraseIdx minIdx

      let state := (currentRow, currentCol, currentDir)
      if visited.contains state then continue
      visited := visited.insert state

      let newRow := currentRow + dir[currentDir.natAbs]!.1
      let newCol := currentCol + dir[currentDir.natAbs]!.2
      if newRow >= 0 && newRow < Int.ofNat rows && newCol >= 0 && newCol < Int.ofNat cols then
        if map[newRow.natAbs]![newCol.natAbs]! != 1 then  -- not a wall
          let newDist := currentDist + 1
          let forwardState := (newRow, newCol, currentDir)
          if !visited.contains forwardState && newDist < distances[currentDir.natAbs]![newRow.natAbs]![newCol.natAbs]! then
            distances := distances.modify currentDir.natAbs (·.modify newRow.natAbs (·.set! newCol.natAbs newDist))
            toVisit := (newDist, newRow, newCol, currentDir) :: toVisit

      for turnDelta in [-1, 1] do
        let newDir := (currentDir + turnDelta + 4) % 4
        let newDist := currentDist + 1000
        let turnState := (currentRow, currentCol, newDir)
        if !visited.contains turnState && newDist < distances[newDir.natAbs]![currentRow.natAbs]![currentCol.natAbs]! then
          distances := distances.modify newDir.natAbs (·.modify currentRow.natAbs (·.set! currentCol.natAbs newDist))
          toVisit := (newDist, currentRow, currentCol, newDir) :: toVisit

    let mut minEndDist := bigNum
    for dirIdx in [0:4] do
      let endDist := distances[dirIdx]![endPos.1.natAbs]![endPos.2.natAbs]!
      if endDist < minEndDist then
        minEndDist := endDist

    IO.println s!"Result_1={minEndDist}"

    let mut optimalEndStates : List (Int × Int × Int) := []
    for dirIdx in [0:4] do
      let endDist := distances[dirIdx]![endPos.1.natAbs]![endPos.2.natAbs]!
      if endDist == minEndDist then
        optimalEndStates := (endPos.1, endPos.2, dirIdx) :: optimalEndStates

    let mut optimalCells : HashSet (Int × Int) := HashSet.emptyWithCapacity 10000
    let mut toCheck : List (Int × Int × Int) := optimalEndStates
    let mut visitedBackward : HashSet (Int × Int × Int) := HashSet.emptyWithCapacity 1000

    while !toCheck.isEmpty do
      let (currentRow, currentCol, currentDir) := toCheck.head!
      toCheck := toCheck.tail!

      let state := (currentRow, currentCol, currentDir)
      if visitedBackward.contains state then continue
      visitedBackward := visitedBackward.insert state
      optimalCells := optimalCells.insert (currentRow, currentCol)

      let currentDist := distances[currentDir.natAbs]![currentRow.natAbs]![currentCol.natAbs]!

      let prevRow := currentRow - dir[currentDir.natAbs]!.1
      let prevCol := currentCol - dir[currentDir.natAbs]!.2
      if prevRow >= 0 && prevRow < Int.ofNat rows && prevCol >= 0 && prevCol < Int.ofNat cols then
        if map[prevRow.natAbs]![prevCol.natAbs]! != 1 then
          let prevDist := distances[currentDir.natAbs]![prevRow.natAbs]![prevCol.natAbs]!
          if prevDist + 1 == currentDist then
            toCheck := (prevRow, prevCol, currentDir) :: toCheck

      for turnDelta in [-1, 1] do
        let prevDir := (currentDir - turnDelta + 4) % 4
        let prevDist := distances[prevDir.natAbs]![currentRow.natAbs]![currentCol.natAbs]!
        if prevDist + 1000 == currentDist then
          toCheck := (currentRow, currentCol, prevDir) :: toCheck

    let result2 := optimalCells.size
    IO.println s!"Result_2={result2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day16 <input-file-path>"
    return 1
