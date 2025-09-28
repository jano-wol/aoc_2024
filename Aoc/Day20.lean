import Aoc.Lib.Algorithm
import Aoc.Lib.IO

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
      | '.' | 'S' | 'E' => 0  -- empty, start, end
      | _ => 0
    ).toArray
  ).toArray
  (mapArray, startPos, endPos)


partial def bfsDistances (map : Array (Array Int)) (startPos : Int × Int) : Array (Array Int) :=
  let rows := map.size
  let cols := if rows > 0 then map[0]!.size else 0
  if rows = 0 || cols = 0 then #[]
  else
    let distances := Array.replicate rows (Array.replicate cols (1000000 : Int))
    let visited := Array.replicate rows (Array.replicate cols false)
    let queue := [(startPos, (0 : Int))]
    let directions := [(0, 1), (1, 0), (0, -1), (-1, 0)]

    let rec search (queue : List ((Int × Int) × Int)) (visited : Array (Array Bool)) (distances : Array (Array Int)) : Array (Array Int) :=
      match queue with
      | [] => distances
      | ((pos, dist) :: rest) =>
        let (row, col) := pos
        if row < 0 || row >= Int.ofNat rows || col < 0 || col >= Int.ofNat cols then
          search rest visited distances
        else if map[row.toNat]![col.toNat]! = 1 then  -- wall
          search rest visited distances
        else if visited[row.toNat]![col.toNat]! then  -- already visited
          search rest visited distances
        else
          let newVisited := visited.modify row.toNat fun rowArray =>
            rowArray.set! col.toNat true
          let newDistances := distances.modify row.toNat fun rowArray =>
            rowArray.set! col.toNat dist
          let neighbors := directions.map fun (dr, dc) => ((row + dr, col + dc), dist + 1)
          search (rest ++ neighbors) newVisited newDistances

    search queue visited distances

def generateDiamond (d : Int) : List (Int × Int) :=
  List.flatten $ List.range (2 * d.toNat + 1) |>.map fun rowIdx =>
    let row := Int.ofNat rowIdx - d
    List.range (2 * d.toNat + 1) |>.filterMap fun colIdx =>
      let col := Int.ofNat colIdx - d
      if (row.natAbs + col.natAbs) <= d.toNat then
        some (row, col)
      else
        none

def countShortcuts (map : Array (Array Int)) (distFromS : Array (Array Int)) (distFromE : Array (Array Int)) (diamond : List (Int × Int)) (originalDistance : Int) (minSavings : Int) : Int :=
  let rows := map.size
  let cols := if rows > 0 then map[0]!.size else 0

  List.range rows |>.foldl (fun acc rowIdx =>
    List.range cols |>.foldl (fun acc2 colIdx =>
      let row := Int.ofNat rowIdx
      let col := Int.ofNat colIdx
      let distToS := distFromS[rowIdx]![colIdx]!
      if distToS != 1000000 then
        diamond.foldl (fun acc3 (dr, dc) =>
          let newRow := row + dr
          let newCol := col + dc
          if newRow >= 0 && newRow < Int.ofNat rows && newCol >= 0 && newCol < Int.ofNat cols then
            let distToE := distFromE[newRow.toNat]![newCol.toNat]!
            if distToE != 1000000 then
              let diamondDist := dr.natAbs + dc.natAbs
              let totalDist := distToS + Int.ofNat diamondDist + distToE
              let savings := originalDistance - totalDist
              if savings >= minSavings then
                acc3 + 1
              else
                acc3
            else
              acc3
          else
            acc3
        ) acc2
      else
        acc2
    ) acc
  ) 0

def printMap (map : Array (Array Int)) (startPos : Int × Int) (endPos : Int × Int) : IO Unit := do
  for (row, rowIdx) in map.zipIdx do
    let mut line := ""
    for (cell, colIdx) in row.zipIdx do
      let char := if (Int.ofNat rowIdx, Int.ofNat colIdx) == startPos then 'S'
      else if (Int.ofNat rowIdx, Int.ofNat colIdx) == endPos then 'E'
      else match cell with
        | 0 => '.'
        | 1 => '#'
        | _ => '?'
      line := line ++ char.toString
    IO.println line

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨map, startPos, endPos⟩ := parseInput ls
    let distFromS := bfsDistances map startPos
    let distFromE := bfsDistances map endPos
    let originalDistance := distFromS[endPos.1.toNat]![endPos.2.toNat]!
    let diamond_2 := generateDiamond 2
    let diamond_20 := generateDiamond 20
    let res_1 := countShortcuts map distFromS distFromE diamond_2 originalDistance 100
    let res_2 := countShortcuts map distFromS distFromE diamond_20 originalDistance 100
    IO.println s!"Result_1={res_1}"
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day20 <input-file-path>"
    return 1
