import Aoc.Lib.IO

def parseInput (ls : List String) : List (Int × Int) :=
  ls.filterMap fun line =>
    match line.split (· == ',') with
    | [xStr, yStr] =>
      match (xStr.toInt?, yStr.toInt?) with
      | (some x, some y) => some (x, y)
      | _ => none
    | _ => none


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

def prepareProblem1 (l : List (Int × Int)) : Array (Array Int) × (Int × Int) × (Int × Int) :=
  let maxRow : Int := 70
  let maxCol : Int := 70
  let startPos : Int × Int := (0, 0)  -- top-left (row 0, col 0)
  let endPos : Int × Int := (maxRow, maxCol)  -- bottom-right (row 70, col 70)
  let gridSize := 71
  let firstBatch := l.take 1024
  let map := Array.range gridSize |>.map fun row =>
    Array.range gridSize |>.map fun col =>
      if firstBatch.contains (Int.ofNat row, Int.ofNat col) then 1 else 0
  (map, startPos, endPos)

partial def bfs (map : Array (Array Int)) (startPos : Int × Int) (endPos : Int × Int) : Option Int :=
  let rows := map.size
  let cols := if rows > 0 then map[0]!.size else 0
  if rows = 0 || cols = 0 then none
  else
    let visited := Array.replicate rows (Array.replicate cols false)
    let queue := [(startPos, (0 : Int))]  -- (position, distance)
    let directions := [(0, 1), (1, 0), (0, -1), (-1, 0)]  -- right, down, left, up

    let rec search (queue : List ((Int × Int) × Int)) (visited : Array (Array Bool)) : Option Int :=
      match queue with
      | [] => none  -- no path found
      | ((pos, dist) :: rest) =>
        let (row, col) := pos
        if pos = endPos then some dist
        else if row < 0 || row >= Int.ofNat rows || col < 0 || col >= Int.ofNat cols then
          search rest visited
        else if map[row.toNat]![col.toNat]! = 1 then  -- wall
          search rest visited
        else if visited[row.toNat]![col.toNat]! then  -- already visited
          search rest visited
        else
          let newVisited := visited.modify row.toNat fun rowArray =>
            rowArray.set! col.toNat true
          let neighbors := directions.map fun (dr, dc) => ((row + dr, col + dc), dist + 1)
          search (rest ++ neighbors) newVisited

    search queue visited


def problem2 (initialMap : Array (Array Int)) (l : List (Int × Int)) : Int × Int :=
  let startPos : Int × Int := (0, 0)
  let endPos : Int × Int := (70, 70)
  let remainingWalls := l.drop 1024

  let rec findBlockingWall (currentMap : Array (Array Int)) (walls : List (Int × Int)) : Int × Int :=
    match walls with
    | [] => (-1, -1)
    | wall :: rest =>
      let (row, col) := wall
      let newMap := currentMap.modify row.toNat fun rowArray =>
        rowArray.set! col.toNat 1
      match bfs newMap startPos endPos with
      | some _ => findBlockingWall newMap rest
      | none => wall

  findBlockingWall initialMap remainingWalls

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let boxes := parseInput ls
    let ⟨map, startPos, endPos⟩ := prepareProblem1 boxes
    match bfs map startPos endPos with
    | some distance => IO.println s!"Result_1={distance}"
    | none => IO.println "No path found from start to end"
    let blockingCoordinates := problem2 map boxes
    IO.println s!"Result_2={blockingCoordinates.1},{blockingCoordinates.2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day18 <input-file-path>"
    return 1
