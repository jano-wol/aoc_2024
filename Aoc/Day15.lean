import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet
import Std.Data.HashMap
open Std

def findRobotPos (mapLines : List String) : (Int × Int) :=
  (mapLines.zipIdx.filterMap fun (line, rowIdx) =>
    let pos := line.toList.zipIdx.find? fun (char, _) => char == '@'
    match pos with
    | some (_, colIdx) => some (Int.ofNat rowIdx, Int.ofNat colIdx)
    | none => none
  ).head!

partial def parseInput (ls : List String) : (Array (Array Int)) × List Int × (Int × Int) :=
  let (mapLines, rest) := ls.span (· != "")
  let moveLines := rest.drop 1
  let moves := moveLines.foldl (· ++ ·) "" |>.toList.map fun char =>
    match char with
    | '^' => 0  -- north
    | '>' => 1  -- east
    | 'v' => 2  -- south
    | '<' => 3  -- west
    | _ => 0

  let startPos := findRobotPos mapLines

  let mapArray := (mapLines.map fun line =>
    (line.toList.map fun char =>
      match char with
      | '#' => 1  -- wall
      | 'O' => 2  -- box
      | '@' | '.' => 0  -- empty
      | _ => 0
    ).toArray
  ).toArray
  (mapArray, moves, startPos)


partial def parseInput2 (ls : List String) : (Array (Array Int)) × HashMap Int (Int × Int) :=
  let (mapLines, _) := ls.span (· != "")

  let result := mapLines.zipIdx.foldl (fun acc (line, rowIdx) =>
    let (currentMap, currentBoxMap, currentBoxId) := acc
    let lineResult := line.toList.zipIdx.foldl (fun rowAcc (char, colIdx) =>
      let (currentRow, rowBoxMap, rowBoxId) := rowAcc
      match char with
      | '#' => (currentRow ++ [1, 1], rowBoxMap, rowBoxId)  -- wall wall
      | 'O' =>
        let leftPos := (Int.ofNat rowIdx, Int.ofNat (colIdx * 2))
        let updatedBoxMap := rowBoxMap.insert rowBoxId leftPos
        (currentRow ++ [rowBoxId, rowBoxId], updatedBoxMap, rowBoxId + 2)  -- both sides same ID
      | _ => (currentRow ++ [0, 0], rowBoxMap, rowBoxId)  -- empty empty
    ) ([], currentBoxMap, currentBoxId)
    (currentMap ++ [lineResult.1.toArray], lineResult.2.1, lineResult.2.2)
  ) ([], HashMap.emptyWithCapacity 100, 2)

  (result.1.toArray, result.2.1)


def printMap (map : Array (Array Int)) (robotPos : Int × Int) : IO Unit := do
  for (row, rowIdx) in map.zipIdx do
    let mut line := ""
    for (cell, colIdx) in row.zipIdx do
      let char := if (Int.ofNat rowIdx, Int.ofNat colIdx) == robotPos then
        '@'
      else match cell with
        | 0 => '.'  -- empty
        | 1 => '#'  -- wall
        | 2 => 'O'  -- box
        | _ => '?'  -- unknown
      line := line ++ char.toString
    IO.println line

partial def endLink (map : Array (Array Int)) (pos : Int × Int) (dir : Int × Int) : Int × (Int × Int) :=
  let nextPos := (pos.1 + dir.1, pos.2 + dir.2)
  let value := map[nextPos.1.natAbs]![nextPos.2.natAbs]!
  if value == 2 then
    endLink map nextPos dir
  else
    (value, nextPos)  -- found non-box (wall or empty)

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨mapIn, moves, startPos⟩ := parseInput ls

    let mut map := mapIn
    let mut pos := startPos
    let dir := [(-1, 0), (0, 1), (1, 0), (0, -1)]
    for move in moves do
      let nextPos : Int × Int := ⟨pos.fst + dir[move.toNat]!.fst, pos.snd + dir[move.toNat]!.snd⟩
      let c := map[nextPos.fst.toNat]![nextPos.snd.toNat]!
      match c with
      | 0 => pos := nextPos
      | 2 =>
        let (endValue, endPos) := endLink map nextPos (dir[move.toNat]!)
        if endValue == 0 then
          map := map.modify endPos.1.natAbs (·.set! endPos.2.natAbs 2)
          map := map.modify nextPos.1.natAbs (·.set! nextPos.2.natAbs 0)
          pos := nextPos
      | _ => pure ()
    let mut res_1 := 0
    for (row, rowIdx) in map.zipIdx do
      for (_, colIdx) in row.zipIdx do
        let c := map[rowIdx]![colIdx]!
        if c == 2 then
          res_1 := res_1 + 100 * rowIdx + colIdx
    IO.println s!"Result_1={res_1}"

    pos := ⟨startPos.1, 2 * startPos.2⟩
    let ⟨mapIn2, boxToPosIn⟩ := parseInput2 ls
    map := mapIn2
    let mut boxToPos : HashMap Int (Int × Int) := boxToPosIn
    for move in moves do
      let nextPos : Int × Int := ⟨pos.fst + dir[move.toNat]!.fst, pos.snd + dir[move.toNat]!.snd⟩
      let c := map[nextPos.fst.toNat]![nextPos.snd.toNat]!
      match c with
      | 0 => pos := nextPos
      | 1 => pure ()
      | _ =>
        let direction := dir[move.toNat]!
        let mut boxesToMove : List Int := []
        let mut toCheck : List Int := [c]
        let mut hitWall := false

        while !toCheck.isEmpty && !hitWall do
          let currentBox := toCheck.head!
          toCheck := toCheck.tail!
          if !boxesToMove.contains currentBox then
            boxesToMove := currentBox :: boxesToMove
            let boxLeftPos := boxToPos[currentBox]!
            let nextLeft := (boxLeftPos.1 + direction.1, boxLeftPos.2 + direction.2)
            let nextRight := (boxLeftPos.1 + direction.1, boxLeftPos.2 + 1 + direction.2)

            let leftValue := map[nextLeft.1.natAbs]![nextLeft.2.natAbs]!
            if leftValue == 1 then hitWall := true
            else if leftValue > 1 && !boxesToMove.contains leftValue then
              toCheck := leftValue :: toCheck

            let rightValue := map[nextRight.1.natAbs]![nextRight.2.natAbs]!
            if rightValue == 1 then hitWall := true
            else if rightValue > 1 && !boxesToMove.contains rightValue then
              toCheck := rightValue :: toCheck

        if !hitWall then
          for boxId in boxesToMove do
            let oldPos := boxToPos[boxId]!
            map := map.modify oldPos.1.natAbs (·.set! oldPos.2.natAbs 0)
            map := map.modify oldPos.1.natAbs (·.set! (oldPos.2 + 1).natAbs 0)
          for boxId in boxesToMove do
            let oldPos := boxToPos[boxId]!
            let newPos := (oldPos.1 + direction.1, oldPos.2 + direction.2)
            boxToPos := boxToPos.insert boxId newPos
            map := map.modify newPos.1.natAbs (·.set! newPos.2.natAbs boxId)
            map := map.modify newPos.1.natAbs (·.set! (newPos.2 + 1).natAbs boxId)
          pos := nextPos
    let res_2 := boxToPos.toList.foldl (fun acc ⟨_, y⟩ => acc + y.1.toNat * 100 + y.2.toNat) 0
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day15 <input-file-path>"
    return 1
