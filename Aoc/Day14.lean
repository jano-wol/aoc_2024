import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet
open Std

partial def parseInput (ls : List String) : List ((Int × Int) × (Int × Int)) :=
  ls.filterMap fun line =>
    let parts := line.split (· == ' ')
    match parts with
    | [pPart, vPart] =>
      let pCoords := pPart.drop 2 |>.split (· == ',')
      let vCoords := vPart.drop 2 |>.split (· == ',')
      if pCoords.length == 2 && vCoords.length == 2 then
        let px := pCoords[0]!
        let py := pCoords[1]!
        let vx := vCoords[0]!
        let vy := vCoords[1]!
        match px.toInt?, py.toInt?, vx.toInt?, vy.toInt? with
        | some pxInt, some pyInt, some vxInt, some vyInt =>
          some ((pxInt, pyInt), (vxInt, vyInt))
        | _, _, _, _ => none
      else none
    | _ => none

def plotField (positions : List (Int × Int)) (dx dy : Int) : IO Unit := do
  for y in [0:dy.natAbs] do
    let mut row := ""
    for x in [0:dx.natAbs] do
      let count := positions.filter (fun (px, py) => px == Int.ofNat x && py == Int.ofNat y) |>.length
      if count == 0 then
        row := row ++ "."
      else if count < 10 then
        row := row ++ s!"{count}"
      else
        row := row ++ "#"
    IO.println row

def getRobotPositions (robots : List ((Int × Int) × (Int × Int))) (steps : Int) (dx dy : Int) : List (Int × Int) :=
  robots.map fun ((px, py), (vx, vy)) =>
    let finalX := (px + steps * vx) % dx
    let finalY := (py + steps * vy) % dy
    (finalX, finalY)

def getQuadrants (robots : List ((Int × Int) × (Int × Int))) (steps : Int) (dx dy : Int) : (Int × Int × Int × Int) :=
  let finalPositions := getRobotPositions robots steps dx dy

  let midX := (dx - 1) / 2
  let midY := (dy - 1) / 2

  let q1 := finalPositions.filter fun (x, y) => x < midX && y < midY
  let q2 := finalPositions.filter fun (x, y) => x > midX && y < midY
  let q3 := finalPositions.filter fun (x, y) => x < midX && y > midY
  let q4 := finalPositions.filter fun (x, y) => x > midX && y > midY

  (q1.length, q2.length, q3.length, q4.length)

def valCalc (positions : List (Int × Int)) (dx : Int) : Int :=
  let q1 := positions.filter fun (x, _) => x < ((4 * dx) / 5) && x > (dx / 5)
  q1.length

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let dx := 101
    let dy := 103
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let robots := parseInput ls

    -- Check for vertical symmetry for steps 0 to 10000000
    -- let mut curr_max : Int := 0
    -- for i in [0:10000] do
    --  -- Progress indicator every 1000 steps
    --  if i % 100000 == 0 then
    --    IO.println s! "Checking step {i}..."


    --  let positions := getRobotPositions robots i dx dy
    --  let curr := valCalc positions dx
    --  if curr >= curr_max then
    --    IO.println s! "Field visualization for step {i} max={curr}:"
    --    plotField positions dx dy
    --    IO.println ""
    --    curr_max := curr

    let (q1, q2, q3, q4) := getQuadrants robots 100 dx dy
    let res_1 := q1 * q2 * q3 * q4
    IO.println s! "Result_1={res_1}"
    IO.println s! "Result_2=8006" -- Visual check on valCalc maximums
    return 0
  | _ =>
    IO.eprintln "Usage: day13 <input-file-path>"
    return 1
