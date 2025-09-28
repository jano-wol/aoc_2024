import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def readInput (ls : List String) : List (List Int) × Int × Int :=
  let x := ls.length
  let y := ls[0]!.length
  let l := ls.map fun row =>
             row.data.map fun c =>
               c.toNat - '0'.toNat
  ⟨l, x, y⟩

def init (map : List (List Int)) : List (Int × Int) :=
  map.zipIdx.flatMap fun (row, rowIdx) =>
    row.zipIdx.filterMap fun (val, colIdx) =>
      if val == 0 then some (rowIdx, colIdx) else none

def init_2 (map : List (List Int)) : List (List Int) :=
  map.map fun row =>
    row.map fun c =>
      if c == 0 then 1 else 0

def initCurr (map : List (List Int)) (trailHead : Int × Int) : List (List Int) :=
  map.zipIdx.map fun (row, x) =>
    row.zipIdx.map fun (_, y) =>
      if x == trailHead.fst.toNat && y == trailHead.snd.toNat then
        1
      else
        0

def countNonZero (table : List (List Int)) : Nat :=
  table.flatMap id |>.filter (· != 0) |>.length

def sumAll (table : List (List Int)) : Int :=
  table.flatMap id |>.sum

def solve_dir (x_s : Int) (y_s : Int) (x : Int) (y : Int) (dir_x : Int) (dir_y : Int) (curr : List (List Int)) : Int :=
  let a := x + dir_x
  let b := y + dir_y
  if a < 0 || x_s <= a || b < 0 || y_s <= b then
    0
  else
    curr[a.toNat]![b.toNat]!

def cumulate (x_s : Int) (y_s : Int) (x : Int) (y : Int) (curr : List (List Int)) : Int :=
  solve_dir x_s y_s x y (-1) 0 curr + solve_dir x_s y_s x y 1 0 curr + solve_dir x_s y_s x y 0 (-1) curr + solve_dir x_s y_s x y 0 1 curr

def calculate (map : List (List Int)) (x_s : Int) (y_s : Int) (curr : List (List Int)) (target : Int) : List (List Int) :=
  map.zipIdx.map fun (row, x) =>
    row.zipIdx.map fun (c, y) =>
      if c == target then
        cumulate x_s y_s x y curr
      else
        0


def printTable (table : List (List Int)) : IO Unit := do
  for row in table do
    let rowStr := " ".intercalate (row.map toString)
    IO.println rowStr


def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨map, x_s, y_s⟩ := readInput ls
    let trailHeads := init map
    let mut res_1 := 0
    for trailHead in trailHeads do
      let mut curr := initCurr map trailHead
      for target in (List.range' 1 9) do
        curr := calculate map x_s y_s curr target
      res_1 := res_1 + countNonZero curr
    IO.println s!"Result_1={res_1}"

    let mut curr := init_2 map
    for target in (List.range' 1 9) do
      curr := calculate map x_s y_s curr target
    let res_2 := sumAll curr
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day10 <input-file-path>"
    return 1
