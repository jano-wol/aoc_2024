import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def splitIntoRectangles (ls : List String) : List (List String) :=
  let groups := ls.foldl (fun acc line =>
    if line.isEmpty then
      [] :: acc  -- Start new group
    else
      match acc with
      | [] => [[line]]
      | group :: rest => (line :: group) :: rest
  ) []
  groups.map (·.reverse) |>.filter (·.length == 7) |>.reverse

def isLock (rect : List String) : Bool :=
  match rect.head? with
  | some firstRow => firstRow == "#####"
  | none => false

def isKey (rect : List String) : Bool :=
  match rect.getLast? with
  | some lastRow => lastRow == "#####"
  | none => false

def countColumns (rect : List String) : List Nat :=
  let width := 5
  (List.range width).map fun col =>
    rect.foldl (fun count row =>
      if col < row.length && row.toList[col]! == '#' then count + 1 else count
    ) 0

def parseInput(ls : List String) : List (List Nat) × List (List Nat) :=
  let rectangles := splitIntoRectangles ls
  let locks := rectangles.filter isLock |>.map countColumns
  let keys := rectangles.filter isKey |>.map countColumns
  (locks, keys)

def addVectors (v1 v2 : List Nat) : List Nat :=
  v1.zip v2 |>.map (fun (a, b) => a + b)

def isCompatible (lock key : List Nat) : Bool :=
  let sumVector := addVectors lock key
  sumVector.foldl max 0 <= 7

def countCompatiblePairs (locks keys : List (List Nat)) : Nat :=
  locks.foldl (fun count lock =>
    count + (keys.filter (isCompatible lock)).length
  ) 0

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let (locks, keys) := parseInput ls
    let res_1 := countCompatiblePairs locks keys
    IO.println s!"Result_1={res_1}"
    return 0
  | _ =>
    IO.eprintln "Usage: day25 <input-file-path>"
    return 1
