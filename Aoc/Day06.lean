import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet
open Std

def zeroRow (y : Int) : List Int :=
  List.replicate y.toNat 0

def zeroMatrix (x y : Int) : List (List Int) :=
  List.replicate x.toNat (zeroRow y)

def rowToString (row : List Int) : String :=
  String.intercalate " " (row.map toString)

def matrixToString (m : List (List Int)) : String :=
  String.intercalate "\n" (m.map rowToString)

def readInput (ls : List String) : List (List Int) :=
  ls.map fun row =>
    row.data.map fun c =>
      if c = '#' then 1 else 0

def listToArray (m : List (List Int)) : Array (Array Int) :=
  (m.map (·.toArray)).toArray

def createSeen (map : Array (Array Int)) : Array (Array (Array Bool)) :=
  let x := map.size
  let y := map[0]!.size
  Array.replicate 4 (Array.replicate x (Array.replicate y false))

def findCaret (ls : List String) : Option (Int × Int) :=
  ls.zipIdx.findSome? fun (row, y) =>
    match row.data.zipIdx.find? (fun (c, _) => c = '^') with
    | some (_, x) => some (y, x)
    | none        => none


partial def loop (pos : Int × Int) (currDir : Int) (map : Array (Array Int)) (ret : List (Int × Int)) : List (Int × Int) :=
  let x := map.size
  let y := map[0]!.size
  let dir : List (Int × Int) := [(-1, 0), (0, 1), (1, 0), (0, -1)]

  let next : Int × Int := ⟨pos.fst + dir[currDir.toNat]!.fst, pos.snd + dir[currDir.toNat]!.snd⟩
  if 0 <= next.fst && next.fst < x && 0 <= next.snd && next.snd < y then
    let z := map[next.fst.toNat]![next.snd.toNat]!
    if z == 1 then
      loop pos ((currDir + 1) % 4) map ret
    else
      loop next currDir map (next :: ret)
  else
    ret


partial def loop_2 (pos : Int × Int) (currDir : Int) (map : Array (Array Int)) (statesArg : Array (Array (Array Bool))) : Bool := Id.run do
  let mut states := statesArg
  let x := map.size
  let y := map[0]!.size
  let dir : List (Int × Int) := [(-1, 0), (0, 1), (1, 0), (0, -1)]

  -- Check if we've been in this position with this direction before (cycle detected)
  if states[currDir.toNat]![pos.fst.toNat]![pos.snd.toNat]! then
    return true

  -- Mark current position and direction as visited (in-place mutation)
  let newRow := states[currDir.toNat]![pos.fst.toNat]!.set! pos.snd.toNat true
  let newDirArray := states[currDir.toNat]!.set! pos.fst.toNat newRow
  states := states.set! currDir.toNat newDirArray

  let next : Int × Int := ⟨pos.fst + dir[currDir.toNat]!.fst, pos.snd + dir[currDir.toNat]!.snd⟩
  if 0 <= next.fst && next.fst < x && 0 <= next.snd && next.snd < y then
    let z := map[next.fst.toNat]![next.snd.toNat]!
    if z == 1 then
      loop_2 pos ((currDir + 1) % 4) map states
    else
      loop_2 next currDir map states
  else
    return false

def countCycles (startPos : Int × Int) (mapArg : Array (Array Int)) (candidates : HashSet (Int × Int)) : IO Nat := do
  let mut map := mapArg
  let mut count := 0
  for candidate in candidates do
    if candidate != startPos then
      let origValue := map[candidate.fst.toNat]![candidate.snd.toNat]!
      let newRow := map[candidate.fst.toNat]!.set! candidate.snd.toNat 1
      map := map.set! candidate.fst.toNat newRow
      let seenArray := createSeen map
      let hasCycle := loop_2 startPos 0 map seenArray
      let restoredRow := map[candidate.fst.toNat]!.set! candidate.snd.toNat origValue
      map := map.set! candidate.fst.toNat restoredRow
      if hasCycle then
        count := count + 1

  return count

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let pre_map := readInput ls
    let map := listToArray pre_map
    let start := findCaret ls

    match start with
    | some (x, y) =>
      let res_1 := loop ⟨x, y⟩ 0 map [⟨x, y⟩]
      let candidates := HashSet.ofList res_1
      IO.println s!"Result_1={candidates.size}"
      let cycleCount ← countCycles ⟨x, y⟩ map candidates
      IO.println s!"Result_2={cycleCount}"
    | none => IO.println s!"caret not found"
    return 0
  | _ =>
    IO.eprintln "Usage: day06 <input-file-path>"
    return 1
