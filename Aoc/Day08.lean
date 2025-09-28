import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def readInput (ls : List String) : (List Char) × Int × Int:=
  let x := ls.length
  let y := ls[0]!.length
  let allChars := List.flatMap (fun line => line.toList) ls
  let filteredChars := List.filter (fun c => !c.isWhitespace && c ≠ '.') allChars
  let uniqueChars := List.eraseDups filteredChars
  ⟨uniqueChars, x, y⟩

def getPositions (c : Char) (ls : List String) : List (Int × Int) :=
  List.flatMap (fun (line, rowIdx) =>
    List.filterMap (fun (char, colIdx) =>
      if char == c then some (rowIdx, colIdx) else none
    ) (line.toList.zipIdx)
  ) ls.zipIdx


def getAntinodes (positions : List (Int × Int)) (x : Int) (y : Int) : List (Int × Int) :=
  List.flatMap (fun pos1 =>
    List.filterMap (fun pos2 =>
      if pos1 != pos2 then
        let r := ⟨pos1.fst + pos1.fst - pos2.fst, pos1.snd + pos1.snd - pos2.snd⟩
        if 0 <= r.fst && r.fst < x && 0 <= r.snd && r.snd < y then
          some r
        else
          none
      else
        none
    ) positions
  ) positions

def getExtendedAntinodes (positions : List (Int × Int)) (x : Int) (y : Int) : List (Int × Int) :=
  List.flatMap (fun pos1 =>
    List.flatMap (fun pos2 =>
      if pos1 != pos2 then
        let diff := (pos1.fst - pos2.fst, pos1.snd - pos2.snd)
        let rec extendPoints (current : Int × Int) (steps : Nat) (acc : List (Int × Int)) : List (Int × Int) :=
          match steps with
          | 0 => acc
          | n + 1 =>
            let next := (current.fst + diff.fst, current.snd + diff.snd)
            if 0 <= next.fst && next.fst < x && 0 <= next.snd && next.snd < y then
              extendPoints next n (next :: acc)
            else
              acc
        extendPoints pos1 (Int.natAbs (x + y + 1)) [pos1]
      else
        []
    ) positions
  ) positions

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨chars, x, y⟩ := readInput ls
    let allAntinodes := List.flatMap (fun c =>
      let positions := getPositions c ls
      getAntinodes positions x y
    ) chars
    let allExtendedAntinodes := List.flatMap (fun c =>
      let positions := getPositions c ls
      getExtendedAntinodes positions x y
    ) chars
    let uniqueAntinodes := List.eraseDups allAntinodes
    let uniqueExtendedAntinodes := List.eraseDups allExtendedAntinodes
    IO.println s!"Result_1={uniqueAntinodes.length}"
    IO.println s!"Result_2={uniqueExtendedAntinodes.length}"
    return 0
  | _ =>
    IO.eprintln "Usage: day08 <input-file-path>"
    return 1
