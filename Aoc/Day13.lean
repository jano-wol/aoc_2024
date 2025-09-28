import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def extractNumbers (s : String) : Option (Int × Int) :=
  let parts := s.split (· == ',')
  match parts with
  | [xPart, yPart] =>
    let xStr := xPart.dropWhile (fun c => !c.isDigit && c != '-')
    let yStr := yPart.dropWhile (fun c => !c.isDigit && c != '-')
    match (xStr.toInt?, yStr.toInt?) with
    | (some x, some y) => some (x, y)
    | _ => none
  | _ => none

partial def parseInput (ls : List String) : List ((Int × Int) × (Int × Int) × (Int × Int)) :=
  let rec parseGroups (lines : List String) (acc : List ((Int × Int) × (Int × Int) × (Int × Int))) :
      List ((Int × Int) × (Int × Int) × (Int × Int)) :=
    match lines with
    | [] => acc.reverse
    | buttonA :: buttonB :: prize :: rest =>
      match (extractNumbers buttonA, extractNumbers buttonB, extractNumbers prize) with
      | (some a, some b, some p) =>
        let newEntry := (a, b, p)
        let remainingLines := rest.dropWhile (· == "")
        parseGroups remainingLines (newEntry :: acc)
      | _ => parseGroups rest acc
    | _ :: rest => parseGroups rest acc
  parseGroups ls []

def solve (a1 a2 b1 b2 r1 r2 : Int) : Int :=
  if (a1 * b2 - a2 * b1) == 0 then
    0
  else
    if (a1 * r2 - a2 * r1) % (a1 * b2 - a2 * b1) != 0 then
      0
    else
      let y := (a1 * r2 - a2 * r1) / (a1 * b2 - a2 * b1)
      if a1 == 0 then
       0
      else
        if (r1 - b1 * y) % (a1) != 0 then
          0
        else
          let x := (r1 - b1 * y) / a1
          x * 3 + y


def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let tasks := parseInput ls
    let mut res_1 := 0
    let mut res_2 := 0
    for task in tasks do
      let ⟨⟨a1, a2⟩, ⟨b1, b2⟩, ⟨r1, r2⟩⟩ := task
      res_1 := res_1 + solve a1 a2 b1 b2 r1 r2
      res_2 := res_2 + solve a1 a2 b1 b2 (r1 + 10000000000000) (r2 + 10000000000000)
    IO.println s! "Result_1={res_1}"
    IO.println s! "Result_1={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day13 <input-file-path>"
    return 1
