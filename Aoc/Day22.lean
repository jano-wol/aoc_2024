import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashMap


partial def parseInput (ls : List String) : List (Nat) :=
  ls.filterMap fun line =>
    match line.toNat? with
      | some num => num
      | none => none


def step1 (n : Nat) : Nat :=
  let m_1 : Nat := (n * 64) ^^^ n
  m_1 % (2 ^ 24)

def step2 (n : Nat) : Nat :=
  let m_1 : Nat := (n / 32) ^^^ n
  m_1 % (2 ^ 24)

def step3 (n : Nat) : Nat :=
  let m_1 : Nat := (n * 2048) ^^^ n
  m_1 % (2 ^ 24)

def step (n : Nat) : Nat :=
  step3 (step2 (step1 n))

def applyStepNTimes (n : Nat) (times : Nat) : Nat :=
  match times with
  | 0 => n
  | k + 1 => applyStepNTimes (step n) k

def generateStepSequence (n : Nat) (steps : Nat) : List Nat :=
  let rec helper (current : Nat) (remaining : Nat) (acc : List Nat) : List Nat :=
    match remaining with
    | 0 => acc.reverse
    | k + 1 => helper (step current) k (current :: acc)
  helper n steps []


def buildDiffIndexMap (values : List Nat) : Std.HashMap (List Int) Nat :=
  let mod10Values := values.map (fun x => x % 10)
  let diffVector :=
    let pairs := mod10Values.zip mod10Values.tail
    pairs.map (fun (a, b) => Int.ofNat b - Int.ofNat a)

  let consecutive4s := diffVector.mapIdx (fun idx _ =>
    if idx + 4 < mod10Values.length then
      some (diffVector.drop idx |>.take 4, mod10Values[idx + 4]!)
    else
      none
  ) |>.filterMap id

  let grouped := consecutive4s.foldl (fun acc (pattern, value) =>
    match acc.get? pattern with
    | some _ => acc
    | none => acc.insert pattern value
  ) (Std.HashMap.emptyWithCapacity 2000)
  grouped

def findMaximumFor4Sequence (sequence : List Int) (diffIndexMaps : List (Std.HashMap (List Int) Nat)) : Nat :=
  diffIndexMaps.foldl (fun acc map =>
    match map.get? sequence with
    | some value => acc + value
    | none => acc + 0
  ) 0

def searchMaximumAcrossAll4Sequences (all4Sequences : List (List Int)) (diffIndexMaps : List (Std.HashMap (List Int) Nat)) : Nat :=
  let results := all4Sequences.map (fun seq => findMaximumFor4Sequence seq diffIndexMaps)
  results.foldl max 0

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let problems := parseInput ls

    let results := problems.map (fun n => applyStepNTimes n 2000)
    let res_1 := results.sum

    let stepSequences := problems.map (fun n => generateStepSequence n 2000)
    let diffIndexMaps := stepSequences.map buildDiffIndexMap

    let allDiffValues : List Int := (List.range 19).map (fun i => Int.ofNat i - 9)
    let all4Sequences :=
      allDiffValues.flatMap (fun a =>
        allDiffValues.flatMap (fun b =>
          allDiffValues.flatMap (fun c =>
            allDiffValues.map (fun d => [a, b, c, d]))))

    let res_2 := searchMaximumAcrossAll4Sequences all4Sequences diffIndexMaps
    IO.println s!"Result_1={res_1}"
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day22 <input-file-path>"
    return 1
