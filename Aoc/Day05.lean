import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashMap
import Std.Data.HashSet
open Std

def splitInput (s : List String) : List String × List String :=
  let rec loop (idx : Nat) (phase : Nat) (i_1 : List String) (i_2 : List String) : List String × List String :=
    if idx >= s.length then
      ⟨i_1.reverse, i_2.reverse⟩
    else
      let curr := s[idx]!
      if curr == "" then
        loop (idx + 1) 1 i_1 i_2
      else
        if phase == 0 then
          loop (idx + 1) phase (curr :: i_1) i_2
        else
          loop (idx + 1) phase i_1 (curr :: i_2)
  loop 0 0 [] []

abbrev MyMap := HashMap Nat (HashSet Nat)

def insertValue (m : MyMap) (k v : Nat) : MyMap :=
  let s := (m.get? k).getD (HashSet.emptyWithCapacity : HashSet Nat)
  m.insert k (s.insert v)

def parsePair (s : String) : Option (Nat × Nat) :=
  match IO.parseInts (s.splitOn "|") with
  | [a, b] => some (a.toNat, b.toNat)
  | _      => none

def buildMap (lines : List String) : IO MyMap := do
  let mut m : MyMap := HashMap.emptyWithCapacity
  for line in lines do
    let curr := parsePair line
    match curr with
    | none => pure ()
    | some ⟨x, y⟩ => m := insertValue m x y
  return m

def parseNatList (s : String) : List Nat :=
  s.splitOn "," |>.foldl (fun acc part =>
    match part.trim.toNat? with
    | some n => acc ++ [n]
    | none   => acc
  ) []

def isCorrect (l : List Nat) (m : MyMap) : Bool :=
  Id.run do
    let all := l.length
    for x in List.range (all - 1) do
      for y in List.range (all - x - 1) do
        let a_1 := l[x]!
        let a_2 := l[x + y + 1]!
        match m.get? a_2 with
        | some ss =>
          match ss.get? a_1 with
          | some _ => return False
          | none => pure ()
        | none => pure ()
    return True

def diagnoser (l : List Nat) (m : MyMap) : Option (Nat × Nat) :=
  Id.run do
    let all := l.length
    for x in List.range (all - 1) do
      for y in List.range (all - x - 1) do
        let a_1 := l[x]!
        let a_2 := l[x + y + 1]!
        match m.get? a_2 with
        | some ss =>
          match ss.get? a_1 with
          | some _ => return some ⟨x, x + y + 1⟩
          | none => pure ()
        | none => pure ()
    return none

def swapList (l : List Nat) (x y : Nat) : List Nat :=
  let rec aux (i : Nat) (lst : List Nat) : List Nat :=
    match lst with
    | [] => []
    | h :: t =>
      let h' :=
        if i = x then l[y]!
        else if i = y then l[x]!
        else h
      h' :: aux (i + 1) t
  aux 0 l

partial def fixer (l : List Nat) (m : MyMap) : List Nat :=
    match diagnoser l m with
    | none => l
    | some ⟨x, y⟩ =>
      fixer (swapList l x y) m

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨i_1, i_2⟩ := splitInput ls
    let orderingMap ← buildMap i_1

    let mut part_2 : List (List Nat) := []
    let mut acc_1 := 0
    for line in i_2 do
      let currNums := parseNatList line
      let b := isCorrect currNums orderingMap
      if b then
        acc_1 := acc_1 + currNums[(currNums.length - 1) / 2]!
      else
        part_2 := currNums :: part_2
    IO.println s!"Result_1={acc_1}"

    let mut acc_2 := 0
    for line in part_2 do
      let fixed := fixer line orderingMap
      acc_2 := acc_2 + fixed[(fixed.length - 1) / 2]!
    IO.println s!"Result_2={acc_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day05 <input-file-path>"
    return 1
