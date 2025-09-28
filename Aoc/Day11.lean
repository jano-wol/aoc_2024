import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashMap
open Std

def countDigits (n : Nat) : Nat :=
  if n = 0 then 1
  else
    let rec loop (m : Nat) (count : Nat) : Nat :=
      if m = 0 then count
      else loop (m / 10) (count + 1)
    loop n 0

def law (n : Int) : List Int :=
  if n == 0 then
    [1]
  else
    let c := countDigits n.toNat
    if c % 2 == 1 then
      [n * 2024]
    else
      let d := 10 ^ (c / 2)
      [n / d, n % d]

def processMapMutable (current : List (Int × Int)) : IO (List (Int × Int)) :=
  do
    let mut newMap : HashMap Int Int := HashMap.emptyWithCapacity
    for (key, occurance) in current do
      let newKeys := law key
      for newKey in newKeys do
        let old_occurance := newMap.getD newKey 0
        newMap := newMap.insert newKey (old_occurance + occurance)
    return newMap.toList

def collect (current : List Int) : List (Int × Int) :=
  let counts := current.foldl (fun acc x =>
    let currentCount := acc.get? x |>.getD 0
    acc.insert x (currentCount + 1)
  ) HashMap.emptyWithCapacity
  counts.toList

def sumOccurances (pairs : List (Int × Int)) : Int :=
  pairs.map (·.snd) |>.sum


def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let pre_curr := IO.parseInts (IO.words content)
    let mut curr := collect pre_curr
    for _ in (List.range' 1 25) do
      curr ← processMapMutable curr
    IO.println s!"Result_1={sumOccurances curr}"
    let mut curr_2 := collect pre_curr
    for _ in (List.range' 1 75) do
      curr_2 ← processMapMutable curr_2
    IO.println s!"Result_2={sumOccurances curr_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day11 <input-file-path>"
    return 1
