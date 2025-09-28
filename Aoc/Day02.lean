import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def isDecreasing (l : List Int) : Bool :=
  match l with
  | []      => true
  | [_]     => true
  | x :: y :: rest =>
      if x > y && y + 3 >= x then
        isDecreasing (y :: rest)
      else
        false

def isIncreasing (l : List Int) : Bool :=
  match l with
  | []      => true
  | [_]     => true
  | x :: y :: rest =>
      if y > x && x + 3 >= y then
        isIncreasing (y :: rest)
      else
        false

def isDecreasingOneMistake (l : List Int) (u : Option Int) : Bool :=
  match l with
  | []      => true
  | [_]     => true
  | x :: y :: rest =>
      if x > y && y + 3 >= x then
        isDecreasingOneMistake (y :: rest) (some x)
      else
        match u  with
        | none => isDecreasing (x :: rest) || isDecreasing (y :: rest)
        | some z => isDecreasing (x :: rest) || (isDecreasing (y :: rest) && z > y && y + 3 >= z)

def isIncreasingOneMistake (l : List Int) (u : Option Int) : Bool :=
  match l with
  | []      => true
  | [_]     => true
  | x :: y :: rest =>
      if y > x && x + 3 >= y then
        isIncreasingOneMistake (y :: rest) (some x)
      else
        match u  with
        | none => isIncreasing (x :: rest) || isIncreasing (y :: rest)
        | some z => isIncreasing (x :: rest) || (isIncreasing (y :: rest) && y > z && z + 3 >= y)

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let mut acc := (0 : Int)
    let mut acc_2 := (0 : Int)
    for l in ls do
      let ws := IO.words l
      let ns := IO.parseInts ws
      if isDecreasing ns || isIncreasing ns then
        acc := acc + 1
      if isDecreasingOneMistake ns none || isIncreasingOneMistake ns none then
        acc_2 := acc_2 + 1
    IO.println s!"Result_1={acc}"
    IO.println s!"Result_2={acc_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day02 <input-file-path>"
    return 1
