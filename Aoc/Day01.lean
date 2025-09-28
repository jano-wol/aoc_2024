import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def splitEvenOdd {α} (m : List α) : (List α × List α) :=
  let rec loop (xs : List α) (isEven : Bool) (evens odds : List α) : (List α × List α) :=
    match xs with
    | [] => (evens.reverse, odds.reverse)
    | x :: xs' =>
      if isEven then
        loop xs' false (x :: evens) odds
      else
        loop xs' true evens (x :: odds)
  loop m true [] []

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let m := IO.words content
    let (v1s, v2s) := splitEvenOdd m
    let v1 := IO.parseInts v1s
    let v2 := IO.parseInts v2s
    let w1 := v1.mergeSort
    let w2 := v2.mergeSort
    let res := (w1.zip w2).foldl (fun acc (x, y) => acc + Int.natAbs (x - y)) 0

    IO.println s!"Result_1={res}"

    let sorted_arr := Array.mk w2
    let mut acc := 0
    for w in w1 do
      let ss := Algorithm.firstOccurrenceOpt w sorted_arr
      match ss with
      | none => acc := acc + 0
      | some x =>
        let m := Algorithm.lastOccurrencePlusOneOpt w sorted_arr
        match m with
        | none => acc := acc + 0
        | some y => acc := acc + (y - x) * w
    IO.println s!"Result_2={acc}"
    return 0
  | _ =>
    IO.eprintln "Usage: day01 <input-file-path>"
    return 1
