import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet
open Std

def readInput (ls : List String) : List (Nat × List Nat) :=
  ls.filterMap fun line =>
    if line.isEmpty then none
    else
      match line.split (· == ':') with
      | [target, nums] =>
        let targetNum := target.trim.toNat?.getD 0
        let numList := nums.trim.split (· == ' ') |>.filterMap (·.toNat?)
        some (targetNum, numList)
      | _ => none

partial def solve_1 (task : Nat × List Nat) (curr : Nat) : Bool :=
  let ⟨n, l⟩ := task
  match l with
  | [] => n == curr
  | x :: xs =>
      let b_1 := solve_1 ⟨n, xs⟩ (curr + x)
      if b_1 then
        true
      else
        solve_1 ⟨n, xs⟩ (curr * x)


def countDigits (n : Nat) : Nat :=
  if n = 0 then 1
  else
    let rec loop (m : Nat) (count : Nat) : Nat :=
      if m = 0 then count
      else loop (m / 10) (count + 1)
    loop n 0

def concatNums (a : Nat) (b : Nat) : Nat :=
  let digits := countDigits b
  a * (10 ^ digits) + b

partial def solve_2 (task : Nat × List Nat) (curr : Nat) : Bool :=
  let ⟨n, l⟩ := task
  match l with
  | [] => n == curr
  | x :: xs =>
      let b_1 := solve_2 ⟨n, xs⟩ (curr + x)
      if b_1 then
        true
      else
        let b_2 := solve_2 ⟨n, xs⟩ (curr * x)
        if b_2 then
          true
        else
          solve_2 ⟨n, xs⟩ (concatNums curr x)

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let tasks := readInput ls
    let mut res_1 := 0
    let mut res_2 := 0
    for task in tasks do
      if solve_1 task 0 then
        res_1 := res_1 + task.fst
      if solve_2 task 0 then
        res_2 := res_2 + task.fst
    IO.println s!"Result_1={res_1}"
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day07 <input-file-path>"
    return 1
