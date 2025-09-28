import Aoc.Lib.Algorithm
import Aoc.Lib.IO

partial def findNextMul (s : String) (start : Nat) : Option Nat :=
  let n := s.length
  let rec loop (i : Nat) : Option Nat :=
    if i + 4 > n then
      none
    else
      if s.extract ⟨i⟩ ⟨i + 4⟩  == "mul(" then
      some (i + 4)
    else
      loop (i + 1)
  loop start

partial def findNextDo (s : String) (start : Nat) : Option Nat :=
  let n := s.length
  let rec loop (i : Nat) : Option Nat :=
    if i + 4 > n then
      none
    else
      if s.extract ⟨i⟩ ⟨i + 4⟩  == "do()" then
      some (i + 4)
    else
      loop (i + 1)
  loop start

partial def findNextDont (s : String) (start : Nat) : Option Nat :=
  let n := s.length
  let rec loop (i : Nat) : Option Nat :=
    if i + 7 > n then
      none
    else
      if s.extract ⟨i⟩ ⟨i + 7⟩  == "don't()" then
      some (i + 7)
    else
      loop (i + 1)
  loop start

partial def findDoIntervals (s : String) : List Nat :=
  let rec loop (pos : Nat) (acc : List Nat) (do_search : Bool) : List Nat :=
    if do_search then
      match findNextDo s pos with
      | none       => (s.length :: acc).reverse
      | some idx   => loop idx ((idx - 4) :: acc) false
    else
      match findNextDont s pos with
      | none       => acc.reverse
      | some idx   => loop idx (idx :: acc) true
  loop 0 [] false

partial def findFirstNum (s : String) (start : Nat) : (Option Nat) × Nat :=
  let n := s.length
  let rec loop (pos : Nat) (value : Nat) :=
    if pos < n then
      let c := s.get! ⟨pos⟩
      if c.isDigit then
        let digit := c.toNat - '0'.toNat
        loop (pos + 1) (value * 10 + digit)
      else if c == ',' && value > 0 && value <= 999 then
        ⟨some value, (pos + 1)⟩
      else
        ⟨none, (pos + 1)⟩
    else
      (none, n)
  loop start 0

partial def findSecondNum (s : String) (start : Nat) : (Option Nat) × Nat :=
  let n := s.length
  let rec loop (pos : Nat) (value : Nat) :=
    if pos < n then
      let c := s.get! ⟨pos⟩
      if c.isDigit then
        let digit := c.toNat - '0'.toNat
        loop (pos + 1) (value * 10 + digit)
      else if c == ')' && value > 0 && value <= 999 then
        ⟨some value, (pos + 1)⟩
      else
        ⟨none, (pos + 1)⟩
    else
      (none, n)
  loop start 0

partial def findAllMulPositions (s : String) : List Nat :=
  let rec loop (pos : Nat) (acc : List Nat) : List Nat :=
    match findNextMul s pos with
    | none       => acc.reverse
    | some idx   =>
      let ⟨res_1, idx_1⟩ := findFirstNum s idx
      match res_1 with
      | none => loop idx_1 acc
      | some num_1 =>
        let ⟨res_2, idx_2⟩ := findSecondNum s idx_1
        match res_2 with
        | none => loop idx_2 acc
        | some num_2 => loop idx_2 (num_1 * num_2 :: acc)
  loop 0 []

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

def cleanString (s : String) (segments : List (Nat × Nat)) : String :=
  let rec loop (str : String) (idx : Nat) : String :=
    if idx >= segments.length then
      str
    else
      let ss := s.extract ⟨segments[idx]!.fst⟩ ⟨segments[idx]!.snd⟩
      loop (str ++ "*" ++ ss) (idx + 1)
  loop "" 0

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let result_1 := findAllMulPositions content
    IO.eprintln s!"Result_1={result_1.sum}"
    let dos := findDoIntervals content
    let (v1s, v2s) := splitEvenOdd dos
    let zipped := (((0 :: v2s).reverse).tail.reverse.zip v1s)
    let content_2 := cleanString content zipped
    let result_2 := findAllMulPositions content_2
    IO.eprintln s!"Result_2={result_2.sum}"
    return 0
  | _ =>
    IO.eprintln "Usage: day03 <input-file-path>"
    return 1
