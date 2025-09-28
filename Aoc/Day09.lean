import Aoc.Lib.Algorithm
import Aoc.Lib.IO

-- Efficient interval finding - single pass, O(n)
def findIntervals (l : List Int) : List (Int × (Nat × Nat)) :=
  let rec aux (lst : List Int) (idx : Nat) (acc : List (Int × (Nat × Nat))) (currentVal : Option Int) (startIdx : Nat) : List (Int × (Nat × Nat)) :=
    match lst with
    | [] =>
      match currentVal with
      | some val => (val, (startIdx, idx)) :: acc
      | none => acc
    | x :: xs =>
      if x == -1 then
        match currentVal with
        | some val => aux xs (idx + 1) ((val, (startIdx, idx)) :: acc) none 0
        | none => aux xs (idx + 1) acc none 0
      else
        match currentVal with
        | none => aux xs (idx + 1) acc (some x) idx
        | some val =>
          if val == x then
            aux xs (idx + 1) acc currentVal startIdx
          else
            aux xs (idx + 1) ((val, (startIdx, idx)) :: acc) (some x) idx
  (aux l 0 [] none 0).reverse

def findFreeIntervals (l : List Int) : List (Nat × Nat) :=
  findIntervals (l.map (fun x => if x == -1 then 0 else -1)) |>.map (fun (_, interval) => interval)

partial def readInput (s : String) (idx : Int) (val : Int) (prev : Int) (ret : List Int) : List Int :=
  let n := s.length
  if n <= idx then
    ret
  else
    let c := (s.get! ⟨idx.toNat⟩).toNat - '0'.toNat
    let nl := List.replicate c val
    if 0 <= val then
      readInput s (idx + 1) (-1) val (ret ++ nl)
    else
      readInput s (idx + 1) (prev + 1) (-1) (ret ++ nl)

partial def getNextFrontPos (l : List Int) (curr : Int) : Int :=
  let n := l.length
  if n <= curr + 1 then
    (-1)
  else
    if l[(curr + 1).toNat]! == (-1) then
      curr + 1
    else
      getNextFrontPos l (curr + 1)

partial def getNextBackPos (l : List Int) (curr : Int) : Int :=
  if curr <= 0 then
    (-1)
  else
    if l[(curr - 1).toNat]! != (-1) then
      curr - 1
    else
      getNextBackPos l (curr - 1)

partial def compress (l : List Int) (curr : Int) (curr_back : Int) (ret : List Int) : List Int :=
  if curr_back <= curr then
    ret.reverse
  else
    let v := l[curr.toNat]!
    if v != -1 then
      compress l (curr + 1) curr_back (v :: ret)
    else
      let nextBack := getNextBackPos l curr_back
      compress l (curr + 1) nextBack (l[nextBack.toNat]! :: ret)

partial def findHoleIdx (idx : Int) (holes : List (Nat × Nat)) (x : Int) (y : Int) : Option Int :=
  let width := y - x
  if holes.length <= idx then
    none
  else
    let ⟨a, b⟩ := holes[idx.toNat]!
    if x < a then
      none
    else
      if width <= (b - a) then
        some idx
      else
        findHoleIdx (idx + 1) holes x y

partial def compress2 (tasks : List (Int × (Nat × Nat))) (holes : List (Nat × Nat)) (ret : Int) : Int :=
  match tasks with
  | [] => ret
  | ⟨id, ⟨x, y⟩⟩ :: r =>
    let holeIdx := findHoleIdx 0 holes x y
    match holeIdx with
    | none => compress2 r holes (ret + (((y - x - 1) * (y - x)) / 2 + (y - x) * x) * id)
    | some idx =>
      let ⟨a, b⟩ := holes[idx.toNat]!
      let newHoles := holes.set idx.toNat ⟨a + y - x, b⟩
      compress2 r newHoles (ret + ((y - x) * (2 * a + (y - x) - 1)) / 2 * id)

partial def calcResult (comp : List Int) (idx : Int) (ret : Int) : Int :=
  let n := comp.length
  if n <= idx then
    ret
  else
    calcResult comp (idx + 1) (ret + idx * comp[idx.toNat]!)

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let l := readInput ls[0]! 0 0 0 []
    let comp := compress l 0 l.length []
    let res_1 := calcResult comp 0 0
    IO.println s!"Result_1={res_1}"
    let l2 := (findIntervals l).reverse
    let l3 := findFreeIntervals l
    let res_2 := compress2 l2 l3 0
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day09 <input-file-path>"
    return 1
