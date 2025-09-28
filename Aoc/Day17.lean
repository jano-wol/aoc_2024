import Aoc.Lib.Algorithm
import Aoc.Lib.IO

partial def parseInput (ls : List String) : Int × Int × Int × List Int :=
  let regA := ls[0]!.drop 12 |>.toInt?.getD 0
  let regB := ls[1]!.drop 12 |>.toInt?.getD 0
  let regC := ls[2]!.drop 12 |>.toInt?.getD 0

  let programLine := ls[4]!.drop 9
  let program := programLine.split (· == ',') |>.filterMap (·.toInt?)

  (regA, regB, regC, program)

def combo (a : Int) (b : Int) (c : Int) (arg : Int) : Int :=
  if arg < 4 then
    arg
  else
    match arg with
    | 4 => a
    | 5 => b
    | 6 => c
    | _ => 0

def adv (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int :=
  let v := combo a b c arg
  let dv := (2 : Nat) ^ v.toNat
  ⟨(a / dv), b, c, (p + 2)⟩

def bxl (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int :=
  ⟨a, b.toNat ^^^ arg.toNat, c, (p + 2)⟩

def bst (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int :=
  let v := combo a b c arg
  ⟨a, v % 8, c, (p + 2)⟩

def jnz (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int :=
  if a == 0 then
    ⟨a, b, c, (p + 2)⟩
  else
    ⟨a, b, c, arg⟩

def bxc (a : Int) (b : Int) (c : Int) (p : Int) (_ : Int) : Int × Int × Int × Int :=
  ⟨a, b.toNat ^^^ c.toNat, c, (p + 2)⟩

def out (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int × String :=
  let v := combo a b c arg
  ⟨a, b, c, (p + 2), s!"{v % 8}"⟩

def bdv (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int :=
  let v := combo a b c arg
  let dv := (2 : Nat) ^ v.toNat
  ⟨a, (a / dv), c, (p + 2)⟩

def cdv (a : Int) (b : Int) (c : Int) (p : Int) (arg : Int) : Int × Int × Int × Int :=
  let v := combo a b c arg
  let dv := (2 : Nat) ^ v.toNat
  ⟨a, b, (a / dv), (p + 2)⟩

def executeStep (a b c p : Int) (op arg : Int) : Int × Int × Int × Int × Option String :=
  match op with
  | 0 => let ⟨ra, rb, rc, rp⟩ := adv a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | 1 => let ⟨ra, rb, rc, rp⟩ := bxl a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | 2 => let ⟨ra, rb, rc, rp⟩ := bst a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | 3 => let ⟨ra, rb, rc, rp⟩ := jnz a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | 4 => let ⟨ra, rb, rc, rp⟩ := bxc a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | 5 => let ⟨ra, rb, rc, rp, outStr⟩ := out a b c p arg; ⟨ra, rb, rc, rp, some outStr⟩
  | 6 => let ⟨ra, rb, rc, rp⟩ := bdv a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | 7 => let ⟨ra, rb, rc, rp⟩ := cdv a b c p arg; ⟨ra, rb, rc, rp, none⟩
  | _ => ⟨a, b, c, p + 2, none⟩

partial def perform (val: Int) (program : List Int) : IO Int := do
    let mut a : Int := val
    let mut b : Int := 0
    let mut c : Int := 0
    let mut p : Int := 0
    while p + 1 < program.length do
      let op := program[p.toNat]!
      let arg := program[p.toNat + 1]!
      let ⟨ra, rb, rc, rp, _⟩ := executeStep a b c p op arg
      a := ra; b := rb; c := rc; p := rp
    return b % 8

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let (regA, regB, regC, program) := parseInput ls
    let mut a : Int := regA
    let mut b : Int := regB
    let mut c : Int := regC
    let mut p : Int := 0
    let mut output : List String := []
    while p + 1 < program.length do
      let op := program[p.toNat]!
      let arg := program[p.toNat + 1]!
      let ⟨ra, rb, rc, rp, outOpt⟩ := executeStep a b c p op arg
      a := ra; b := rb; c := rc; p := rp
      match outOpt with
      | some outStr => output := outStr :: output
      | none => pure ()

    let result := ",".intercalate output.reverse
    IO.println s!"Result_1={result}"

    let goals := program.reverse
    let mut solutions : List Int := [0]
    for i in [0 : goals.length] do
      let mut nextSolutions : List Int := []
      for s in solutions do
        let start : Int := if s == 0 then 1 else 0
        for v in [start.toNat : 8] do
          let val := 8 * s + v
          let oneCycle := program.take (program.length - 4)
          let x ← perform val oneCycle
          if x == goals[i]! then
            nextSolutions := [val] ++ nextSolutions
      solutions := nextSolutions.eraseDups
    let res_2 := solutions.min?.getD 0
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day17 <input-file-path>"
    return 1
