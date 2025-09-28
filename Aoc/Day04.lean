import Aoc.Lib.Algorithm
import Aoc.Lib.IO

def part_1 (ls : List String) : Nat :=
  Id.run do
    let y := ls.length
    let x := ls[0]!.length
    let dir : List (Int × Int) := [(1, 0), (1, 1), (0, 1), (-1, 1), (-1, 0), (-1, -1), (0, -1), (1, -1)]
    let mut acc := 0
    for a in [0 : x] do
      for b in [0 : y] do
        if ls[a]!.get! ⟨b⟩ == 'X' then
          for ⟨d_1, d_2⟩  in dir do
            let e_1 := a + 3 * d_1
            let e_2 := b + 3 * d_2
            if 0 <= e_1 && e_1 < x && 0 <= e_2 && e_2 < y then
              if ls[Int.toNat (a + 1 * d_1)]!.get! ⟨Int.toNat (b + 1 * d_2)⟩ == 'M' then
                if ls[Int.toNat (a + 2 * d_1)]!.get! ⟨Int.toNat (b + 2 * d_2)⟩ == 'A' then
                  if ls[Int.toNat (a + 3 * d_1)]!.get! ⟨Int.toNat (b + 3 * d_2)⟩ == 'S' then
                    acc := acc + 1
    return acc

def part_2 (ls : List String) : Nat :=
  Id.run do
    let y := ls.length
    let x := ls[0]!.length
    let mut acc := 0
    for a in [1 : x - 1] do
      for b in [1 : y - 1] do
        if ls[a]!.get! ⟨b⟩ == 'A' then
          if ((ls[Int.toNat (a + 1)]!.get! ⟨Int.toNat (b + 1)⟩ == 'M' &&
            ls[Int.toNat (a - 1)]!.get! ⟨Int.toNat (b - 1)⟩ == 'S') ||
              (ls[Int.toNat (a + 1)]!.get! ⟨Int.toNat (b + 1)⟩ == 'S' &&
                ls[Int.toNat (a - 1)]!.get! ⟨Int.toNat (b - 1)⟩ == 'M'))
                &&
                ((ls[Int.toNat (a + 1)]!.get! ⟨Int.toNat (b - 1)⟩ == 'M' &&
            ls[Int.toNat (a - 1)]!.get! ⟨Int.toNat (b + 1)⟩ == 'S') ||
              (ls[Int.toNat (a + 1)]!.get! ⟨Int.toNat (b - 1)⟩ == 'S' &&
                ls[Int.toNat (a - 1)]!.get! ⟨Int.toNat (b + 1)⟩ == 'M')) then
                acc := acc + 1
    return acc

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let res_1 := part_1 ls
    let res_2 := part_2 ls
    IO.eprintln s!"Result_1={res_1}"
    IO.eprintln s!"Result_1={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day04 <input-file-path>"
    return 1
