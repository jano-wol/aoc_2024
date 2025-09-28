import Aoc.Lib.IO

def parseInput (ls : List String) : (List String) × (List String) :=
  match ls with
  | [] => ([], [])
  | firstLine :: rest =>
    let words := firstLine.split (· == ',') |>.map String.trim
    let problems := rest.drop 1
    (words, problems)

partial def canBuild (words : List String) (problem : String) : Bool :=
  let rec helper (remaining : String) : Bool :=
    if remaining.isEmpty then
      true
    else
      words.any fun word =>
        if remaining.startsWith word then
          helper (remaining.drop word.length)
        else
          false
  helper problem

def countBuildable (words : List String) (problems : List String) : Nat :=
  problems.filter (canBuild words) |>.length

def countWays (words : List String) (problem : String) : Nat :=
  let n := problem.length
  let initDp : Array Nat := Array.replicate (n + 1) 0 |>.set! n 1

  let finalDp := (List.range n).foldl (fun dp i =>
    let pos := n - 1 - i
    let suffix := problem.drop pos
    words.foldl (fun dpInner word =>
      if suffix.startsWith word then
        let nextPos := pos + word.length
        if nextPos <= n then
          dpInner.set! pos (dpInner[pos]! + dpInner[nextPos]!)
        else
          dpInner
      else
        dpInner
    ) dp
  ) initDp

  finalDp[0]!

def countAllWays (words : List String) (problems : List String) : Nat :=
  problems.map (countWays words) |>.sum


def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let ⟨words, problems⟩ := parseInput ls
    let res_1 := countBuildable words problems
    let res_2 := countAllWays words problems
    IO.println s!"Result_1={res_1}"
    IO.println s!"Result_2={res_2}"
    return 0
  | _ =>
    IO.eprintln "Usage: day19 <input-file-path>"
    return 1
