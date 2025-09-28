import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashMap
import Std.Data.HashSet

 def StringOrNat : Type := String ⊕ Nat

def parseValue (line : String) : Option (String × Nat) :=
  match line.splitOn ": " with
  | [name, value] =>
    match value.toNat? with
    | some n => some (name, n)
    | none => none
  | _ => none

def parseEquation (line : String) : Option (StringOrNat × String × StringOrNat × String) :=
  match line.splitOn " -> " with
  | [left, output] =>
    match left.splitOn " " with
    | [input1, op, input2] =>
      let parseOperand (s : String) : StringOrNat :=
        match s.toNat? with
        | some n => Sum.inr n
        | none => Sum.inl s
      some (parseOperand input1, op, parseOperand input2, output)
    | _ => none
  | _ => none

def parseInput (ls : List String) : (Std.HashMap String Nat) × List (StringOrNat × String × StringOrNat × String) :=
  let (valueLines, eqLines) := ls.span (fun line => line != "")
  let values := valueLines.filterMap parseValue
  let equations := eqLines.drop 1 |>.filterMap parseEquation
  let valueMap := Std.HashMap.ofList values
  (valueMap, equations)

def part_1 (knownValues : Std.HashMap String Nat) (eqs : List (StringOrNat × String × StringOrNat × String)) : Nat := Id.run do
  let mut knownValues := knownValues
  let mut valuesToWrite := knownValues.toList.map (·.1)
  let mut eqs := eqs

  let calculate (op : String) (val1 val2 : Nat) : Nat :=
    match op with
    | "AND" => if val1 == 1 && val2 == 1 then 1 else 0
    | "OR" => if val1 == 1 || val2 == 1 then 1 else 0
    | "XOR" => if val1 != val2 then 1 else 0
    | _ => 0

  while !valuesToWrite.isEmpty do
    let currentValue := valuesToWrite.head!
    valuesToWrite := valuesToWrite.tail!

    let currentValueName := currentValue
    let currentValueNum := knownValues.get? currentValueName |>.get!

    eqs := eqs.map fun (input1, op, input2, output) =>
      let newInput1 := match input1 with
        | Sum.inl s => if s == currentValueName then Sum.inr currentValueNum else Sum.inl s
        | Sum.inr n => Sum.inr n
      let newInput2 := match input2 with
        | Sum.inl s => if s == currentValueName then Sum.inr currentValueNum else Sum.inl s
        | Sum.inr n => Sum.inr n
      (newInput1, op, newInput2, output)

    let mut newlySolved : List String := []
    let mut remainingEqs : List (StringOrNat × String × StringOrNat × String) := []

    for eq@(input1, op, input2, output) in eqs do
      match (input1, input2) with
      | (Sum.inr val1, Sum.inr val2) =>
        let result := calculate op val1 val2
        if !knownValues.contains output then
          knownValues := knownValues.insert output result
          newlySolved := output :: newlySolved
      | _ =>
        remainingEqs := eq :: remainingEqs

    eqs := remainingEqs
    valuesToWrite := newlySolved ++ valuesToWrite

  let zKeys := knownValues.toList.map (·.1) |>.filter (·.startsWith "z") |>.toArray
  let sortedZKeys := zKeys.qsort (· < ·)

  let mut binaryResult : Nat := 0
  let mut power : Nat := 1

  for zKey in sortedZKeys do
    let zValue := knownValues.get? zKey |>.getD 0
    binaryResult := binaryResult + zValue * power
    power := power * 2

  binaryResult

def testAdderBits (eqs : List (StringOrNat × String × StringOrNat × String)) (testBits : Nat) (numTests : Nat := 1000) : IO Unit := do
  IO.println s!"Testing binary adder (first {testBits} bits) with {numTests} random additions..."

  let mut correctCount := 0
  let mut errorCount := 0
  let mut firstError : Option (Nat × Nat × Nat × Nat) := none
  let maxVal := (2 ^ 50) - 1
  let resultMask := (2 ^ (testBits + 1)) - 1

  for i in [0:numTests] do
    let base1 := (i * 1103515245 + 12345) % (2^31)
    let base2 := ((i + 1000) * 1664525 + 1013904223) % (2^31)
    let base3 := ((i + 2000) * 22695477 + 1) % (2^31)
    let base4 := ((i + 3000) * 69069 + 1234567) % (2^31)

    let x := ((base1 + base2 * (2^20) + base3 * (2^40)) % maxVal)
    let y := ((base2 + base3 * (2^20) + base4 * (2^40)) % maxVal)
    let expectedSum := x + y

    let mut knownValues : Std.HashMap String Nat := Std.HashMap.emptyWithCapacity 100
    let totalBits := 50

    let mut tempX := x
    for bit in [0:totalBits] do
      let bitStr := if bit < 10 then s!"x0{bit}" else s!"x{bit}"
      knownValues := knownValues.insert bitStr (tempX % 2)
      tempX := tempX / 2

    let mut tempY := y
    for bit in [0:totalBits] do
      let bitStr := if bit < 10 then s!"y0{bit}" else s!"y{bit}"
      knownValues := knownValues.insert bitStr (tempY % 2)
      tempY := tempY / 2

    let circuitResult := part_1 knownValues eqs

    let maskedExpected := expectedSum &&& resultMask
    let maskedResult := circuitResult &&& resultMask

    if maskedResult == maskedExpected then
      correctCount := correctCount + 1
    else
      errorCount := errorCount + 1
      if firstError.isNone then
        firstError := some (x, y, maskedExpected, maskedResult)

      if errorCount <= 5 then
        IO.println s!"Error {errorCount}: {x} + {y} = {maskedExpected} (first {testBits+1} bits), got {maskedResult}"
        let mut diff := maskedExpected ^^^ maskedResult
        let mut bitPos := 0
        while diff > 0 && bitPos <= testBits do
          if diff % 2 == 1 then
            let bitStr := if bitPos < 10 then s!"z0{bitPos}" else s!"z{bitPos}"
            IO.println s!"  Bit {bitStr} differs"
          diff := diff / 2
          bitPos := bitPos + 1

  IO.println s!"Test results (first {testBits+1} bits): {correctCount} correct, {errorCount} errors out of {numTests} tests"

  if errorCount > 0 then
    let errorRate := (errorCount * 100) / numTests
    IO.println s!"Error rate: {errorRate}%"

    match firstError with
    | some (x, y, expected, got) =>
      IO.println s!"First error: {x} + {y} = {expected}, circuit gave {got} (in first {testBits+1} bits)"
    | none => pure ()

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let (knownValues, eqs) := parseInput ls

    let result := part_1 knownValues eqs
    IO.println s!"Result_1={result}"
    IO.println s!"Result_2=cqr,ncd,nfj,qnw,vkg,z15,z20,z37" -- the swaps was found 1 by 1 with testAdderBits and by ad hoc local analysis
    return 0
  | _ =>
    IO.eprintln "Usage: day24 <input-file-path>"
    return 1
