module

import Std.Data.HashMap
import Aoc2026.Core
import Aoc2026.Day01
import Aoc2026.Day02
import Aoc2026.Day03

def days : Std.HashMap Nat Day := .ofList [
  (1, Day01.day),
  (2, Day02.day),
  (3, Day03.day),
]

def runPart {σ : Type}
    (name : String) (part : Option (DayPart σ)) (input : σ)
    : IO Unit :=
  IO.println <|
  match part with
  | none   => s!"{name}: not implemented"
  | some f =>
    let value := f.run input
    s!"{name}: {value}"

public def main (args : List String) : IO UInt32 := do
  let [arg] := args
    | IO.eprintln "usage: aoc-2026 <day> < input.txt"; return 1
  let some day := arg.toNat?.bind (days[·]?)
    | IO.eprintln s!"day not implemented: {arg}"; return 1
  let input ← (← IO.getStdin).readToEnd

  let input' := day.prepare input
  runPart "silver" day.silver input'
  runPart "gold" day.gold input'
  return 0
