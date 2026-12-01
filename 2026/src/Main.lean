module

import Std.Data.HashMap
import Aoc2026.Core
import Aoc2026.Day00
import Aoc2026.Day01

def days : Std.HashMap Nat Day := .ofList [
  (0, day0),
  (1, day1),
]

def runPart (name : String) (part : Option DayPart) (input : String) : IO Unit :=
  match part with
  | some f => IO.println s!"{name}: {f input}"
  | none   => IO.println s!"{name}: not implemented"

public def main (args : List String) : IO UInt32 := do
  let [arg] := args
    | IO.eprintln "usage: aoc-2026 <day> < input.txt"; return 1
  let some day := arg.toNat? >>= (days[·]?)
    | IO.eprintln s!"day not implemented: {arg}"; return 1
  let input ← (← IO.getStdin).readToEnd

  runPart "silver" day.silver input
  runPart "gold" day.gold input
  return 0
