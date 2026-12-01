module

public import Aoc2026.Core
import Aoc2026.Help
import Std.Data.HashMap

abbrev Input := List Nat

def parse (i: String) : Input :=
  i.lines.toList
    |>.map (·.toNat!)

def counts (i: Input) : Std.HashMap Nat Nat :=
  i.foldl (init := {}) fun acc x =>
    acc.insert x (acc.getD x 0 + 1)

def silver (i: Input) :=
  counts i
    |>.toList
    |> topK 3 (·.2 ≥ ·.2)
    |>.map Prod.fst
    |>.prod

def gold (i: Input) :=
  counts i
    |>.toList
    |> topK 3 (·.2 ≤ ·.2)
    |>.map Prod.fst
    |>.prod

public def day1 : Day := .parsed parse
  (silver := silver)
  (gold := gold)
