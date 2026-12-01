module

public import Aoc2026.Core
import Aoc2026.Help
import Std.Data.HashMap

abbrev Input := List Nat
abbrev Prepared := List (Nat × Nat)

def parse (i: String) : Input :=
  i.lines.toList
    |>.map (·.toNat!)

def counts (i: Input) : Prepared :=
  i.foldl (init := (∅ : Std.HashMap Nat Nat)) (fun acc x =>
    acc.insert x (acc.getD x 0 + 1))
  |>.toList

def silver (c: Prepared) :=
  c
    |> topK 3 (·.2 ≥ ·.2)
    |>.map Prod.fst
    |>.prod

def gold (c: Prepared) :=
  c
    |> topK 3 (·.2 ≤ ·.2)
    |>.map Prod.fst
    |>.prod

public def day1 : Day where
  σ := Prepared
  prepare := counts ∘ parse
  silver := silver
  gold := gold
