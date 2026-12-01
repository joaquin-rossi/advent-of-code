module

public import Aoc2026.Core

abbrev Input := Bool

def parse (i: String) : Input :=
  i == ""

def silver (i: Input) : Nat :=
  if i then 0 else 1

def gold (i: Input) : Nat :=
  if i then 1 else 0

public def day0 : Day := .parsed parse
  (silver := silver)
  (gold := gold)
