module

public import Aoc2026.Core

abbrev Input := Bool
abbrev Prepared := Input

def parse (i: String) : Input :=
  i == ""

def silver (i: Prepared) : Nat :=
  if i then 0 else 1

def gold (i: Prepared) : Nat :=
  if i then 1 else 0

public def day0 : Day where
  σ := Prepared
  prepare := parse
  silver := silver
  gold := gold
