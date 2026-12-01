module

public import Aoc2026.Core

abbrev Prepared := Bool

def prepare (i : String) : Prepared :=
  i == ""

def silver (i : Prepared) : Nat :=
  if i then 0 else 1

def gold (i : Prepared) : Nat :=
  if i then 1 else 0

public def day0 : Day where
  σ := Prepared
  prepare := prepare
  silver := silver
  gold := gold
