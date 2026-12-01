module

public import Aoc2026.Core
import Aoc2026.Help
import Std.Data.HashMap

abbrev Prepared := Array (Nat × Nat)

def prepare (i : String) : Prepared :=
  i.lines
  |>.fold (init := (∅ : Std.HashMap Nat Nat)) (fun acc l =>
    let x := l.toNat!
    acc.insert x (acc.getD x 0 + 1))
  |>.toArray

def silver (i : Prepared) :=
  i
    |>.topK 3 (·.2 ≥ ·.2)
    |>.map Prod.fst
    |>.prod

def gold (i : Prepared) :=
  i
    |>.topK 3 (·.2 ≤ ·.2)
    |>.map Prod.fst
    |>.prod

public def day1 : Day where
  σ := Prepared
  prepare := prepare
  silver := silver
  gold := gold
