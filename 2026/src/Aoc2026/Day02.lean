module

public import Aoc2026.Core
import Std.Data.HashMap

abbrev Prepared := Array Nat

def color : Char -> Nat
  | 'r' => 0
  | 'o' => 1
  | 'y' => 2
  | 'g' => 3
  | 'b' => 4
  | 'v' => 5
  | _ => panic! "invalid char"

def prepare (i : String) : Prepared :=
  i
    |>.trimAscii.chars.toArray
    |>.map color

def steps (old new : Nat) : Nat :=
  if old < new then
    new - old
  else
    6 - (old - new)

def silver (i : Prepared) :=
  i
    |>.foldl (init := (0, [])) (fun acc new =>
      let (old, out) := acc
      let s := steps old new
      (new, s :: out)
    )
    |>.snd
    -- |>.reverse
    |>.sum

def gold (i : Prepared) :=
  let m := i.foldl (init := (∅ : Std.HashMap Nat Nat)) fun acc x =>
    acc.insert x (acc.getD x 0 + 1)

  let order := #[0, 5, 4, 3, 2, 1]
  let i' := order.flatMap fun x => Array.replicate (m.getD x 0) x

  silver i'

public def day2 : Day where
  σ := Prepared
  prepare := prepare
  silver := silver
  gold := gold
