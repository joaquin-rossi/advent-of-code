module

public import Aoc2026.Core
import Std.Data.HashMap

namespace Day02

abbrev Color.count := 6
abbrev Color := Fin Color.count

def Color.ofChar : Char -> Color
  | 'r' => 0
  | 'o' => 1
  | 'y' => 2
  | 'g' => 3
  | 'b' => 4
  | 'v' => 5
  | c => panic! s!"invalid color: {c}"

abbrev start : Color := 0

abbrev Prepared := Array Color

def prepare (i : String) : Prepared :=
  i
    |>.trimAscii.chars.toArray
    |>.map Color.ofChar

def steps (old new : Color) : Nat :=
  (new - old - 1).val + 1

theorem steps_range : ∀ a b : Color, 1 ≤ steps a b ∧ steps a b ≤ Color.count := by
  decide

theorem steps_lands : ∀ a b : Color, a + Fin.ofNat _ (steps a b) = b := by
  decide

def silver (i : Prepared) :=
  i
    |>.foldl (init := (start, 0)) (fun (old, out) new =>
      (new, out + steps old new)
    )
    |>.snd

#guard silver (prepare (example_input "02-a")) == 16
#guard silver (prepare (example_input "02-b")) == 11
#guard silver (prepare (example_input "02-c")) == 30
#guard silver (prepare (example_input "02-d")) == 35
#guard silver (prepare (example_input "02-e")) == 16
#guard silver (prepare (example_input "02-f")) == 21
#guard silver (prepare (example_input "02-g")) == 37
#guard silver (prepare (example_input "02-h")) == 23

def gold (i : Prepared) :=
  let m := i.foldl (init := (∅ : Std.HashMap Color Nat)) fun acc x =>
    acc.insert x (acc.getD x 0 + 1)

  let order := (Array.finRange Color.count).map (start - ·)
  let i' := order.flatMap fun x => Array.replicate (m.getD x 0) x

  silver i'

#guard gold (prepare (example_input "02-a")) == 25
#guard gold (prepare (example_input "02-b")) == 31
#guard gold (prepare (example_input "02-c")) == 31
#guard gold (prepare (example_input "02-d")) == 35
#guard gold (prepare (example_input "02-e")) == 32
#guard gold (prepare (example_input "02-f")) == 33
#guard gold (prepare (example_input "02-g")) == 55
#guard gold (prepare (example_input "02-h")) == 103

public def day : Day where
  σ := Prepared
  prepare := prepare
  silver := silver
  gold := gold

end Day02
