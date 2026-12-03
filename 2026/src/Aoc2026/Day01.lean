module

public import Aoc2026.Core
import Std.Data.HashMap

namespace Day01

abbrev Prepared := Array (Nat × Nat)

def prepare (i : String) : Prepared :=
  i.lines
  |>.fold (init := (∅ : Std.HashMap Nat Nat)) (fun acc l =>
    let x := l.toNat!
    acc.insert x (acc.getD x 0 + 1))
  |>.toArray

def topK {α : Type} (k : Nat) (cmp : α → α → Bool) (xs : Array α) : List α :=
  let rec insertTop (x : α) : List α → List α
    | [] => [x]
    | y :: ys =>
      if cmp x y then x :: y :: ys
      else y :: insertTop x ys

  xs.foldl (init := []) fun acc x =>
    (insertTop x acc).take k

def silver (i : Prepared) :=
  i
    |> topK 3 (·.2 ≥ ·.2)
    |>.map Prod.fst
    |>.prod

#guard silver (prepare (example_input "01")) == 186276

def gold (i : Prepared) :=
  i
    |> topK 3 (·.2 ≤ ·.2)
    |>.map Prod.fst
    |>.prod

#guard gold (prepare (example_input "01")) == 193050

public def day : Day where
  σ := Prepared
  prepare := prepare
  silver := silver
  gold := gold

end Day01
