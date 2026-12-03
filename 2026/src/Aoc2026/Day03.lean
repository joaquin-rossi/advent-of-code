module

import Std.Data.Iterators
meta import Aoc2026.Util.Matrix
public import Aoc2026.Core
public import Aoc2026.Util.Matrix

namespace Day03

def position : Char -> Bool
  | '#' => true
  | '.' => false
  | c => panic! s!"invalid position: {c}"

abbrev Prepared := Matrix Bool

def prepare (i : String) : Prepared :=
  let rows := i.lines
    |>.map (·.chars.toArray.map position)
    |>.toList
  Matrix.ofRows! rows

def silver (m : Prepared) : Nat :=
  m
    |>.mapIntIdx (λ i j x =>
      if x then
        let maxS := min (m.cols - j) (m.rows - i)
        let range := ((1 : Int)...maxS).toList

        range.countP λ s =>
          m[(i, j + s)]?.getD false
            ∧ m[(i + s, j)]?.getD false
            ∧ m[(i + s, j + s)]?.getD false
      else
        0
    )
    |>.sum

#guard silver (prepare (example_input "03-a")) == 1
#guard silver (prepare (example_input "03-b")) == 1
#guard silver (prepare (example_input "03-c")) == 1
#guard silver (prepare (example_input "03-d")) == 1
#guard silver (prepare (example_input "03-e")) == 2
#guard silver (prepare (example_input "03-f")) == 2
#guard silver (prepare (example_input "03-g")) == 2
#guard silver (prepare (example_input "03-h")) == 2
#guard silver (prepare (example_input "03-i")) == 5
#guard silver (prepare (example_input "03-j")) == 30

def gold (m : Prepared) :=
  m
    |>.mapIntIdx (λ i j x =>
      if x then
        let rangeI := ((0 : Int)...(m.rows - i)).toList
        let rangeJ := ((1 : Int)...(m.cols - j)).toList
        let range := rangeI.flatMap λ a => rangeJ.map (a, ·)

        range.countP λ (si, sj) =>
          m[(i + si, j + sj)]?.getD false
            ∧ m[(i + sj, j - si)]?.getD false
            ∧ m[(i + sj + si, j - si + sj)]?.getD false
      else
        0
    )
    |>.sum

#guard gold (prepare (example_input "03-k")) == 1
#guard gold (prepare (example_input "03-l")) == 1
#guard gold (prepare (example_input "03-m")) == 1
#guard gold (prepare (example_input "03-n")) == 1
#guard gold (prepare (example_input "03-o")) == 6
#guard gold (prepare (example_input "03-p")) == 6
#guard gold (prepare (example_input "03-q")) == 5
#guard gold (prepare (example_input "03-r")) == 196

public def day : Day where
  σ := Prepared
  prepare := prepare
  silver := silver
  gold := gold

end Day03
