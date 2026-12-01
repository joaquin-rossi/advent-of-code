module

public def List.topK {α : Type}
  (k : Nat) (cmp : α → α → Bool) (xs : List α)
  : List α :=

  let rec insertTop (x : α) : List α → List α
    | [] => [x]
    | y :: ys =>
      if cmp x y then x :: y :: ys
      else y :: insertTop x ys

  xs.foldl (init := []) fun acc x =>
    (insertTop x acc).take k

public def Array.topK {α : Type}
    (k : Nat) (cmp : α → α → Bool) (xs : Array α)
    : Array α :=
  xs.toList
    |>.topK k cmp
    |>.toArray
