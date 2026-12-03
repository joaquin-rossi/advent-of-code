module

public structure Matrix (α : Type) where
  rows : Nat
  cols : Nat
  data : Array α
  h_size : data.size = rows * cols

public instance {α} : Inhabited (Matrix α) where
  default := { rows := 0, cols := 0, data := #[], h_size := rfl }

public instance {α} [ToString α] : ToString (Matrix α) where
  toString p := toString p.data

public instance {α} : GetElem (Matrix α) (Nat × Nat) α (λ M p => p.1 < M.rows ∧ p.2 < M.cols) where
  getElem M p h_bounds :=
    let idx := p.1 * M.cols + p.2
    have h : idx < M.data.size := by
      rw [M.h_size]
      calc idx
        _ = p.1 * M.cols + p.2 := rfl
        _ < p.1 * M.cols + M.cols := Nat.add_lt_add_left h_bounds.2 _
        _ = (p.1 + 1) * M.cols := by rw [Nat.succ_mul]
        _ ≤ M.rows * M.cols := Nat.mul_le_mul_right M.cols h_bounds.1
    M.data[idx]

public instance {α} : GetElem (Matrix α) (Int × Int) α
    (λ M p => 0 ≤ p.1 ∧ p.1 < M.rows ∧ 0 ≤ p.2 ∧ p.2 < M.cols) where
  getElem M p h :=
    M[(p.1.toNat, p.2.toNat)]'(by
      have ⟨_, _, _, _⟩ : 0 ≤ p.1 ∧ p.1 < M.rows ∧ 0 ≤ p.2 ∧ p.2 < M.cols := h
      show p.1.toNat < M.rows ∧ p.2.toNat < M.cols
      constructor <;> omega)

public def Matrix.replicate {α} (rows cols : Nat) (v : α) : Matrix α where
  rows := rows
  cols := cols
  data := Array.replicate (rows * cols) v
  h_size := Array.size_replicate

public def Matrix.ofRows? {α} (rowList : List (Array α)) : Option (Matrix α) :=
  match rowList with
  | [] => some { rows := 0, cols := 0, data := #[], h_size := rfl }
  | r :: _ =>
    if h : ∀ row ∈ rowList, row.size = r.size then
      let rec go : (l : List (Array α)) → (∀ x ∈ l, x.size = r.size) →
          { a : Array α // a.size = l.length * r.size }
        | [], _ => ⟨#[], by simp⟩
        | x :: xs, hl =>
          let rest := go xs λ y hy => hl y (List.mem_cons_of_mem x hy)
          ⟨x ++ rest.1, by simp [hl x (List.mem_cons_self ..), rest.2, Nat.succ_mul, Nat.add_comm]⟩
      let flat := go rowList h
      some {
        rows := rowList.length,
        cols := r.size,
        data := flat.1,
        h_size := flat.2
      }
    else
      none

public def Matrix.ofRows! {α} (rowList : List (Array α)) : Matrix α :=
  match Matrix.ofRows? rowList with
  | some m => m
  | none   => panic! "Matrix.ofRows!: rows have different lengths"

public def Matrix.map {α β} (f : α → β) (m : Matrix α) : Matrix β where
  rows := m.rows
  cols := m.cols
  data := m.data.map f
  h_size := by
    rw [Array.size_map]
    exact m.h_size

public def Matrix.mapIdx {α β} (f : Nat -> Nat -> α → β) (m : Matrix α) : Matrix β where
  rows := m.rows
  cols := m.cols
  data := m.data.mapIdx λ i x => f (i / m.cols) (i % m.cols) x
  h_size := by
    rw [Array.size_mapIdx]
    exact m.h_size

public def Matrix.mapIntIdx {α β} (f : Int -> Int -> α → β) (m : Matrix α) : Matrix β :=
  m.mapIdx λ i j x => f i j x

public def Matrix.foldl {α β} (f : β -> α -> β) (init : β) (m : Matrix α) : β :=
  m.data.foldl (init := init) λ acc x => f acc x

public def Matrix.foldlIdx {α β} (f : β -> Nat -> Nat -> α -> β) (init : β) (m : Matrix α) : β :=
  m.data.zipIdx.foldl (init := init) λ acc (x, i) =>
    f acc (i / m.cols) (i % m.cols) x

public def Matrix.foldlIntIdx {α β} (m : Matrix α) (f : β → Int -> Int -> α → β) (init : β) : β :=
  m.foldlIdx (init := init) λ acc x i j => f acc x i j

public def Matrix.sum {α} [Add α] [Zero α] (m : Matrix α) : α := m.data.sum
