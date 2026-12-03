module

public structure DayPart (σ : Type) where
  run : σ → String

public instance {α β : Type} [ToString β] : CoeOut (α → β) (DayPart α) where
  coe f := ⟨toString ∘ f⟩

public structure Day where
  σ : Type
  prepare : String → σ
  silver : Option (DayPart σ) := none
  gold : Option (DayPart σ) := none

/-- `example_input "02-a"` includes `input/example02-a.txt` at compile time. -/
macro "example_input " name:str : term =>
  let path := Lean.Syntax.mkStrLit s!"../../input/example{name.getString}.txt"
  `(include_str $path)
