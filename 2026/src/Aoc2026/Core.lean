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
