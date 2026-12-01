module

public abbrev DayPart := String → String

public structure Day where
  silver : Option DayPart := none
  gold : Option DayPart := none

/--
  A part that takes the already-parsed input.
  Any `α → β` with `ToString β` is coerced into a `DayParsedPart α`.
  -/
public structure DayParsedPart (α : Type) where
  run : Option (α → String) := none

public instance {α β : Type} [ToString β] : CoeOut (α → β) (DayParsedPart α) where
  coe f := ⟨toString ∘ f⟩

public def Day.parsed {α : Type}
    (parse : String → α)
    (silver : DayParsedPart α := {})
    (gold : DayParsedPart α := {})
    : Day
  where
  silver := silver.run.map (· ∘ parse)
  gold := gold.run.map (· ∘ parse)
