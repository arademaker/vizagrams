/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams

/-!
# The laws of diagram trees

- `𝕋` is a lawful monad, and its fold `mcata` is the only map that agrees with its algebra.
- `flat_bind`: replacing marks and then drawing is drawing with the replacements drawn.
- Once drawn, diagrams form a monoid: `flat_add_assoc`, `flat_add_nil` (the neutral element
  on the right).

Without CSLib or Mathlib.
-/

open FreeMonad GraphicalMark GraphicalPrimitive

universe u v w
variable {α β γ : Type u}

theorem bind_eq (t : 𝕋 α) (f : α → 𝕋 β) : t >>= f = t.mcata f (fun | .comp a b => .comp a b | .act h a => .act h a) := by
  show μ (𝕋.map f t) = _
  induction t with
  | pure a => rfl
  | comp a b iha ihb => simp [𝕋.map, μ, 𝕋.mcata, iha, ihb]
  | act h a ih => simp [𝕋.map, μ, 𝕋.mcata, ih]

instance : LawfulMonad 𝕋 := LawfulMonad.mk'
  (id_map := fun t => by
    show 𝕋.map id t = t
    induction t with
    | pure a => rfl
    | comp a b iha ihb => simp [𝕋.map, iha, ihb]
    | act h a ih => simp [𝕋.map, ih])
  (pure_bind := fun a f => rfl)
  (bind_assoc := fun t f g => by
    simp only [bind_eq]
    induction t with
    | pure a => rfl
    | comp a b iha ihb => simp [𝕋.mcata, iha, ihb]
    | act h a ih => simp [𝕋.mcata, ih])
  (bind_pure_comp := fun f t => by
    show μ (𝕋.map _ t) = 𝕋.map f t
    induction t with
    | pure a => rfl
    | comp a b iha ihb => simp [𝕋.map, μ, iha, ihb]
    | act h a ih => simp [𝕋.map, μ, ih])

/-- The fold is unique. -/
theorem mcata_unique {β : Type v} (leaf : α → β) (ρ : F β → β) (k : 𝕋 α → β)
    (hp : ∀ a, k (.pure a) = leaf a)
    (hc : ∀ a b, k (.comp a b) = ρ (.comp (k a) (k b)))
    (ha : ∀ h a, k (.act h a) = ρ (.act h (k a))) : k = 𝕋.mcata leaf ρ := by
  funext t
  induction t with
  | pure a => exact hp a
  | comp a b iha ihb => simp [𝕋.mcata, hc, iha, ihb]
  | act h a ih => simp [𝕋.mcata, ha, ih]

/-- Fusion: substituting and then folding is folding with the folded leaves. -/
theorem mcata_bind {γ : Type v} (leaf : β → γ) (ρ : F γ → γ) (t : 𝕋 α) (f : α → 𝕋 β) :
    (t >>= f).mcata leaf ρ = t.mcata (fun a => (f a).mcata leaf ρ) ρ := by
  rw [bind_eq]
  induction t with
  | pure a => rfl
  | comp a b iha ihb => simp [𝕋.mcata, iha, ihb]
  | act h a ih => simp [𝕋.mcata, ih]

theorem flat_eq (t : 𝕋 Mark) : flat t = t.mcata Mark.flatten alg := by
  show 𝕋.mcata id alg (μ (t.map Mark.θ)) = _
  induction t with
  | pure a => rfl
  | comp a b iha ihb => simp [𝕋.map, μ, 𝕋.mcata, iha, ihb]
  | act h a ih => simp [𝕋.map, μ, 𝕋.mcata, ih]

/-- Compositionality: replacing marks and drawing is drawing with the replacements drawn. -/
theorem flat_bind (t : 𝕋 Mark) (f : Mark → 𝕋 Mark) :
    flat (t >>= f) = t.mcata (fun m => flat (f m)) alg := by
  simp only [flat_eq, mcata_bind]

/-- Diagrams form a monoid once drawn. -/
theorem flat_add_assoc (a b c : 𝕋 Mark) : flat (a + b + c) = flat (a + (b + c)) := by
  show flat (.comp (.comp a b) c) = flat (.comp a (.comp b c))
  simp [flat_eq, 𝕋.mcata, alg, Compose.compose, Array.append_assoc]
theorem flat_add_nil (a : 𝕋 Mark) : flat (a + NilD) = flat a := by
  show flat (.comp a NilD) = flat a
  have h : flat NilD = #[] := rfl
  simp only [flat_eq] at *
  simp [𝕋.mcata, alg, Compose.compose, h]
#print axioms flat_bind
#print axioms flat_add_nil
