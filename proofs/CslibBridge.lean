/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams
import Cslib.Foundations.Data.PFunctor.Free
import Cslib.Foundations.Data.PFunctor.Free.Fold

/-!
# `𝕋` is CSLib's free monad of a polynomial functor

`F X = X × X + ℍ × X` is a polynomial functor: its operations are `comp`, with two arguments,
and `act h`, with one. `𝕋` is the free monad of `F`, that is, `PFunctor.FreeM P`.
-/

open FreeMonad GraphicalMark GraphicalPrimitive

namespace CslibBridge

universe u v

/-- The operations of a diagram: composition, and a transformation for each `h : ℍ`. -/
inductive Op where
  | comp
  | act (h : ℍ)

/-- The number of arguments of each operation. -/
def Op.arity : Op → Nat
  | .comp => 2
  | .act _ => 1

/-- `F` as a polynomial functor. -/
def P : PFunctor.{0, 0} := ⟨Op, fun o => Fin o.arity⟩

variable {α β : Type u}

/-- A diagram as a CSLib tree. -/
def toFreeM : 𝕋 α → P.FreeM α
  | .pure a => .pure a
  | .comp x y => .liftBind (P := P) Op.comp fun i : Fin 2 =>
      match i with | 0 => toFreeM x | 1 => toFreeM y
  | .act h x => .liftBind (P := P) (Op.act h) fun _ => toFreeM x

/-- A CSLib tree as a diagram. -/
def ofFreeM : P.FreeM α → 𝕋 α
  | .pure a => .pure a
  | .liftBind Op.comp k => .comp (ofFreeM (k (0 : Fin 2))) (ofFreeM (k (1 : Fin 2)))
  | .liftBind (Op.act h) k => .act h (ofFreeM (k (0 : Fin 1)))

theorem of_to (t : 𝕋 α) : ofFreeM (toFreeM t) = t := by
  induction t with
  | pure a => rfl
  | comp x y hx hy => simp only [toFreeM, ofFreeM, hx, hy]
  | act h x hx => simp only [toFreeM, ofFreeM, hx]

theorem to_of : (t : P.FreeM α) → toFreeM (ofFreeM t) = t
  | .pure a => rfl
  | .liftBind Op.comp k => by
    simp only [ofFreeM, toFreeM]
    congr 1; funext (i : Fin 2)
    match i with
    | 0 => exact to_of (k (0 : Fin 2))
    | 1 => exact to_of (k (1 : Fin 2))
  | .liftBind (Op.act h) k => by
    simp only [ofFreeM, toFreeM]
    congr 1; funext (i : Fin 1)
    match i with
    | 0 => exact to_of (k (0 : Fin 1))

/-- The isomorphism of `𝕋` with CSLib's free monad. -/
def equiv : 𝕋 α ≃ P.FreeM α := ⟨toFreeM, ofFreeM, of_to, to_of⟩

/-- It is an isomorphism of monads: it keeps `pure` (by definition) and `bind`. -/
theorem toFreeM_bind (t : 𝕋 α) (f : α → 𝕋 β) :
    toFreeM (t >>= f) = (toFreeM t).bind fun a => toFreeM (f a) := by
  show toFreeM (μ (𝕋.map f t)) = _
  induction t with
  | pure a => rfl
  | comp x y hx hy =>
    simp only [𝕋.map, μ, toFreeM, PFunctor.FreeM.bind, hx, hy]
    congr 1; funext (i : Fin 2)
    match i with
    | 0 => rfl
    | 1 => rfl
  | act h x hx => simp only [𝕋.map, μ, toFreeM, PFunctor.FreeM.bind, hx]

/-- An algebra of `F` as an algebra of the polynomial functor. -/
def algP {γ : Type v} (ρ : F γ → γ) : (a : P.A) → (P.B a → γ) → γ
  | Op.comp, k => ρ (.comp (k (0 : Fin 2)) (k (1 : Fin 2)))
  | Op.act h, k => ρ (.act h (k (0 : Fin 1)))

/-- `mcata` is CSLib's fold. -/
theorem mcata_eq_foldFreeM {γ : Type v} (leaf : α → γ) (ρ : F γ → γ) (t : 𝕋 α) :
    t.mcata leaf ρ = (toFreeM t).foldFreeM leaf (algP ρ) := by
  induction t with
  | pure a => rfl
  | comp x y hx hy => simp only [𝕋.mcata, hx, hy]; rfl
  | act h x hx => simp only [𝕋.mcata, hx]; rfl

/-- Substituting and then folding is folding with the folded leaves: from CSLib's
`foldFreeM_bind`. -/
theorem mcata_bind {γ : Type v} (leaf : β → γ) (ρ : F γ → γ) (t : 𝕋 α) (f : α → 𝕋 β) :
    (t >>= f).mcata leaf ρ = t.mcata (fun a => (f a).mcata leaf ρ) ρ := by
  simp only [mcata_eq_foldFreeM, toFreeM_bind, PFunctor.FreeM.foldFreeM_bind]

end CslibBridge

#print axioms CslibBridge.equiv
#print axioms CslibBridge.toFreeM_bind
#print axioms CslibBridge.mcata_bind
