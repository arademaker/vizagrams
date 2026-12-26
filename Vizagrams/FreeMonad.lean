/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges, Alexandre Rademaker
-/
import Vizagrams.Prim
import Cslib.Foundations.Data.PFunctor.Free.Fold

/-!
# Free Monad for Compositional Graphics

This module implements the free monad structure `𝕋` (Tree) that provides compositional semantics
for graphical marks. It enables building complex diagrams through algebraic composition and
transformation operators.

## Core Concepts

The free monad `𝕋 α` represents a tree of operations that can be:
- **Pure values**: `𝕋.pure : α → 𝕋 α` — lift a value into the tree
- **Composition**: `𝕋.comp : 𝕋 α → 𝕋 α → 𝕋 α` — combine two trees (like `+`)
- **Transformation**: `𝕋.act : ℍ → 𝕋 α → 𝕋 α` — apply a transformation (like `*`)

## The ℍ Structure

`ℍ` (graphical transformation) bundles:
- `s : Style` — styling attributes (color, stroke, etc.)
- `g : Mat2Vec2` — geometric transformations (rotation, scaling, translation)

`ℍ` is a monoid (`ℍ.id`, `*`): `act (x * y) t` renders as `act x (act y t)`.

## Algebra and Evaluation

The free monad is "free" because it builds an abstract syntax tree of operations without
immediately evaluating them. Trees are folded with catamorphisms (`𝕋.cata`, `𝕋.mcata`);
the evaluation of diagram trees is `alg_θ = 𝕋.cata alg`:

```
𝕋 (Array Prim) → Array Prim
```

Trees of graphical marks (`𝕋 Mark`), the `+`/`*` operators on them and their evaluation
`flat` are defined in `Vizagrams.Mark`, on top of this module.

## Theoretical Foundation

This follows the free monad construction from category theory:
- `𝕋` is the free monad over the functor `F`
- `η` (eta) is the unit of the monad (pure)
- `μ` (mu) is the multiplication (join/flatten)
- `F` is a polynomial functor (`P`), and `𝕋` is CSLib's free monad over it, `PFunctor.FreeM P`.
  CSLib proves the monad laws (`LawfulMonad 𝕋`) and that a fold is the only map that agrees
  with its algebra (`PFunctor.FreeM.foldFreeM_unique`)
- `𝕋.mcata_subst`: replacing the leaves of a tree and then folding it is folding the tree with
  the replacements already folded. This is what makes diagrams compositional: the drawing of
  a diagram is made from the drawings of its parts
-/

open GraphicalPrimitive
open Sty
open LinearAlgebra

namespace FreeMonad

/--
**ℍ (Graphical Transformation)**: Combines styling and geometric transformations.

This structure represents both visual styling and spatial transformations that can be
applied to graphical marks. In the thesis this is the product `H = G × S` of the affine
group `G` and the style monoid `S`.

**Components:**
- `s : Style` — Styling attributes (fill color, stroke color, stroke width)
- `g : Mat2Vec2` — Affine transformation (rotation, scaling, translation)

**Usage:**
```lean
let redRotated : ℍ := ℍ.mk {fill_color := Color.rgb 1 0 0} (rotate (π/4))
let transformed := redRotated * myMark
```
-/
structure ℍ where
  s : Style
  g : Mat2Vec2

/-- The neutral transformation: empty style and identity map. -/
def ℍ.id : ℍ := ⟨{}, identity⟩

/-- Coerce a `Style` into `ℍ` by using the identity transformation. -/
instance : Coe Style ℍ where
  coe st := ℍ.mk st identity

/-- Coerce a geometric transformation `Mat2Vec2` into `ℍ` with empty styling. -/
instance : Coe Mat2Vec2 ℍ where
  coe Ab := ℍ.mk {} Ab

/--
Composition of graphical transformations (the monoid `H = G × S`).

`x * y` means "apply `y` first, then `x`": the geometric parts are composed
(`x.g ∘ₜ y.g`) and the styles are merged (`x.s ++ y.s`, so the inner `y.s` wins on
conflicts, matching how styles are applied to primitives). Hence
`act (x * y) t` renders exactly as `act x (act y t)`.
-/
instance : Mul ℍ where
  mul x y := ℍ.mk (x.s ++ y.s) (x.g ∘ₜ y.g)

universe u v w

/--
**F (Expression Functor)**: one layer of a diagram expression — either a composition of
two sub-expressions or a graphical transformation applied to a sub-expression.
`𝕋` is the free monad over `F`.
-/
inductive F (α : Type u) where
  | comp : α → α → F α
  | act : ℍ → α → F α

/-- `F` is a functor. -/
def F.map {α : Type u} {β : Type v} (f : α → β) : F α → F β
  | .comp x y => .comp (f x) (f y)
  | .act h x => .act h (f x)

instance : Functor F where
  map := F.map

/-- The operations of a diagram expression: composition, and a transformation for each
`h : ℍ`. -/
inductive Op where
  | comp
  | act (h : ℍ)

/-- The number of arguments of each operation. -/
def Op.arity : Op → Nat
  | .comp => 2
  | .act _ => 1

/-- `F` as a polynomial functor: `F X = X × X + ℍ × X`. -/
def P : PFunctor.{0, 0} := ⟨Op, fun o => Fin o.arity⟩

/--
**𝕋 (Free Monad Tree)**: the free monad over `F`, CSLib's free monad of a polynomial functor.
Its monad structure, its laws (`LawfulMonad`) and the theory of its fold come from CSLib.

To recurse on a tree, match on `.pure a`, `.liftBind .comp k` (the two sub-trees are `k 0` and
`k 1`) and `.liftBind (.act h) k` (the sub-tree is `k 0`).
-/
abbrev 𝕋 (α : Type u) : Type u := P.FreeM α

/-- A leaf. -/
@[match_pattern] abbrev 𝕋.pure {α : Type u} (a : α) : 𝕋 α := PFunctor.FreeM.pure a

/-- Composition node: `x + y`. -/
def 𝕋.comp {α : Type u} (x y : 𝕋 α) : 𝕋 α :=
  .liftBind (P := P) Op.comp fun i : Fin 2 => match i with | 0 => x | 1 => y

/-- Transformation node: `h * x`. -/
def 𝕋.act {α : Type u} (h : ℍ) (x : 𝕋 α) : 𝕋 α :=
  .liftBind (P := P) (Op.act h) fun _ => x

/--
**mcata (monadic catamorphism)**: fold a tree using `leaf` on the leaves and the
`F`-algebra `ρ` on the inner nodes. CSLib's `foldFreeM`.
-/
def 𝕋.mcata {α : Type u} {β : Type v} (leaf : α → β) (ρ : F β → β) : 𝕋 α → β :=
  PFunctor.FreeM.foldFreeM (P := P) leaf fun
    | Op.comp, k => ρ (.comp (k (0 : Fin 2)) (k (1 : Fin 2)))
    | Op.act h, k => ρ (.act h (k (0 : Fin 1)))

/-- Replace each leaf `a` by the tree `f a`. The same as CSLib's `bind` (`𝕋.subst_eq_bind`),
whose nodes keep their sub-trees as functions: there, each traversal of the result computes `f`
again. Here the sub-trees are computed once. -/
def 𝕋.subst {α : Type u} {β : Type v} (f : α → 𝕋 β) : 𝕋 α → 𝕋 β :=
  𝕋.mcata f fun
    | .comp x y => 𝕋.comp x y
    | .act h x => 𝕋.act h x

theorem 𝕋.subst_eq_bind {α : Type u} {β : Type v} (f : α → 𝕋 β) (t : 𝕋 α) :
    𝕋.subst f t = PFunctor.FreeM.bind t f :=
  match t with
  | .pure _ => rfl
  | .liftBind Op.comp k => by
    show 𝕋.comp (𝕋.subst f (k (0 : Fin 2))) (𝕋.subst f (k (1 : Fin 2))) = _
    rw [subst_eq_bind f (k (0 : Fin 2)), subst_eq_bind f (k (1 : Fin 2))]
    simp only [𝕋.comp, PFunctor.FreeM.bind]
    congr 1; funext (i : Fin 2)
    match i with
    | 0 => rfl
    | 1 => rfl
  | .liftBind (Op.act h) k => by
    show 𝕋.act h (𝕋.subst f (k (0 : Fin 1))) = _
    rw [subst_eq_bind f (k (0 : Fin 1))]
    simp only [𝕋.act, PFunctor.FreeM.bind]
    congr 1; funext (i : Fin 1)
    match i with
    | 0 => rfl

/-- Replacing the leaves and then folding is folding with the replacements already folded. -/
theorem 𝕋.mcata_subst {α : Type u} {β : Type v} {γ : Type w} (leaf : β → γ) (ρ : F γ → γ)
    (f : α → 𝕋 β) (t : 𝕋 α) :
    (t.subst f).mcata leaf ρ = t.mcata (fun a => (f a).mcata leaf ρ) ρ := by
  rw [𝕋.subst_eq_bind]
  exact PFunctor.FreeM.foldFreeM_bind _ _ _ _

/-- Map a function over the leaves of a tree. -/
def 𝕋.map {α : Type u} {β : Type v} (f : α → β) : 𝕋 α → 𝕋 β := 𝕋.subst fun a => 𝕋.pure (f a)

/--
**cata (catamorphism)**: the unique `F`-algebra homomorphism from `𝕋 α` to `(α, alg)`;
it evaluates a tree with the algebra `alg : F α → α`.
-/
def 𝕋.cata {α : Type u} (alg : F α → α) : 𝕋 α → α :=
  𝕋.mcata id alg

/--
**η (eta, unit)**: Lifts a value into the free monad.
This is the monadic `pure` operation.
-/
def η {α : Type u} : α → 𝕋 α := fun a => 𝕋.pure a

/--
**μ (mu, multiplication)**: Flattens a nested tree `𝕋 (𝕋 α)` into `𝕋 α` by grafting the
inner trees at the leaves. Inner nodes (compositions and transformations) are kept.
-/
def μ {α : Type u} (t : 𝕋 (𝕋 α)) : 𝕋 α := 𝕋.subst id t

/--
Apply a graphical transformation `ℍ` to an array of primitives.
First applies the geometric transformation `h.g`, then the style `h.s`.
-/
def apply_h (h : ℍ) (prims : Array Prim) : Array Prim :=
  prims.map (fun p => h.s * (h.g * p))

/--
The `F`-algebra on diagrams (`Array Prim`): composition is concatenation and a
transformation is applied to every primitive.
-/
def alg : F (Array Prim) → Array Prim
  | .comp x y => x ⊕ y
  | .act h x => apply_h h x

/--
**alg_θ (Algebra Theta)**: The evaluation of a diagram tree, `cata alg`.

Interprets a tree of primitive arrays into a single array of primitives:
- `pure x`: Return the array as-is
- `comp x y`: Concatenate the arrays from both branches (using `⊕`)
- `act h x`: Apply transformation `h` to the evaluated array from `x`
-/
def alg_θ : 𝕋 (Array Prim) → Array Prim :=
  𝕋.cata alg

end FreeMonad
