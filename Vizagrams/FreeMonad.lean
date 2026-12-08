/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges, Alexandre Rademaker
-/
import Vizagrams.Prim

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
- The monad laws hold by construction (checked on examples in `Test/Validation/FreeMonad.lean`)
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

universe u v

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

/--
**𝕋 (Free Monad Tree)**: The central data structure for compositional graphics.

The free monad `𝕋 α` over `F` builds an abstract syntax tree of graphical operations:
- `pure x`: A leaf node containing a value of type `α`
- `comp t1 t2`: Composition node combining two trees (visualized as `t1 + t2`)
- `act h t`: Transformation node applying `ℍ` to a tree (visualized as `h * t`)

**Evaluation:**
A tree of diagrams is interpreted into concrete primitives via `alg_θ : 𝕋 (Array Prim) → Array Prim`.
-/
inductive 𝕋 (α : Type u) where
  | pure : α → 𝕋 α
  | comp : 𝕋 α → 𝕋 α → 𝕋 α
  | act : ℍ → 𝕋 α → 𝕋 α

/--
Map a function over the values in a tree, preserving the tree structure.
This makes `𝕋` a functor.
-/
def 𝕋.map {α : Type u} {β : Type v} (f : α → β) : 𝕋 α → 𝕋 β
  | 𝕋.pure x => 𝕋.pure (f x)
  | 𝕋.comp x y => 𝕋.comp (𝕋.map f x) (𝕋.map f y)
  | 𝕋.act h x => 𝕋.act h (𝕋.map f x)

/-- `𝕋` is a functor. -/
instance : Functor 𝕋 where
  map := 𝕋.map

/--
**mcata (monadic catamorphism)**: fold a tree using `leaf` on the leaves and the
`F`-algebra `ρ` on the inner nodes.
-/
def 𝕋.mcata {α : Type u} {β : Type v} (leaf : α → β) (ρ : F β → β) : 𝕋 α → β
  | 𝕋.pure x => leaf x
  | 𝕋.comp x y => ρ (.comp (𝕋.mcata leaf ρ x) (𝕋.mcata leaf ρ y))
  | 𝕋.act h x => ρ (.act h (𝕋.mcata leaf ρ x))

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
def μ {α : Type u} : 𝕋 (𝕋 α) → 𝕋 α
  | 𝕋.pure x => x
  | 𝕋.comp x y => 𝕋.comp (μ x) (μ y)
  | 𝕋.act h x => 𝕋.act h (μ x)

/--
Monadic bind for the free monad: composes `ma : 𝕋 α` with `f : α → 𝕋 β`.
Defined as `μ ∘ map f`.
-/
def free_bind {α β : Type u} : (𝕋 α) → (α → 𝕋 β) → (𝕋 β) :=
  fun ma f => (μ ∘ (𝕋.map f)) ma

/-- `𝕋` is a monad with `η` as unit and `free_bind` as bind. -/
instance : Monad 𝕋 where
  pure := η
  bind := free_bind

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
