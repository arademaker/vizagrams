/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges
-/
import Vizagrams.FreeMonad

/-!
# Graphical Marks for Vizagrams

This module implements the foundational concept of graphical marks as defined in the categorical
framework for data visualization. A graphical mark is fundamentally a tuple (A, θ_A) where:
- A is a type representing the mark's parameters
- θ_A : A → 𝕋 (Array Prim) is a function describing how to render the mark as a diagram tree

## Conceptual Hierarchy

```
Mark (A, θ_A)  ──θ──▶  𝕋 (Array Prim)  ──alg_θ──▶  Array Prim  ──▶  Visual Output
𝕋 Mark         ──flat = alg_θ ∘ μ ∘ 𝕋.map θ──▶  Array Prim
```

## Key Design Principles

1. **Type → Drawing Pipeline**: Any type can become drawable by implementing `MarkInterface`
2. **Ergonomic Composition**: Rich operator overloading (`+`, `*`) for intuitive syntax
3. **Automatic Coercion**: Seamless conversion between related types
4. **One universe**: `Mark : Type`, whatever the type of its value, so marks can hold marks

## Usage Examples

```lean
-- A mark given directly by θ
instance : MarkInterface MyShape where
  θ s := η #[myPrim s]

-- A mark built from other marks (thesis §4.6): give ζ, get θ for free
instance : MarkInterface Flower := .ofζ fun f => petals f

let combined : 𝕋 Mark := mark1 + mark2         -- Composition operator
let transformed := (rotate 1 : ℍ) * combined    -- Transformation operator
```

## Theoretical Foundation

Following the categorical theory from "Data Visualization from a Category Theory Perspective":
- Marks are abstractions over diagram trees `𝕋 (Array Prim)`
- θ provides semantic interpretation: abstract mark → diagram tree
- Composition forms a monoid structure
- Transformations preserve the categorical structure
-/
namespace GraphicalMark

open LinearAlgebra
open GeometricPrimitive
open GraphicalPrimitive
open FreeMonad

-- Explicit universe declaration for polymorphic operations
universe u v

/-!
### Core Type Class: MarkInterface
-/

/--
**MarkInterface**: Defines how a type can be turned into a diagram.

A graphical mark is a pair `(A, θ_A)` with `θ_A : A → 𝕋 (Array Prim)` (thesis §4.4):
the result is a diagram *tree*, so the structure of a mark (compositions and
transformations) is preserved until rendering.

To build a mark from previously defined marks, use `MarkInterface.ofζ`.
-/
class MarkInterface (a : Type u) where
  /-- The theta function: turns mark parameters into a diagram tree. -/
  θ : a → 𝕋 (Array Prim)

/-!
### The type of marks
-/

/--
`instance_type_name% T as n` gives the type `T` a `TypeName` instance with the name `n`, as
`deriving TypeName` does for a type without parameters. It is for closed types built from
parametric ones, such as `𝕋 Mark` or `Array Prim`: `deriving TypeName` only handles a type
constant. Two different types must not get the same name.
-/
macro "instance_type_name% " t:term:max " as " n:ident : command => `(
  @[instance_reducible] unsafe def instImpl : TypeName $t := .mk _ $(Lean.quote n.getId)
  @[implemented_by instImpl] opaque inst : TypeName $t
  instance : TypeName $t := inst)

/--
**Mark**: a graphical mark `(A, θ_A)` with its type hidden, so that marks of different types
can be leaves of the same tree (`𝕋 Mark`).

The thesis packs the type `A` itself, which would put `Mark` one universe above its types: a
mark holding a `Mark` (an arrow with a mark as its head, a plot holding its graphic
expression) would not be a mark of the same universe. Here a mark keeps

- `val`: the value, as a `Dynamic`, which records the name of its type (`TypeName`). The
  value is recovered with `m.get? A`, which is `some a` when `m` is a mark of type `A`;
- `θthunk`: its diagram tree `θ_A a`, computed the first time it is needed.

So `Mark : Type` whatever the type of the value, and any mark can hold marks. A type is made
a mark with `MarkInterface` and `deriving TypeName`.
-/
structure Mark where
  private ofParts ::
  /-- The value of the mark, with the name of its type. -/
  val : Dynamic
  /-- The diagram tree of the value, computed when first needed. -/
  θthunk : Thunk (𝕋 (Array Prim))

/-- The mark of a value `a` of a type `A` with `MarkInterface A` and `TypeName A`. -/
def Mark.mk {A : Type u} [MarkInterface A] [TypeName A] (a : A) : Mark :=
  Mark.ofParts (Dynamic.mk a) (Thunk.mk fun _ => MarkInterface.θ a)

/--
**Mark.θ**: The diagram tree of any mark.
-/
def Mark.θ (m : Mark) : 𝕋 (Array Prim) := m.θthunk.get

/-- The value of the mark if its type is `A`. -/
def Mark.get? (A : Type u) [TypeName A] (m : Mark) : Option A := m.val.get? A

/-- The name of the type of the mark's value. -/
def Mark.typeName (m : Mark) : Lean.Name := m.val.typeName

/-- **Mark.flatten**: The primitives of a mark, `alg_θ ∘ θ`. -/
def Mark.flatten (m : Mark) : Array Prim := alg_θ m.θ

instance : Repr Mark where
  reprPrec m := reprPrec m.flatten

/--
**flat**: Evaluates a tree of marks into an array of primitives:
`flat = alg_θ ∘ μ ∘ 𝕋.map Mark.θ` (`𝕋 Mark → 𝕋 (𝕋 (Array Prim)) → 𝕋 (Array Prim) → Array Prim`).
-/
def flat (t : 𝕋 Mark) : Array Prim := alg_θ (μ (t.map Mark.θ))

/--
**MarkInterface.ofζ**: Build a mark from previously defined marks (thesis §4.6).

Instead of giving `θ_A : A → 𝕋 (Array Prim)`, give `ζ_A : A → 𝕋 Mark` and derive
`θ_A = μ ∘ 𝕋.map Mark.θ ∘ ζ_A`. Prefer `MarkZeta`, which also keeps `ζ_A`, so the marks of
the tree can be searched and changed (`Vizagrams.TreeManipulation`).

```lean
instance : MarkInterface Flower := .ofζ fun f =>
  petals.foldl (· + ·) (𝕋.pure (Mark.mk Nil.mk))
```
-/
@[reducible] def MarkInterface.ofζ {α : Type u} (ζ : α → 𝕋 Mark) : MarkInterface α where
  θ a := μ ((ζ a).map Mark.θ)

/--
**MarkZeta**: a mark built from previously defined marks, `ζ_A : A → 𝕋 Mark` (thesis §4.6,
`ζ` of Vizagrams.jl). Its `MarkInterface` is derived, `θ_A = μ ∘ 𝕋.map Mark.θ ∘ ζ_A`, and `ζ`
stays available: `getmark`, `applytomark` and the other functions of
`Vizagrams.TreeManipulation` take any value with a `MarkZeta` instance (a plot, a
specification, an axis, a tree of marks) and work on its `ζ`.

```lean
instance : MarkZeta Flower := ⟨fun f => petals f⟩
```
-/
class MarkZeta (α : Type u) where
  /-- The tree of marks that draws the value. -/
  ζ : α → 𝕋 Mark

instance (priority := low) {α : Type u} [MarkZeta α] : MarkInterface α :=
  .ofζ MarkZeta.ζ

/-- **𝕋 Mark is a mark**: `ζ = id`, so `θ = μ ∘ 𝕋.map Mark.θ` (thesis §4.6, first
property). -/
instance : MarkZeta (𝕋 Mark) := ⟨id⟩

/-- A mark whose type is not known is its own single leaf: a `Mark` keeps its `θ` but not
its `ζ`. -/
instance : MarkZeta Mark := ⟨𝕋.pure⟩

instance_type_name% (𝕋 Mark) as FreeMonad.𝕋.GraphicalMark.Mark

/-!
### Fundamental Mark Instances
-/

/--
**Nil**: Empty mark type representing visual void.
Serves as the identity element for mark composition.
-/
inductive Nil : Type
  | mk : Nil
deriving TypeName

/-- **Nil Instance**: Renders as the empty diagram. -/
instance : MarkInterface Nil where
  θ _ := η #[]

/-- The empty diagram (`NilD()` in Vizagrams.jl). -/
def NilD : 𝕋 Mark := 𝕋.pure (Mark.mk Nil.mk)

/-- **Prim Instance**: Individual primitives are trivial marks. -/
instance : MarkInterface Prim where
  θ p := η #[p]

deriving instance TypeName for Prim

/-- **Array Prim Instance**: Diagrams (lists of primitives) are marks. -/
instance : MarkInterface (Array Prim) where
  θ ps := η ps

instance_type_name% (Array Prim) as Array.GraphicalPrimitive.Prim

/-!
### Coercions
-/

/-- **Mark → Array Prim**: Render a mark to primitives. -/
instance : Coe Mark (Array Prim) where
  coe m := m.flatten

/-- **Prim → Mark**: Lift primitive to mark level. -/
instance : Coe Prim Mark where
  coe p := Mark.mk p

/-- **Nil → Mark**: Lift empty mark to uniform interface. -/
instance : Coe Nil Mark where
  coe m := Mark.mk m

/-- **Mark → 𝕋 Mark**: A mark is a leaf of a mark tree. -/
instance : Coe Mark (𝕋 Mark) where
  coe m := 𝕋.pure m

/-!
### Operators on Mark Trees

- `t₁ + t₂` composes two trees (`𝕋.comp`).
- `h * t` / `t * h` applies a graphical transformation (`𝕋.act`).
-/

/-- Left multiplication: `h * t` applies transformation `h` to tree `t`. -/
instance : HMul ℍ (𝕋 Mark) (𝕋 Mark) :=
  ⟨fun h t => 𝕋.act h t⟩

/-- Right multiplication: `t * h` applies transformation `h` to tree `t`. -/
instance : HMul (𝕋 Mark) ℍ (𝕋 Mark) :=
  ⟨fun t h => 𝕋.act h t⟩

/-- A geometric transformation acts on a tree as the graphical transformation `(g, id_S)`
(thesis §4.1.4), so `rotate θ * t` needs no conversion to `ℍ`. -/
instance : HMul Mat2Vec2 (𝕋 Mark) (𝕋 Mark) :=
  ⟨fun g t => 𝕋.act (ℍ.mk {} g) t⟩

/-- A style transformation acts on a tree as the graphical transformation `(id_G, s)`. -/
instance : HMul Sty.Style (𝕋 Mark) (𝕋 Mark) :=
  ⟨fun s t => 𝕋.act (ℍ.mk s identity) t⟩

/-- `g * m` on a single mark gives the tree `act g (pure m)`. -/
instance : HMul Mat2Vec2 Mark (𝕋 Mark) :=
  ⟨fun g m => 𝕋.act (ℍ.mk {} g) (𝕋.pure m)⟩

/-- `s * m` on a single mark gives the tree `act s (pure m)`. -/
instance : HMul Sty.Style Mark (𝕋 Mark) :=
  ⟨fun s m => 𝕋.act (ℍ.mk s identity) (𝕋.pure m)⟩

/-- `h * m` on a single mark gives the tree `act h (pure m)`. -/
instance : HMul ℍ Mark (𝕋 Mark) :=
  ⟨fun h m => 𝕋.act h (𝕋.pure m)⟩

/-- Composition: `𝕋 Mark + 𝕋 Mark`. -/
instance : HAdd (𝕋 Mark) (𝕋 Mark) (𝕋 Mark) where
  hAdd m n := 𝕋.comp m n

/-- Composition: `Mark + 𝕋 Mark`. -/
instance : HAdd Mark (𝕋 Mark) (𝕋 Mark) where
  hAdd m n := 𝕋.comp (𝕋.pure m) n

/-- Composition: `𝕋 Mark + Mark`. -/
instance : HAdd (𝕋 Mark) Mark (𝕋 Mark) where
  hAdd m n := 𝕋.comp m (𝕋.pure n)

/-- Composition: `Mark + Mark`. -/
instance : HAdd Mark Mark (𝕋 Mark) where
  hAdd m n := 𝕋.comp (𝕋.pure m) (𝕋.pure n)

end GraphicalMark
