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
4. **Universe Polymorphism**: Support for marks across different type universes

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
### Existential Mark Type
-/

/--
**Mark**: An existential wrapper for any drawable type.

A Mark encapsulates:
- `T`: The underlying parameter type (hidden from users)
- `inst`: The MarkInterface instance providing θ
- `val`: The concrete parameter values

This enables heterogeneous mark collections (`𝕋 Mark`).
-/
structure Mark where
  {T : Type u}                    -- Hidden parameter type
  [inst : MarkInterface T]        -- Rendering capability
  val : T                         -- Concrete parameter values

/--
**Mark.θ**: The diagram tree of any mark.
-/
def Mark.θ : Mark → 𝕋 (Array Prim) := fun m => m.inst.θ m.val

/-- **Mark.flatten**: The primitives of a mark, `alg_θ ∘ θ`. -/
def Mark.flatten (m : Mark) : Array Prim := alg_θ m.θ

instance : Repr Mark where
  reprPrec m := reprPrec m.flatten

/--
**Mark.ulift**: Lift mark to higher universe level.

Enables combination of marks defined at different universe levels.
-/
def Mark.ulift (x : Mark.{u}) : Mark.{max u v} where
  T := ULift x.T
  val := ULift.up x.val
  inst := {
    θ := fun (v : ULift x.T) => x.inst.θ (ULift.down v)
  }

/--
**flat**: Evaluates a tree of marks into an array of primitives:
`flat = alg_θ ∘ μ ∘ 𝕋.map Mark.θ` (`𝕋 Mark → 𝕋 (𝕋 (Array Prim)) → 𝕋 (Array Prim) → Array Prim`).
-/
def flat (t : 𝕋 Mark) : Array Prim := alg_θ (μ (t.map Mark.θ))

/-- **𝕋 Mark is a mark**: `θ = μ ∘ 𝕋.map Mark.θ` (thesis §4.6, first property). -/
instance : MarkInterface (𝕋 Mark.{u}) where
  θ t := μ (t.map Mark.θ)

/--
**MarkInterface.ofζ**: Build a mark from previously defined marks (thesis §4.6).

Instead of giving `θ_A : A → 𝕋 (Array Prim)`, give `ζ_A : A → 𝕋 Mark` and derive
`θ_A = μ ∘ 𝕋.map Mark.θ ∘ ζ_A`.

```lean
instance : MarkInterface Flower := .ofζ fun f =>
  petals.foldl (· + ·) (𝕋.pure (Mark.mk Nil.mk))
```
-/
@[reducible] def MarkInterface.ofζ {α : Type u} (ζ : α → 𝕋 Mark.{v}) : MarkInterface α where
  θ a := μ ((ζ a).map Mark.θ)

/-!
### Fundamental Mark Instances
-/

/--
**Nil**: Empty mark type representing visual void.
Serves as the identity element for mark composition.
-/
inductive Nil : Type
  | mk : Nil

/-- **Nil Instance**: Renders as the empty diagram. -/
instance : MarkInterface Nil where
  θ _ := η #[]

/-- The empty diagram (`NilD()` in Vizagrams.jl). -/
def NilD : 𝕋 Mark := 𝕋.pure { val := Nil.mk }

/-- **Unit Instance**: Alternative empty mark using built-in Unit type. -/
instance : MarkInterface Unit where
  θ _ := η #[]

/-- **Prim Instance**: Individual primitives are trivial marks. -/
instance : MarkInterface Prim where
  θ p := η #[p]

/-- **Array Prim Instance**: Diagrams (lists of primitives) are marks. -/
instance : MarkInterface (Array Prim) where
  θ ps := η ps

/-!
### Coercions
-/

/-- **Mark → Array Prim**: Render a mark to primitives. -/
instance : Coe Mark (Array Prim) where
  coe m := m.flatten

/-- **Prim → Mark**: Lift primitive to mark level. -/
instance : Coe Prim Mark where
  coe p := { val := p }

/-- **Nil → Mark**: Lift empty mark to uniform interface. -/
instance : Coe Nil Mark where
  coe m := { val := m }

/-- **Unit → Mark**: Lift unit to mark level. -/
instance : Coe Unit Mark where
  coe m := { val := m }

/-- **Mark → 𝕋 Mark**: A mark is a leaf of a mark tree. -/
instance : Coe Mark.{u} (𝕋 Mark.{u}) where
  coe m := 𝕋.pure m

/-!
### Operators on Mark Trees

- `t₁ + t₂` composes two trees (`𝕋.comp`), lifting universes as needed.
- `h * t` / `t * h` applies a graphical transformation (`𝕋.act`).
-/

/-- **ulift**: Lift a tree of marks to a higher universe level. -/
def 𝕋.ulift (a : 𝕋.{u+1} Mark.{u}) : 𝕋.{(max u v) + 1} Mark.{max u v} :=
  match a with
  | .pure x => .pure x.ulift
  | .comp s t => .comp (𝕋.ulift s) (𝕋.ulift t)
  | .act h t => .act h (𝕋.ulift t)

/-- Left multiplication: `h * t` applies transformation `h` to tree `t`. -/
instance : HMul ℍ (𝕋 Mark.{u}) (𝕋 Mark.{u}) :=
  ⟨fun h t => 𝕋.act h t⟩

/-- Right multiplication: `t * h` applies transformation `h` to tree `t`. -/
instance : HMul (𝕋 Mark.{u}) ℍ (𝕋 Mark.{u}) :=
  ⟨fun t h => 𝕋.act h t⟩

/-- A geometric transformation acts on a tree as the graphical transformation `(g, id_S)`
(thesis §4.1.4), so `rotate θ * t` needs no conversion to `ℍ`. -/
instance : HMul Mat2Vec2 (𝕋 Mark.{u}) (𝕋 Mark.{u}) :=
  ⟨fun g t => 𝕋.act (ℍ.mk {} g) t⟩

/-- A style transformation acts on a tree as the graphical transformation `(id_G, s)`. -/
instance : HMul Sty.Style (𝕋 Mark.{u}) (𝕋 Mark.{u}) :=
  ⟨fun s t => 𝕋.act (ℍ.mk s identity) t⟩

/-- `g * m` on a single mark gives the tree `act g (pure m)`. -/
instance : HMul Mat2Vec2 Mark.{u} (𝕋 Mark.{u}) :=
  ⟨fun g m => 𝕋.act (ℍ.mk {} g) (𝕋.pure m)⟩

/-- `s * m` on a single mark gives the tree `act s (pure m)`. -/
instance : HMul Sty.Style Mark.{u} (𝕋 Mark.{u}) :=
  ⟨fun s m => 𝕋.act (ℍ.mk s identity) (𝕋.pure m)⟩

/-- `h * m` on a single mark gives the tree `act h (pure m)`. -/
instance : HMul ℍ Mark.{u} (𝕋 Mark.{u}) :=
  ⟨fun h m => 𝕋.act h (𝕋.pure m)⟩

/-! Composition. Trees of the same universe are composed as they are: their leaves keep the
types of their marks, so that they can be found by type. Trees of different universes are
first lifted to the larger one (`ulift` wraps the types of the lifted marks in `ULift`). The
instances for one universe have a higher priority, so they are used whenever they apply. -/

/-- Composition: `𝕋 Mark.{u} + 𝕋 Mark.{u}`. -/
instance (priority := high) : HAdd (𝕋 Mark.{u}) (𝕋 Mark.{u}) (𝕋 Mark.{u}) where
  hAdd m n := 𝕋.comp m n

/-- Composition: `Mark.{u} + 𝕋 Mark.{u}`. -/
instance (priority := high) : HAdd Mark.{u} (𝕋 Mark.{u}) (𝕋 Mark.{u}) where
  hAdd m n := 𝕋.comp (𝕋.pure m) n

/-- Composition: `𝕋 Mark.{u} + Mark.{u}`. -/
instance (priority := high) : HAdd (𝕋 Mark.{u}) Mark.{u} (𝕋 Mark.{u}) where
  hAdd m n := 𝕋.comp m (𝕋.pure n)

/-- Composition: `Mark.{u} + Mark.{u}`. -/
instance (priority := high) : HAdd Mark.{u} Mark.{u} (𝕋 Mark.{u}) where
  hAdd m n := 𝕋.comp (𝕋.pure m) (𝕋.pure n)

/-- Composition: `𝕋 Mark.{u} + 𝕋 Mark.{v}`. -/
instance : HAdd (𝕋 Mark.{u}) (𝕋 Mark.{v}) (𝕋 Mark.{max u v}) where
  hAdd m n := 𝕋.comp (𝕋.ulift m) (𝕋.ulift n)

/-- Composition: `Mark.{u} + 𝕋 Mark.{v}`. -/
instance : HAdd Mark.{u} (𝕋 Mark.{v}) (𝕋 Mark.{max u v}) where
  hAdd m n := 𝕋.comp (𝕋.pure m.ulift) (𝕋.ulift n)

/-- Composition: `𝕋 Mark.{u} + Mark.{v}`. -/
instance : HAdd (𝕋 Mark.{u}) Mark.{v} (𝕋 Mark.{max u v}) where
  hAdd m n := 𝕋.comp (𝕋.ulift m) (𝕋.pure n.ulift)

/-- Composition: `Mark.{u} + Mark.{v}`. -/
instance : HAdd Mark.{u} Mark.{v} (𝕋 Mark.{max u v}) where
  hAdd m n := 𝕋.comp (𝕋.pure (Mark.ulift m)) (𝕋.pure (Mark.ulift n))

end GraphicalMark
