/-
Copyright (c) 2026 Alexandre Rademaker. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Alexandre Rademaker
-/
import Vizagrams.Mark

/-!
# Searching and changing the marks of a tree

The functions of `auxiliar/treemanipulation.jl` of Vizagrams.jl. With them, the parts of a
diagram are found and changed after it is built: the axes of a plot are restyled, a frame is
removed, the bars of a bar chart are counted.

A tree of marks (`𝕋 Mark`) has marks at its leaves. These functions look at the leaves of a
tree, in order from left to right, and pick the marks of a given type, the type recorded in
the mark (`Mark.get?`). For example, with `m₁ m₂ : A` and `n` of another type, in the tree

```
       +
     ↙   ↘
    g     s
   ↙ ↘    ↓
  m₁  n   m₂
```

`getmark A` gives `#[m₁, m₂]`, `getmarkpath A` gives `#[g * m₁, s * m₂]`,
`getmarkpathG A` and `getmarkpathS A` give the transformations and the styles of these paths,
and `replacemark A d` puts `d` in place of `m₁` and `m₂`.

They take a tree, or any value whose marks are given by `ζ` (`MarkZeta`: a plot, a
specification, an axis, a legend, …), and look at the leaves of its `ζ`. As in Julia, they
look one level down: a mark at a leaf is not unfolded. To reach the marks inside a mark found
at a leaf, search again in it; the axes of a plot are in its specification:

```lean
(getmark Spec plot).flatMap (getmark XAxis ·)
```

This is Julia's `getmark([Spec, XAxis], plot)`.

A primitive (a circle, a rectangle, …) is a mark of type `Prim`: Julia's `getmark(Circle, d)`
is `(getmark Prim d).filter (·.geom matches .circle ..)`.
-/

namespace GraphicalMark

open FreeMonad

universe u v

variable {D : Type u} [MarkZeta D]

/-- The marks at the leaves of a tree, from left to right (`listmarks` of Julia). -/
def listmarks (d : D) : Array Mark :=
  (MarkZeta.ζ d).mcata (fun m => #[m]) fun
    | .comp a b => a ++ b
    | .act _ a => a

/-- The values that `p` picks from the marks at the leaves of a tree, from left to right. -/
def getmarkBy {β : Type v} (p : Mark → Option β) (d : D) : Array β :=
  (listmarks d).filterMap p

/-- The marks of type `A` at the leaves of a tree, from left to right, as values of `A`
(`getmark` of Julia). -/
def getmark (A : Type v) [TypeName A] (d : D) : Array A :=
  getmarkBy (·.get? A) d

/-- The marks that `p` picks at the leaves of a tree, each with the transformations above it,
from left to right. -/
def getmarkpathBy (p : Mark → Bool) (d : D) : Array (𝕋 Mark) :=
  (MarkZeta.ζ d).mcata (fun m => if p m then #[.pure m] else #[]) fun
    | .comp a b => a ++ b
    | .act h a => a.map (.act h)

/-- The marks of type `A` at the leaves of a tree, each with the transformations above it,
from left to right (`getmarkpath` of Julia): in the tree `g * (m₁ + n) + s * m₂`, the marks
`m₁` and `m₂` of type `A` give `#[g * m₁, s * m₂]`. -/
def getmarkpath (A : Type v) [TypeName A] (d : D) : Array (𝕋 Mark) :=
  getmarkpathBy (fun m => (m.get? A).isSome) d

/-- The transformation and style above the mark of a path of `getmarkpath` (`getaction` of
Julia): the actions at the top of the tree, composed (`h₁ * (h₂ * m)` gives `h₁ * h₂`, so the
inner style wins on conflicts); `ℍ.id` for a tree that is not an action. -/
def getaction : 𝕋 Mark → ℍ
  | .liftBind (.act h) k => h * getaction (k (0 : Fin 1))
  | _ => ℍ.id

/-- The transformation above each mark of type `A` at the leaves of a tree, from left to right
(`getmarkpath(A, d, G)` of Julia): the transformations of the paths of `getmarkpath A`,
composed. -/
def getmarkpathG (A : Type v) [TypeName A] (d : D) : Array LinearAlgebra.Mat2Vec2 :=
  (getmarkpath A d).map (getaction · |>.g)

/-- The style above each mark of type `A` at the leaves of a tree, from left to right
(`getmarkpath(A, d, S)` of Julia): the styles of the paths of `getmarkpath A`, merged, the
inner ones winning on conflicts. -/
def getmarkpathS (A : Type v) [TypeName A] (d : D) : Array Sty.Style :=
  (getmarkpath A d).map (getaction · |>.s)

/-- The tree with each mark `m` at a leaf replaced by `f m`, when `f m` is some tree; the
other marks and the transformations stay. -/
def applytomarkBy (f : Mark → Option (𝕋 Mark)) (d : D) : 𝕋 Mark :=
  (MarkZeta.ζ d).subst fun m => (f m).getD (.pure m)

/-- The tree with each mark `a` of type `A` at a leaf replaced by `f a` (`applytomark` of
Julia). `applytomark A (fun _ => NilD) d` removes the marks of type `A`. -/
def applytomark (A : Type v) [TypeName A] (f : A → 𝕋 Mark) (d : D) : 𝕋 Mark :=
  applytomarkBy (fun m => (m.get? A).map f) d

/-- The tree with the marks of type `A` at its leaves replaced by `new` (`replacemark` of
Julia): in `translate v * frame + circle`, replacing the `Frame` by `new` gives
`translate v * new + circle`. -/
def replacemark (A : Type v) [TypeName A] (new : 𝕋 Mark) (d : D) : 𝕋 Mark :=
  applytomark A (fun _ => new) d

/-- The tree with `h` applied to each mark of type `A` at its leaves (`insertgs` of Julia):
in `translate v * frame + circle`, inserting `h` before the `Frame` gives
`translate v * (h * frame) + circle`. `h` is a transformation, a style, or both (`ℍ`). -/
def insertgs (A : Type v) [TypeName A] (h : ℍ) (d : D) : 𝕋 Mark :=
  applytomarkBy (fun m => (m.get? A).map fun _ => .act h (.pure m)) d

/-- The tree with each mark `a` of type `A` at its leaves replaced by the mark of `f a`
(`modifymark` of Julia, which sets fields of the mark): `modifymark Frame (fun f => { f with
size := (20, 20) }) d` changes the size of the frames of `d`. -/
def modifymark (A : Type v) [MarkInterface A] [TypeName A] (f : A → A) (d : D) : 𝕋 Mark :=
  applytomark A (fun a => .pure (Mark.mk (f a))) d

end GraphicalMark
