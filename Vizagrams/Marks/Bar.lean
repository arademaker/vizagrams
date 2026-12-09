/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Bar

Port of `marks/bar.jl` of Vizagrams.jl.

A bar is a rectangle of height `h` and width `w`, rotated by `angle` around `c`, and moved so
that `c` is the middle of its base: of its bottom side for a vertical bar (`.v`), of its left
side for a horizontal one (`.h`). With the defaults, a vertical bar of height 1 and width 2
stands on the origin.

| Vizagrams.jl | Lean |
|---|---|
| `Bar(; h = 1, w = 2, c = [0, 0], angle = 0, orientation = :v)` | `{ h, w, c, angle, orientation : Bar }` |
| `orientation = :v`, `:h` | `.v`, `.h` |

Julia asserts that the orientation is `:v` or `:h`; here it is a type with these two values.
As in Julia, the move does not take the angle into account: a rotated bar is moved by half of
its height (or width) along the axis, not along its own side.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra

namespace Marks

/-- The orientation of a bar: vertical, standing on its base, or horizontal, starting from
its left side. -/
inductive Orientation where
  | v
  | h
deriving BEq, Repr, Inhabited

/-- A bar (`Bar` of Julia): a rectangle of height `h` and width `w`, with the middle of its
base at `c`. -/
structure Bar where
  h : Float := 1
  w : Float := 2
  c : Vec2 := ![0, 0]
  angle : Float := 0
  orientation : Orientation := .v
deriving TypeName

instance : MarkZeta Bar := .mk fun b =>
  let rect : 𝕋 Mark := (Prim.rect b.h b.w b.c (θ := b.angle) : Mark)
  match b.orientation with
  | .v => translate ![0, b.h / 2] * rect
  | .h => translate ![b.w / 2, 0] * rect

instance : Coe Bar Mark := ⟨Mark.mk⟩

end Marks
