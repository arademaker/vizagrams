/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Arrow mark

Port of `marks/arrow.jl` of Vizagrams.jl.

An arrow is a polyline through its points with a head mark at the last point, turned to
point along the last segment. The axes of a plot are arrows (with no head).

| Vizagrams.jl | Lean |
|---|---|
| `Arrow(; pts = [[0, 0], [1, 1]], headsize = 0.1, headstyle = S(), headmark = RegularPolygon(; n = 3, θ = 0, r = headsize))` | `{ pts, headsize, headstyle : Arrow }` |
| `Arrow(; headmark = m)` with any mark or diagram `m` | `{ headmark := some m : Arrow }` |
| `Arrow(x, y; headsize = 1, …)` | `Arrow.ofXY x y (headsize := 1)` |

The head mark is any diagram (`𝕋 Mark`), for example `some (Prim.circle 0.2 : Mark)`. Without
a head mark (`headmark := none`, the default) the head is Julia's default, a triangle of
radius `headsize`.

The head mark is drawn pointing up (the default head is a triangle with a vertex up), then
rotated to the direction of the last segment, and placed half a head size beyond the last
point. A head size of zero draws the line alone.

Julia asserts that there are at least two points and that the head size is not negative.
In Lean an arrow with no points is the empty diagram, one with a single point is drawn
without its head (nothing visible), and a negative head size draws the line alone; the head
style is a `Style` (Julia also accepts a transformation). See `DEVIATIONS.md`.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- A polyline through `pts` with a head mark at its last point; with no head mark, a
triangle of radius `headsize`. -/
structure Arrow where
  pts : Array Vec2 := #[![0, 0], ![1, 1]]
  headsize : Float := 0.1
  headstyle : Style := {}
  /-- The head mark, pointing up; `none` for the default triangle. -/
  headmark : Option (𝕋 Mark) := none
deriving TypeName

/-- The arrow through the points `(x[i], y[i])`, with head size 1 by default (as in Julia). -/
def Arrow.ofXY (x y : Array Float) (headsize : Float := 1) (headstyle : Style := {}) : Arrow :=
  { pts := (x.zip y).map fun (a, b) => ![a, b], headsize, headstyle }

/-- `ζ` of Vizagrams.jl: the line, plus the head mark styled by `headstyle`, rotated so that
its up direction follows the last segment, and moved half a head size past the last point. -/
instance : MarkInterface Arrow := .ofζ fun a =>
  let line : 𝕋 Mark := (Prim.mk (.polyline a.pts) {} : Mark)
  if h : a.pts.size ≥ 2 ∧ a.headsize > 0 then
    let last := a.pts[a.pts.size - 1]
    let v := last - a.pts[a.pts.size - 2]
    let ang := Float.atan2 v.y v.x
    let increment := (a.headsize / 2) • normalize v
    let head : 𝕋 Mark :=
      a.headmark.getD (Prim.mk (.regular_polygon 3 ![0, 0] a.headsize 0) {} : Mark)
    line + translate (last + increment) * (rotate (-π / 2 + ang) * (a.headstyle * head))
  else if a.pts.isEmpty then NilD
  else line

instance : Coe Arrow Mark := ⟨Mark.mk⟩

end Marks
