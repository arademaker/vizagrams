/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Marks.Bar

/-!
# Area

Port of `marks/area.jl` of Vizagrams.jl.

An area is the region between a line and a horizontal level: a polygon through the points
`pts`, closed by the points `(x₁, level)` and `(xₙ, level)` below the first and last point,
together with the line through `pts`. The polygon is filled with `areastyle` (red at
opacity 0.4 by default) and has no stroke; the line is stroked with `linestyle` (red by
default).

| Vizagrams.jl | Lean |
|---|---|
| `Area(; pts = [[0, 0], [1, 1]], color = "red", opacity = 0.4, areastyle, linestyle, level = 0, orientation = :h)` | `{ pts, color, opacity, areastyle, linestyle, level, orientation : Area }` |

`color` and `opacity` only give the defaults of `areastyle` and `linestyle`, as the keyword
arguments of Julia's constructor do: `{ color := c : Area }` is an area of color `c`, but
`{ a with color := c }` keeps the styles of `a`.
As in Julia, `orientation` is not used.

Differences from Vizagrams.jl (see `DEVIATIONS.md`, "Areas"):
- Julia fails on an area without points; here it draws nothing.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- CSS `red`, `rgb(255, 0, 0)`. -/
def red : Color := .rgb 1 0 0

/-- An area (`Area` of Julia): the region between the line through `pts` and the horizontal
line `y = level`. -/
structure Area where
  pts : Array Vec2 := #[![0, 0], ![1, 1]]
  color : Color := red
  opacity : Float := 0.4
  areastyle : Style := { fill_opacity := some opacity, fill_color := some color }
  linestyle : Style := { stroke_color := some color }
  level : Float := 0
  orientation : Orientation := .h
deriving TypeName

instance : MarkZeta Area := .mk fun a =>
  match a.pts[0]?, a.pts.back? with
  | some p₁, some pₙ =>
    let base : Style :=
      { fill_opacity := some 0.2, fill_color := some red, stroke_width := some (.px 0) }
    let poly := Prim.polygon (#[![p₁ 0, a.level]] ++ a.pts ++ #[![pₙ 0, a.level]])
    base * (a.areastyle * ((poly : Mark) : 𝕋 Mark)) +
      a.linestyle * ((Prim.polyline a.pts : Mark) : 𝕋 Mark)
  | _, _ => NilD

instance : Coe Area Mark := ⟨Mark.mk⟩

end Marks
