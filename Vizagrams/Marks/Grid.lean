/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Grid

Port of `marks/grid.jl` of Vizagrams.jl.

A grid is a set of parallel lines of the same length `l`: one starts at each of the
`positions`, in the direction of `angle` (in radians, counterclockwise from the x axis). The
vertical lines of a plot start at the ticks of the x axis, with `angle := π / 2` and `l` the
height of the frame.

By default the lines are grey, dashed, 0.8 px wide, with opacity 0.6. Julia's dash array is
`2` (dashes and gaps of 2 px); the closest pattern the backend draws is used instead (see
`DEVIATIONS.md`, "Dashed strokes").

| Vizagrams.jl | Lean |
|---|---|
| `Grid(; positions = [[0, 0]], l = 1, angle = π / 2, style)` | `{ positions, l, angle, style : Grid }` |

A grid with no positions is the empty diagram (Julia's `reduce(+, [])` fails).
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- CSS `grey`, `rgb(128, 128, 128)`. -/
def grey : Color := .rgb (128 / 255) (128 / 255) (128 / 255)

/-- Parallel lines of length `l` from each of `positions` in the direction `angle`. -/
structure Grid where
  positions : Array Vec2 := #[![0, 0]]
  l : Float := 1
  angle : Float := π / 2
  /-- `S(:opacity => 0.6, :stroke => :grey, :strokeDasharray => 2, :strokeWidth => 0.8)`. -/
  style : Style :=
    { opacity := some 0.6, stroke_color := some grey, stroke_dash := some .dotted,
      stroke_width := some (.px 0.8) }
deriving TypeName

instance : MarkInterface Grid := .ofζ fun g =>
  let dir : Vec2 := ![Float.cos g.angle, Float.sin g.angle]
  let line (x : Vec2) : 𝕋 Mark := 𝕋.pure (Mark.mk (Prim.mk (.polyline #[x, x + g.l • dir]) {}))
  match g.positions.toList with
  | [] => NilD
  | x :: xs => g.style * xs.foldl (fun acc y => acc + line y) (line x)

instance : Coe Grid Mark := ⟨Mark.mk⟩

end Marks
