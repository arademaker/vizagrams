/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams

/-!
# Golden test cases

The diagrams of `Test/Golden/reference.jl`, written in Lean as literally as possible: the
same primitives with the same defaults (`Circle()` is a circle of radius 1, `Square()` a
square of side 1, `RegularPolygon(n=3)` a triangle of radius 1) and the same styles (Julia's
CSS color names: `:green` is `rgb(0, 128, 0)`; `strokeWidth` is in pixels). Unstyled
primitives are left unstyled, as in Julia.

`lake exe golden <dir>` writes the SVG and bounding box of each case, and
`scripts/golden.sh` compares them with the Vizagrams.jl references in `Test/Golden/ref/`.
-/

namespace Test.Golden

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Sty Envelope

/-- `Circle()`. -/
def circle : 𝕋 Mark := (Prim.circle 1 : Mark)
/-- `Square()`. -/
def square : 𝕋 Mark := (Prim.square 1 : Mark)
/-- `RegularPolygon(n=3)`. -/
def triangle : 𝕋 Mark := (Prim.regular_polygon 3 : Mark)

def red : Color := ⟨1, 0, 0⟩
def green : Color := ⟨0, 128 / 255, 0⟩
def blue : Color := ⟨0, 0, 1⟩
def white : Color := ⟨1, 1, 1⟩
def black : Color := ⟨0, 0, 0⟩

/-- `S(:fill => c)`. -/
def fill (c : Color) : Style := { fill_color := some c }

/-- `S(:fill => :red, :stroke => :blue, :strokeWidth => 2)`. -/
def redBlue2 : Style :=
  { fill_color := some red, stroke_color := some blue, stroke_width := some (.px 2) }

def d1 : 𝕋 Mark := circle + translate ![2, 0] * square

def d8 : 𝕋 Mark :=
  translate ![3, 0] * circle + translate ![0, 2] * triangle + rotate (π / 10) * (scale 2 * square)

/-- `sierpinski(n)` of the tutorial. -/
def sierpinski : Nat → 𝕋 Mark
  | 0 => (Prim.polygon #[![1, 0], ![0, 0], ![1 / 2, 1]] : Mark)
  | n + 1 =>
    let t := sierpinski n
    scale 0.5 * (translate ![-1 / 2, 0] * t + translate ![0, 1] * t + translate ![1 / 2, 0] * t)

/-- `Line([[0, 0], [3, 0], [3, 3]])` with `S(:stroke => :red, :strokeWidth => 5)`. -/
def redLine : 𝕋 Mark :=
  ({ stroke_color := some red, stroke_width := some (.px 5) } : Style) *
    (Prim.mk (.polyline #[![0, 0], ![3, 0], ![3, 3]]) {} : Mark)

/-- The data of the graphic expression cases. `reference.jl` gives Julia the rows in reverse
order, since its `op_alg` combines them in reverse (DEVIATIONS.md, "Graphic expressions"). -/
def gexprData : DataTable := .ofColumns! #[
  ("r", .of #[0.5, 1.0, 0.75, 0.25]),
  ("c", .of #["a", "a", "b", "b"])]

/-- `row -> Circle(r = row.r)`. -/
def bubble (row : DataTable) : 𝕋 Mark := (Prim.circle (row.getFloatD 0 "r") : Mark)

/-- `∑(op = (x, y) -> x → (T(0.5, 0), y))`: the circles of a group side by side. -/
def sideBySide : GraphicExpression DataTable := ∑ (op := (· →[0.5] ·)) bubble

/-- The cases, named as in `Test/Golden/reference.jl`. -/
def cases : List (String × 𝕋 Mark) := [
  ("readme_diag1", d1),
  ("readme_diag2", ({ fill_color := some white, stroke_color := some black } : Style) *
    (Prim.circle 2 : Mark) + d1),
  ("basics_01", circle),
  ("basics_03", square),
  ("basics_04", rotate (π / 4) * square),
  ("basics_05", redBlue2 * square),
  ("basics_06", redBlue2 * (rotate (π / 4) * square)),
  ("basics_07", fill blue * circle + fill red * triangle + fill green * square),
  ("basics_08", d8),
  ("basics_09", fill blue * d8 + translate ![2, -2] * redLine),
  ("basics_10", (circle + translate ![2, 0] * circle) +
    translate ![5, 0] * (rotate (π / 5) * (fill blue * d8))),
  ("basics_11", circle → circle ↑ square),
  ("basics_12", circle →[0.5] circle →[0.5] circle),
  ("basics_13", circle →[0.5] circle →[0.5] circle →[0.5] circle →[0.5] circle),
  ("basics_17", sierpinski 5),
  ("default_line", (Prim.mk (.polyline #[![0, 0], ![2, 0], ![2, 1]]) {} : Mark) +
    translate ![0, -1] * square),
  -- stacking next to the empty diagram moves nothing (Julia's `beside`)
  ("beside_empty_left", NilD →[0.5] circle),
  ("beside_empty_middle", circle →[0.5] NilD →[0.5] square),
  -- graphic expressions: group by `c`, the groups one above the other, the circles of each
  -- group side by side
  ("gexpr_nested", (∑ (i := "c") (op := (· ↑[0.5] ·)) sideBySide) gexprData),
  ("gexpr_style", (fill red * sideBySide) gexprData)
]

end Test.Golden
