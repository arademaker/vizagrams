/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Box plot

Port of `marks/boxplot.jl` of Vizagrams.jl.

A box plot shows the distribution of `data` along the vertical axis, at `x = 0`:

- a box from the first quartile `q1` to the third `q3`, `box_width` wide, drawn as two
  rectangles that meet at the median `m`;
- a white line 2 px wide across the box at the median;
- two whiskers, lines 1 px wide from `q3` up to `ls` and from `q1` down to `li`, where `ls`
  and `li` are the largest and the smallest values within 1.5 times the interquartile range
  `q3 - q1` of the box.

The quartiles and the median are those of Julia's Statistics.jl (`quantile` with its
default, the linear interpolation of type 7, and `median`).

| Vizagrams.jl | Lean |
|---|---|
| `BoxPlot(; data = [-3, -1, 0, 1, 4], box_width = 1)` | `{ data, box_width : BoxPlot }` |
| `quantile(data, p)`, `median(data)` (Statistics.jl) | `BoxPlot.quantile data p`, `BoxPlot.quantile data 0.5` |

Differences from Vizagrams.jl (see `DEVIATIONS.md`, "Box plots"):
- Julia fails on a box plot without data; here it draws nothing.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- A box plot (`BoxPlot` of Julia) of `data`, `box_width` wide, at `x = 0`. -/
structure BoxPlot where
  data : Array Float := #[-3, -1, 0, 1, 4]
  box_width : Float := 1
deriving TypeName

namespace BoxPlot

/-- The quantile `p ∈ [0, 1]` of `data` (`quantile(data, p)` of Statistics.jl, by default
the linear interpolation of type 7): with the values sorted `v₀ ≤ … ≤ vₙ₋₁` and
`h = (n - 1) p`, it is `v⌊h⌋ + (h - ⌊h⌋)(v⌊h⌋₊₁ - v⌊h⌋)`. `0` for no data. -/
def quantile (data : Array Float) (p : Float) : Float :=
  let v := data.qsort (· < ·)
  if v.isEmpty then 0 else
  let h := (v.size - 1).toFloat * p
  let lo := h.floor
  let i := lo.toUInt64.toNat
  let a := v[i]!
  let b := v.getD (i + 1) a
  a + (h - lo) * (b - a)

end BoxPlot

instance : MarkZeta BoxPlot := .mk fun b =>
  if b.data.isEmpty then NilD else
  let m := BoxPlot.quantile b.data 0.5
  let q1 := BoxPlot.quantile b.data 0.25
  let q3 := BoxPlot.quantile b.data 0.75
  let iqr := q3 - q1
  let li := max (q1 - 1.5 * iqr) (b.data.foldl min b.data[0]!)
  let ls := min (q3 + 1.5 * iqr) (b.data.foldl max b.data[0]!)
  let rect (h : Float) : 𝕋 Mark := (Prim.rect h b.box_width ![0, 0] : Mark)
  let line (p q : Vec2) : 𝕋 Mark := (Prim.polyline #[p, q] : Mark)
  let boxbottom := translate ![0, m] * (translate ![0, -(m - q1) / 2] * rect (m - q1))
  let boxtop := translate ![0, m] * (translate ![0, (q3 - m) / 2] * rect (q3 - m))
  let linetop := ({ stroke_width := some (.px 1) } : Style) * line ![0, q3] ![0, ls]
  let linebottom := ({ stroke_width := some (.px 1) } : Style) * line ![0, q1] ![0, li]
  let linem := ({ stroke_width := some (.px 2), stroke_color := some (.rgb 1 1 1) } : Style) *
    line ![-b.box_width / 2, m] ![b.box_width / 2, m]
  boxtop + boxbottom + linem + linetop + linebottom

instance : Coe BoxPlot Mark := ⟨Mark.mk⟩

end Marks
