/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Marks.Bar
import Vizagrams.Scales

/-!
# Histogram

Port of `marks/histogram.jl` of Vizagrams.jl: the `Hist` mark, and the functions that bin data
for it.

A histogram draws a bar for each distinct pair `(x, y)` of `xs` and `ys`, sorted: a bar `y`
high at `x`, filled with steelblue at opacity 0.9 unless `style` says otherwise. All bars have
the width of the step between the first two values of `x`, times 0.95.

The bins come from StatsBase.jl's `fit(Histogram, data; nbins)`: the edges of `histrange`,
with bins closed on the left, `[eᵢ, eᵢ₊₁)`.

| Vizagrams.jl | Lean |
|---|---|
| `Hist(; xs = [1, 2, 3, 4, 5], ys = [2, 2, 3, 1, 2], style = S())` | `{ xs, ys, style : Hist }` |
| `bin_edges(data; nbins = 10)` | `bin_edges data nbins` |
| `bindata(data; nbins = 10)`, `bindata(x, edges)` | `bindata data nbins`, `Scales.bin_center x edges` |
| `countbin(data; nbins = 10)`, `countbin(x, edges, weights)` | `countbin data nbins`, `countbin_at x edges weights` |

Differences from Vizagrams.jl (see `DEVIATIONS.md`, "Histograms"):
- Julia asserts that `xs` and `ys` have the same length; here the extra values are left out.
- Julia fails on fewer than two distinct pairs (there is no step); here there is no bar for
  none, and a bar 0.95 wide for one.
- The bars are composed in the order of `x` (Julia composes them in reverse).
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- CSS `steelblue`, `rgb(70, 130, 180)`. -/
def steelblue : Color := .rgb (70 / 255) (130 / 255) (180 / 255)

/-- A histogram (`Hist` of Julia): a bar `y` high at `x` for each distinct pair of `xs` and
`ys`. -/
structure Hist where
  xs : Array Float := #[1, 2, 3, 4, 5]
  ys : Array Float := #[2, 2, 3, 1, 2]
  style : Style := {}
deriving TypeName

/-- The distinct pairs `(x, y)` of a histogram, sorted by `x`, then by `y`
(`sort(unique(data))`). -/
def Hist.pairs (h : Hist) : Array (Float × Float) :=
  let ps := (h.xs.zip h.ys).foldl (fun acc p => if acc.contains p then acc else acc.push p) #[]
  ps.qsort fun (x₁, y₁) (x₂, y₂) => x₁ < x₂ || (x₁ == x₂ && y₁ < y₂)

/-- The width of the bars: the step between the first two values of `x`, times 0.95 (0.95
with a single pair). -/
def Hist.barWidth (h : Hist) : Float :=
  match h.pairs.toList with
  | (x₁, _) :: (x₂, _) :: _ => (x₂ - x₁) * 0.95
  | _ => 0.95

instance : MarkZeta Hist := .mk fun h =>
  let w := h.barWidth
  let base : Style := { fill_opacity := some 0.9, fill_color := some steelblue }
  h.pairs.foldr (init := NilD) fun (x, y) acc =>
    translate ![x, 0] * (base * (h.style * ((({ w, h := y } : Bar) : Mark) : 𝕋 Mark))) + acc

instance : Coe Hist Mark := ⟨Mark.mk⟩

/-! ### Binning data -/

/-- The edges of the histogram bins of `data` (`bin_edges` of Julia): StatsBase.jl's
`histrange`, where `nbins` is a hint. -/
def bin_edges (data : Array Float) (nbins : Nat := 10) : Array Float :=
  Scales.histrange data nbins

/-- The number of values of `data` in each bin `[eᵢ, eᵢ₊₁)` of `edges` (the weights of
StatsBase.jl's `fit(Histogram, data)`). -/
def binweights (data : Array Float) (edges : Array Float) : Array Float :=
  (Array.range (edges.size - 1)).map fun i =>
    Float.ofNat (data.filter fun x => edges[i]! ≤ x && x < edges[i + 1]!).size

/-- The center of the bin of each value of `data` (`bindata(data; nbins)` of Julia). As in
Julia, a value on an inner edge goes to the bin at its left (`Scales.bin_center`), where
`countbin` counts it in the bin at its right. -/
def bindata (data : Array Float) (nbins : Nat := 10) : Array Float :=
  let edges := bin_edges data nbins
  data.map (Scales.bin_center · edges)

/-- The weight of the bin of `x` (`countbin(x, bins, w)` of Julia): the bin `[eᵢ, eᵢ₊₁)` that
holds `x`, or the first or last bin for a value beyond the edges. -/
def countbin_at (x : Float) (edges weights : Array Float) : Float :=
  if edges.isEmpty || weights.isEmpty then 0
  else if x ≤ edges[0]! then weights[0]!
  else if x ≥ edges[edges.size - 1]! then weights[weights.size - 1]!
  else
    -- the last edge at or below `x`
    let i := ((Array.range edges.size).filter fun j => edges[j]! ≤ x).foldl max 0
    weights[i]!

/-- The number of values in the bin of each value of `data` (`countbin(data; nbins)` of
Julia). -/
def countbin (data : Array Float) (nbins : Nat := 10) : Array Float :=
  let edges := bin_edges data nbins
  let w := binweights data edges
  data.map (countbin_at · edges w)

end Marks
