import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "BoxPlot" =>
%%%
tag := "gallery-boxplot"
htmlSplit := .never
%%%

A box plot is a graphical mark used to represent the distribution of a collection of data.
Vizagrams already implements the box plot mark (`Marks.BoxPlot`), yet we use this example to
show how one could recreate it without having to rely on the implementation provided.

```lean -show
namespace Docs.Gallery.BoxPlot
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Sty
open Marks Plots Encodings
open Docs.Tutorials.DataVisualization (plotD)
```

# Creating the BoxPlot Mark

The first step is to create the graphical mark. The median and the quantiles are those of
`Marks.BoxPlot.quantile`, the type 7 quantile of Julia's Statistics.jl.

```lean
structure BoxPlot where
  data : Array Float := #[-3, -1, 0, 1, 4]
  box_width : Float := 1
deriving TypeName

instance : MarkZeta BoxPlot := .mk fun b =>
  let quantile := Marks.BoxPlot.quantile b.data
  -- Computing Statistics
  let m := quantile 0.5
  let q1 := quantile 0.25
  let q3 := quantile 0.75
  let iqr := q3 - q1
  let li := max (q1 - 1.5 * iqr) (b.data.foldl min (b.data.getD 0 0))
  let ls := min (q3 + 1.5 * iqr) (b.data.foldl max (b.data.getD 0 0))
  -- Drawing box elements
  let rect (h : Float) : 𝕋 Mark := (Prim.rect h b.box_width ![0, 0] : Mark)
  let line (p q : Vec2) : 𝕋 Mark := (Prim.polyline #[p, q] : Mark)
  let boxbottom :=
    translate ![0, m] * (translate ![0, -(m - q1) / 2] * rect (m - q1))
  let boxtop :=
    translate ![0, m] * (translate ![0, (q3 - m) / 2] * rect (q3 - m))
  let thin : Style := { stroke_width := some (.px 1) }
  let linetop := thin * line ![0, q3] ![0, ls]
  let linebottom := thin * line ![0, q1] ![0, li]
  let linem := ({ stroke_width := some (.px 2)
                  stroke_color := some (.rgb 1 1 1) } : Style) *
    line ![-b.box_width / 2, m] ![b.box_width / 2, m]
  boxtop + boxbottom + linem + linetop + linebottom

instance : Coe BoxPlot Mark := ⟨Mark.mk⟩
```

By creating the structure, with its `TypeName`, and giving the `MarkZeta` instance, we have
specified the bare minimum for the creation of a graphical mark.

# Plot Specification using BoxPlot

Next, let us actually plot using the `BoxPlot` mark. The data is the Palmer Penguins dataset,
without the rows with a missing value.

```lean
def df : DataTable :=
  (DataTable.ofCSV (include_str "data/penguins.csv")).toOption.getD {}

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).filterMap fun i => (d.get? i c).bind number?

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float :=
  ((rows.get? 0 c).bind number?).getD 0

def plt : Except String Plot :=
  plot #[("x", "species"), ("color", "species"), ("y", "body_mass_g")] df
    (graphic := ∑ (i := "x") fun rows =>
      ({ fill_color := rows.getColor? 0 "color" } : Style) *
        (translate ![num rows "x", 0] *
          ((({ data := nums rows "y", box_width := 40 } : BoxPlot) : Mark) :
            𝕋 Mark)))
```

```viz
fig (plotD plt)
```

Vizagrams.jl can shorten the specification by defining the graphic expression of the mark, so
that the plot is given just the mark. In Lean, the graphic of a mark is found by
`GraphicExpression.ofMark`, which knows the marks of the library: with the library's
`Marks.BoxPlot` it gives the same graphic as the one above.

```lean
def pltMark : Except String Plot :=
  plot #[("x", "species"), ("color", "species"), ("y", "body_mass_g")] df
    (graphic := GraphicExpression.ofMark (({} : Marks.BoxPlot) : Mark))
```

```viz
fig (plotD pltMark)
```

# Altering Axis

At last, note that we can change the axis of our box plot by altering the graphic expression:

```lean
def pltH : Except String Plot :=
  plot #[("y", "species"), ("color", "species"), ("x", "body_mass_g")] df
    (graphic := ∑ (i := "y") fun rows =>
      ({ fill_color := rows.getColor? 0 "color" } : Style) *
        (translate ![0, num rows "y"] * (rotate (-π / 2) *
          ((({ data := nums rows "x", box_width := 40 } : BoxPlot) : Mark) :
            𝕋 Mark))))
```

```viz
fig (plotD pltH)
```

```lean -show
end Docs.Gallery.BoxPlot
```
