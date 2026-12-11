import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Penguins Plot" =>
%%%
tag := "gallery-penguins"
htmlSplit := .never
%%%

Let us explore how customized marks can be used in data visualization within Vizagrams. For
this, we will use the famous Palmer Penguins dataset, without its rows with missing values
(the file `penguins.csv`; see the README of the gallery's data).

```lean -show
namespace Docs.Gallery.Penguins
open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty
open Marks Plots Encodings
open Docs.Tutorials.DataVisualization (plotD)
```

```lean
def df : DataTable :=
  (DataTable.ofCSV (include_str "data/penguins.csv")).toOption.getD {}
```

# Creating our Penguin Mark

First, we create a penguin mark: a head, an orange bill whose size is given by the length and
the depth of the penguin's bill, a white splash and an eye.

```lean
/-- CSS `orange`. -/
def orange : Color := .rgb 1 (165 / 255) 0
def white : Color := .rgb 1 1 1
/-- CSS `grey`. -/
def grey : Color := .rgb (128 / 255) (128 / 255) (128 / 255)

structure PenguinBill where
  bill_length : Float := 40
  bill_depth : Float := 20
deriving TypeName

instance : MarkZeta PenguinBill := .mk fun p =>
  let bill : 𝕋 Mark := rotate (-π / 2) * (scale (1 / 30) *
    ((Prim.polygon #[![-p.bill_depth, 0], ![0, p.bill_length],
      ![p.bill_depth, 0]] : Mark) : 𝕋 Mark))
  let bill := ({ fill_color := some orange } : Style) *
    (translate ![0.5, 0] * bill)
  let splash : 𝕋 Mark := translate ![-0.2, 0] *
    ((Prim.mk (.qbezier_polygon #[![0.2, 0], ![1, 0]]
      #[![1, 1], ![0.5, -1]]) {} : Mark) : 𝕋 Mark)
  let splash := rotate (π / 4) * (translate ![-0.1, 0.1] *
    (({ fill_color := some white } : Style) * splash))
  let eye : 𝕋 Mark :=
    translate ![0.3, 0.3] * (({ fill_color := some orange } : Style) *
      ((Prim.circle 0.1 : Mark) : 𝕋 Mark)) +
    translate ![0.3, 0.3] * ((Prim.circle 0.05 : Mark) : 𝕋 Mark)
  bill + ((Prim.circle 1 : Mark) : 𝕋 Mark) + splash + eye

instance : Coe PenguinBill Mark := ⟨Mark.mk⟩

def penguin : 𝕋 Mark := (({} : PenguinBill) : Mark)
```

```viz
fig penguin (height := 200)
```

# A Simple Plot

We start with a simple plot:

```lean
def plt1 : Except String Plot :=
  plot #[("x", "island"), ("y", "species")] df
    (graphic := GraphicExpression.ofMark (({} : PenguinBill) : Mark))
```

```viz
fig (plotD plt1)
```

The mark is too small and has transparency. Let us fix it:

```lean
def plt2 : Except String Plot :=
  plot #[("x", "island"), ("y", "species")] df
    (graphic := GraphicExpression.ofMark (Mark.mk (scale 20 *
      (({ opacity := some 1 } : Style) * penguin))))
```

```viz
fig (plotD plt2)
```

This plot is not making use of the parameters specified in the penguin mark. Let us use them:
the bill of each species on each island has the median length and depth of their bills.

```lean
/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).filterMap fun i => (d.get? i c).bind number?

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float :=
  ((rows.get? 0 c).bind number?).getD 0

/-- The median of `xs`. -/
def median (xs : Array Float) : Float := Marks.BoxPlot.quantile xs 0.5

/-- The bill of the penguins of `rows`, of their median sizes. -/
def bill (rows : DataTable) : 𝕋 Mark :=
  let pb : PenguinBill := {
    bill_length := median (nums rows "bill_length")
    bill_depth := median (nums rows "bill_depth") }
  ((pb : Mark) : 𝕋 Mark)

def plt3 : Except String Plot :=
  plot #[("x", "island"), ("y", "species"), ("color", "species"),
      ("bill_length", { source := "bill_length_mm", scale := some .identity }),
      ("bill_depth", { source := "bill_depth_mm", scale := some .identity })] df
    (graphic := ∑ (i := "x") (∑ (i := "y") fun row =>
      translate ![num row "x", num row "y"] * (scale 20 *
        (({ fill_color := row.getColor? 0 "color" } : Style) * bill row))))
```

```viz
fig (plotD plt3)
```

# More Complex Example

Our previous plot compared penguins in terms of bill length and depth for different species in
different islands. We can modify the specification in order to also compare penguins in terms
of `sex`. The sexes are stacked with `↑`. Lean's `∑` combines the pieces in the order of the
data, and Vizagrams.jl's in the reverse order, so the rows are sorted the other way
(`descend := false`, where Julia has `descend = true`), which stacks them as in Julia.

```lean
/-- The bill of one sex, with the sex at its left. -/
def billOfSex (row : DataTable) : 𝕋 Mark :=
  let sex := ((row.get? 0 "sex").bind (·.toString?)).getD ""
  let text : 𝕋 Mark := ({ fill_color := some grey } : Style) *
    ((({ text := sex, fontsize := 0.7, fontfamily := "monospace" } :
      TextMark) : Mark) : 𝕋 Mark)
  translate ![0, -10] * (translate ![num row "x", num row "y"] * (scale 10 *
    (({ fill_color := row.getColor? 0 "color" } : Style) *
      (bill row ←[0.5] text))))

def plt4 : Except String Plot :=
  plot #[("x", "island"), ("y", "species"),
      ("sex", { source := "sex", scale := some .identity }),
      ("color", "species"),
      ("bill_length", { source := "bill_length_mm"
                        codomain := some (.interval 10 100) }),
      ("bill_depth", { source := "bill_depth_mm"
                       codomain := some (.interval 10 30) })] df
    (graphic := ∑ (i := "x")
      (∑ (i := "y") (orderby := "sex") (descend := false)
        (∑ (i := "sex") (op := (· ↑ ·)) billOfSex)))
```

```viz
fig (plotD plt4)
```

```lean -show
end Docs.Gallery.Penguins
```
