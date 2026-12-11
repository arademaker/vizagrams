import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Grouped Bar Chart" =>
%%%
tag := "gallery-groupedbar"
htmlSplit := .never
%%%

In this example, we produce the grouped bar chart. We start with the bar chart in the x axis
direction.

```lean -show
namespace Docs.Gallery.GroupedBar
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open Docs.Tutorials.DataVisualization (plotD)
```

```lean
def df : DataTable := .ofColumns! #[
  ("category", .of #["A", "A", "A", "B", "B", "B", "C", "C", "C"]),
  ("group", .of #["x", "y", "z", "x", "y", "z", "x", "y", "z"]),
  ("value", .of #[0.1, 0.6, 0.9, 0.7, 0.2, 1.1, 0.6, 0.1, 0.2])]

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

/-- The width and the height of the bounding box of a diagram. -/
def boundingSize (d : 𝕋 Mark) : Float × Float :=
  let b := bounding_box_𝕋 d
  (b.upper 0 - b.lower 0, b.upper 1 - b.lower 1)
```

The graphic groups the data by category (`x`), and each category by group (`color`). The bars
of a category are placed side by side (`→`), and then moved left by half their total width, so
that they are centered on the category. In Lean, `∑` combines the pieces in the opposite order
to Vizagrams.jl's, so the groups are sorted the other way (`descend := true`), which draws them
in the same places.

```lean
def plt : Except String Plot :=
  plot #[("x", "category"), ("y", "value"),
      ("color", { source := "group", datatype := some .nominal })]
    df
    (graphic :=
      ∑ (i := "x") (op := (· + ·))
        (∑ (i := "color") (op := (· → ·)) (orderby := "color")
          (descend := true) fun data =>
          let w := 20
          let bars := (∑ fun row =>
            ({ fill_color := row.getColor? 0 "color" } : Style) *
              ((({ h := num row "y", c := ![num row "x", 0], w } : Bar) :
                Mark) : 𝕋 Mark)).eval data
          let totalWidth := (boundingSize bars).1
          translate ![-totalWidth / 2 - w / 2, 0] * bars))
```

```viz
fig (plotD plt)
```

With some small modifications, we can produce the grouped bar chart in the y axis direction.

```lean
def pltH : Except String Plot :=
  plot #[("x", "value"), ("y", "category"),
      ("color", { source := "group", datatype := some .nominal })]
    df
    (graphic :=
      ∑ (i := "y") (op := (· + ·))
        (∑ (i := "color") (op := (· ↑ ·)) (orderby := "color")
          (descend := true) fun data =>
          let w := 20
          let bars := (∑ fun row =>
            ({ fill_color := row.getColor? 0 "color" } : Style) *
              (translate ![0, num row "y"] * (rotate (-π / 2) *
                ((({ h := num row "x", w } : Bar) : Mark) : 𝕋 Mark)))).eval
            data
          let totalHeight := (boundingSize bars).2
          translate ![0, -totalHeight / 2 - w / 2] * bars))
    (config := { figsize := (400, 300) })
```

```viz
fig (plotD pltH)
```

```lean -show
end Docs.Gallery.GroupedBar
```
