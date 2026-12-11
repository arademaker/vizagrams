import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "PCA Plot" =>
%%%
tag := "gallery-pca"
htmlSplit := .never
%%%

This visualization is present in the book "Scientific Visualization: Python + Matplotlib"
(Nicolas P. Rougier, Bordeaux, November 2021).

It consists in fitting a PCA line through the data, and then drawing the error histogram for
such PCA.

```lean -show
namespace Docs.Gallery.Pca
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
```

We use a few helpers: the plot or nothing when it fails, the numbers of a column, the size of
the bounding box of a diagram (Julia's `boundingwidth` and `boundingheight`), and Julia's
`sign`.

```lean
/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The width and the height of the bounding box of a diagram. -/
def boundingSize (d : 𝕋 Mark) : Float × Float :=
  let b := bounding_box_𝕋 d
  (b.upper 0 - b.lower 0, b.upper 1 - b.lower 1)

/-- Julia's `sign`. -/
def sign (x : Float) : Float := if x > 0 then 1 else if x < 0 then -1 else 0
```

# Generating the Data and Computing the PCA

Vizagrams.jl creates the dataset by sampling a bivariate normal distribution (Distributions.jl's
`MvNormal([0,0],[1 0.5; 0.5 1.0])` after `Random.seed!(4)`), and fits the PCA with
MultivariateStats.jl. Lean has neither, so the file `data/pca.csv` holds the samples (`x`, `y`)
and their projections on the PCA line (`pca_x`, `pca_y`), written by that Julia code. The error
of each point is its signed distance to the line.

```lean
/-- The samples and their projections on the PCA line. -/
def samples : DataTable :=
  (DataTable.ofCSV (include_str "data/pca.csv")).toOption.getD {}

def xs : Array Float := nums samples "x"
def ys : Array Float := nums samples "y"
def pcaXs : Array Float := nums samples "pca_x"
def pcaYs : Array Float := nums samples "pca_y"

/-- The signed distance of each point to the PCA line. -/
def errs : Array Float := (Array.range xs.size).map fun i =>
  sign (ys[i]! - pcaYs[i]!) *
    ((xs[i]! - pcaXs[i]!) ^ 2 + (ys[i]! - pcaYs[i]!) ^ 2).sqrt

def df : DataTable := .ofColumns! #[
  ("x", .of xs), ("y", .of ys), ("pca_x", .of pcaXs), ("pca_y", .of pcaYs),
  ("err", .of errs)]
```

The equation of the PCA line goes through two of the projected points (Julia takes the points
of the line at 0 and 1 along the component, which lie on the same line):

```lean
def α : Float := (pcaYs[0]! - pcaYs[1]!) / (pcaXs[0]! - pcaXs[1]!)
def β : Float := pcaYs[0]! - α * pcaXs[0]!

def pcaeq (x : Float) : Float := α * x + β
```

```lean -show
-- The line is the one of the Julia page.
#guard (α - 1.0313259121454812).abs < 1e-9
#guard (β - -0.09495182381367592).abs < 1e-9
```

# Creating the Plots

Next, let us create our two main plots that compose the visualization. We have a scatter plot
showing the data:

```lean
def white : Color := .rgb 1 1 1

def plt : Except String Plot :=
  Plot.of df #[("x", { field := "x" }), ("y", { field := "y" })]
    (GraphicExpression.ofTree
      (({ fill_color := some steelblue, opacity := some 0.8
          stroke_opacity := some 1, stroke_color := some white } : Style) *
        ((Prim.circle 3 : Mark) : 𝕋 Mark)))
    { frame_style := { stroke_width := some (.px 0) }
      grid := some NilD }
```

```viz
fig (plotD plt)
```

Next, we draw the PCA line passing through the data. The line is drawn in the coordinates of
the plot, so its points go through the scales of the plot. The dashes of Julia's
`:strokeDasharray => 5` are the `dashed` preset here.

```lean
/-- The scale of channel `c` of `plt`, applied to a number. -/
def sc (c : String) (v : Float) : Float :=
  ((plt.toOption.bind (·.getscale c)).bind fun s =>
    (s (.float v)).bind number?).getD 0

def lx : Array Float := #[-2.8, 4.0]
def ly : Array Float := lx.map pcaeq

/-- The PCA line. -/
def linePca : 𝕋 Mark :=
  ({ stroke_color := some grey, stroke_width := some (.px 2)
     stroke_dash := some .dashed } : Style) *
    ((Prim.polyline #[![sc "x" lx[0]!, sc "y" ly[0]!],
        ![sc "x" lx[1]!, sc "y" ly[1]!]] : Mark) : 𝕋 Mark)

def pltLine : 𝕋 Mark := plotD plt + linePca
```

```viz
fig pltLine
```

The other plot is the histogram of the error around the PCA fit. Julia's `ticktexts = ""` is
the same empty text for every tick.

```lean
/-- A count, as an integer. -/
def count (x : Float) : String := toString x.round.toInt64

def hist : Except String Plot :=
  plot #[("x", .of (bindata errs)), ("y", .of (countbin errs)),
      ("h", { source := .of (countbin errs), scale := some .identity })] df
    (graphic := GraphicExpression.ofMark (({} : Hist) : Mark) +
      ∑ (i := "x") fun rows =>
        ({ fill_color := some steelblue } : Style) *
          (translate ![num rows "x", num rows "y" + 10] *
            (({ text := count (num rows "h") } : TextMark) : Mark)))
    (config := {
      grid := some NilD
      xaxis := { ticktexts := some (Array.replicate 100 ""), title := some "" }
      yaxis := { mark := some NilD }
      frame := some NilD })
```

```viz
fig (plotD hist)
```

# Combining the Plots

Our final visualization consists in placing the histogram inside the scatter plot. To do so, we
must scale the histogram so that its size matches the scale in the scatter plot. Moreover, we
need to rotate and translate the histogram. The rotation angle is the angle of the PCA line,
while the translation should be a value large enough so the histogram falls outside the points
of the scatter plot.

```lean
/-- The index of the largest distance to the line (the first one, as
Julia's `findmax`). -/
def maxerr : Nat :=
  (Array.range errs.size).foldl
    (fun k i => if errs[i]!.abs > errs[k]!.abs then i else k) 0

/-- The maximum error from the PCA line, in the units of the plot. -/
def errorWidth : Float := sc "y" (pcaeq xs[maxerr]!) - sc "y" ys[maxerr]!

/-- The angle of the PCA line. -/
def ang : Float :=
  let Δx := sc "x" lx[1]! - sc "x" lx[0]!
  let Δy := sc "y" ly[1]! - sc "y" ly[0]!
  Float.atan (Δy / Δx)

/-- Half the width of the histogram. -/
def hbb : Float := (boundingSize (plotD hist)).1 / 2

/-- The scaling factor, so that the width of the histogram matches the
maximum error. -/
def rel : Float := Float.cos ang * errorWidth / hbb

def viz : 𝕋 Mark :=
  let px := sc "x" 2.5
  let py := sc "y" (pcaeq 2.5)
  pltLine + translate ![px, py] * (rotate (-π / 2 + ang) * (scale rel *
    (translate ![-hbb, 0] * plotD hist)))
```

```viz
fig viz (height := 500)
```

```lean -show
end Docs.Gallery.Pca
```
