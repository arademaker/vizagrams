import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Histogram" =>
%%%
tag := "gallery-histogram"
htmlSplit := .never
%%%

A histogram is simply a bar plot. We only need to precompute some characteristics such as the
bins and the amount in each bin. Vizagrams already has some helper functions to compute bins as
well as a histogram mark `Hist`. Let us start by producing a histogram using the presets in
Vizagrams, and then we show how to do it all manually.

```lean -show
namespace Docs.Gallery.Histogram
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open Docs.Tutorials.DataVisualization (plotD)
```

We use a few shorthands: the number of a column in a row, a count written as an integer, and a
text mark.

```lean
/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

/-- A count, as an integer. -/
def count (x : Float) : String := toString x.round.toInt64

/-- A text mark. -/
def textMark (text : String) (fontsize : Float) : 𝕋 Mark :=
  (({ text, fontsize } : TextMark) : Mark)
```

# Creating a Histogram Quickly

Here is the quickest way of creating a histogram. We use the functions `bindata`, which bins the
data, and `countbin`, which returns the weights of the bins for each value. We then use the
`Hist` mark. Vizagrams.jl draws the data at random (`rand(100)` after `Random.seed!(4)`); here
are the numbers Julia gives, written out.

```lean -show
/-- The numbers of Julia's `rand(100)` after `Random.seed!(4)`. -/
def xs : Array Float := #[
  0.640560125688334, 0.3244420648938249, 0.4284151183931746, 0.3539981006442484,
  0.6240687276682546, 0.6093405087159935, 0.8148945670877987, 0.8581761761029205,
  0.4037354612337182, 0.0465632242904217, 0.46079375823300184, 0.23653413851585414,
  0.5616823570640757, 0.8295347567225702, 0.6877230841636806, 0.48457722652079827,
  0.8574183603562568, 0.5019688218144165, 0.46509258174600643, 0.9139243738764997,
  0.8988924651705463, 0.21960977858670605, 0.06037385523635341, 0.11431932418843094,
  0.8276760414998834, 0.5475397233252607, 0.8159334877118128, 0.6791489434158131,
  0.9234073469913137, 0.588608026827289, 0.9655435124426841, 0.9689717890441853,
  0.3700511410277585, 0.9252731672804814, 0.36562522511027085, 0.15673193660803542,
  0.5761171392212233, 0.4815792427281611, 0.8499021885218158, 0.1512127891717162,
  0.6026315293750658, 0.8752427026103645, 0.4479437123418444, 0.6797418029178991,
  0.8951460038632557, 0.3753804665727667, 0.42139733688904235, 0.8162784435702374,
  0.4925105187447588, 0.21073940556559967, 0.33129739228282684, 0.4285687872702951,
  0.7705341197413721, 0.11200245309187484, 0.5380654173827643, 0.20485906499945394,
  0.6599616466199261, 0.5051499066121654, 0.6089184177322454, 0.8357702479228285,
  0.09942414283811873, 0.7330721267274701, 0.40800090600302463, 0.3676010970291791,
  0.9408622568595247, 0.6283323077663837, 0.4596363701822491, 0.38054865157982964,
  0.4202196080406787, 0.9357195644138552, 0.8749097390632607, 0.9887116589634328,
  0.8850442312936958, 0.654354549533481, 0.33035378144723415, 0.6362942989719393,
  0.5833842527846491, 0.7951315576134046, 0.1776254689978578, 0.25057409400489294,
  0.3091716853426798, 0.5701525393542016, 0.6994266946458999, 0.5763165356538221,
  0.8667895179398338, 0.5118850145976572, 0.7117564678568687, 0.5909473231353721,
  0.5628940413963958, 0.9770102709955509, 0.8877812184075815, 0.25634416951926386,
  0.7002010690740803, 0.062244153256606594, 0.5027044120217843, 0.10133253899454842,
  0.6260060524629513, 0.7912881561428027, 0.8176220920889817, 0.8510237962747135]
```

```lean
def data : DataTable := .ofColumns! #[("x", .of xs)]

def hist : Except String Plot :=
  plot #[("x", .of (bindata xs)), ("y", .of (countbin xs))] data
    (graphic := GraphicExpression.ofMark (({} : Hist) : Mark))
```

```viz
fig (plotD hist)
```

We can also add some text on top of each bar. The text of a text mark is a string, so the count
is written as an integer.

```lean
def histText : Except String Plot :=
  plot #[("x", .of (bindata xs)), ("y", .of (countbin xs)),
      ("h", { source := .of (countbin xs), scale := some .identity })] data
    (graphic := GraphicExpression.ofMark (({} : Hist) : Mark) +
      ∑ (i := "x") fun row =>
        translate ![num row "x", num row "y" + 10] *
          textMark (count (num row "h")) 8)
```

```viz
fig (plotD histText)
```

# Histogram Graphic Expression

Let us now show how we can draw the histogram using only bars. The graphic computes the width
of the bins from the data, and then draws a bar for each bin.

```lean
/-- The numbers of a column, sorted, without repetitions. -/
def sortedUnique (d : DataTable) (c : String) : Array Float :=
  ((Array.range d.nrows).filterMap fun i =>
    (d.get? i c).bind number?).qsort (· < ·) |>.toList.eraseDups.toArray

def histBars : Except String Plot :=
  plot #[("x", .of (bindata xs 5)),
      ("y", { source := .of (countbin xs 5)
              datatype := some .quantitative })] data
    (graphic := GraphicExpression.ofFn fun data =>
      -- the bin width
      let w :=
        let u := sortedUnique data "x"
        u[1]! - u[0]! - 1
      -- each bar
      (∑ (i := "x") fun row =>
        ({ fill_opacity := some 0.9, fill_color := some steelblue } : Style) *
          (translate ![num row "x", 0] *
            ((({ w, h := num row "y", orientation := .v } : Bar) : Mark) :
              𝕋 Mark))).eval data)
    (config := { grid := some NilD, xaxis := { title := some "Histogram" }
                 yaxis := { title := some "Count" } })
```

```viz
fig (plotD histBars)
```

# Computing the Histogram Manually

Next, let us compute the histogram bins manually and draw them. Vizagrams.jl fits the histogram
with StatsBase (`fit(Histogram, rand(100), nbins=10)`); for these numbers it gives the edges
`0.0:0.1:1.0`, which `bin_edges` computes the same way, and the number of values in each bin.

```lean
def edges : Array Float := bin_edges xs 10

/-- The number of values in each bin `[eᵢ, eᵢ₊₁)`, the last one closed. -/
def weights : Array Float :=
  (Array.range (edges.size - 1)).map fun i =>
    (xs.filter fun x => edges[i]! ≤ x &&
      (x < edges[i + 1]! || i + 2 == edges.size)).size.toFloat

/-- The centers of the bins. -/
def binCenters : Array Float :=
  (Array.range (edges.size - 1)).map fun i => (edges[i]! + edges[i + 1]!) / 2

def data2 : DataTable :=
  .ofColumns! #[("x", .of binCenters), ("h", .of weights)]
```

```lean -show
-- as StatsBase: `0.0:0.1:1.0` and `[4, 6, 6, 10, 13, 14, 14, 6, 18, 9]`
#guard edges.size == 11 && (edges.zip ((Array.range 11).map (·.toFloat / 10))).all
  fun (a, b) => Float.abs (a - b) < 1e-12
#guard weights == #[4, 6, 6, 10, 13, 14, 14, 6, 18, 9]
```

The bars are 0.95 of the distance between the centers of the first two bins wide. Vizagrams.jl
also gives the x encoding `guide = (tickvalues = …,)`, which it does not read; the tick values
are given to the x axis.

```lean
/-- The bars of the bins, `0.95` of the distance between the first two
apart. -/
def bars (data : DataTable) (bar : Float → DataTable → 𝕋 Mark) : 𝕋 Mark :=
  let barWidth := ((data.get? 1 "x").bind number? |>.getD 0) -
    ((data.get? 0 "x").bind number? |>.getD 0)
  (∑ fun row => bar (barWidth * 0.95) row).eval data

def histManual : Except String Plot :=
  Plot.of data2 #[("x", { field := "x", datatype := some .quantitative }),
      ("y", { field := "h", datatype := some .quantitative })]
    (GraphicExpression.ofFn fun data => bars data fun w row =>
      translate ![num row "x", 0] *
        (({ fill_opacity := some 0.9, fill_color := some steelblue } : Style) *
          ((({ w, h := num row "y" } : Bar) : Mark) : 𝕋 Mark)))
    { xaxis := { tickvalues := some (edges.map .float) } }
```

```viz
fig (plotD histManual)
```

The benefit of having the complete specification is that we can modify it in order to customize
our visualization. For example, we can remove the y axis and add the values above the bars.

```lean
def hist2 : Except String Plot :=
  Plot.of data2 #[("x", { field := "x", datatype := some .quantitative }),
      ("y", { field := "h", datatype := some .quantitative }),
      ("h", { field := "h", datatype := some .quantitative
              scale := some .identity })]
    (GraphicExpression.ofFn fun data => bars data fun w row =>
      translate ![num row "x", 0] *
        (({ fill_opacity := some 0.9, fill_color := some steelblue } : Style) *
          (((({ w, h := num row "y" } : Bar) : Mark) : 𝕋 Mark) ↑[4]
            textMark (count (num row "h")) 14)))
    { frame := some NilD, yaxis := { mark := some NilD }, grid := some NilD }
```

```viz
fig (plotD hist2)
```

```lean -show
end Docs.Gallery.Histogram
```
