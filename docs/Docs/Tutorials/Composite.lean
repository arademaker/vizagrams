import VersoManual
import Docs.Viz
import Docs.Tutorials.Customization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Composite Visualizations" =>
%%%
tag := "tutorial-composite"
htmlSplit := .never
%%%

Composite visualizations are those that combine distinct plots to form a single visualization. A
simple example of this are subplots, where one stacks plots together either vertically or
horizontally. There are several ways to produce composite plots. Let us explore how to do them
using Vizagrams.

```lean -show
namespace Docs.Tutorials.Composite
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
open Docs.Tutorials.DataVisualization (plotD cars mean)
open Docs.Tutorials.Expressiveness (num nums)
open Docs.Tutorials.Customization (black white text)
```

# Facet Plots

Facet plots are those where the data is broken into distinct columns. In Vizagrams, this kind
of plot can be done in different ways. One way consists in using the plot specification with
another plot specification inside. The second way involves grouping the data and then combining
the plots using the diagramming operations.

We use the `cars` dataset of the previous tutorials, with the year as a number: `70` for
`1970-01-01`.

```lean
/-- The texts of column `c`. -/
def strs (d : DataTable) (c : String) : Array String :=
  (Array.range d.nrows).map fun i =>
    ((d.get? i c).bind Value.toString?).getD ""

/-- The cars, with the year as a number (`parse(Int, x[3:4])`). -/
def df : DataTable :=
  let years : Array Int := (strs cars "Year").map fun y =>
    ((String.ofList ((y.toList.drop 2).take 2)).toInt?).getD 0
  .ofColumns! <| cars.columnNames.map fun n =>
    (n, if n == "Year" then .of years
        else (cars.column? n).getD (.of (#[] : Array Int)))
```

```lean -show
#guard (df.get? 0 "Year") == some (.int 70) ∧
  (df.get? (df.nrows - 1) "Year") == some (.int 82)
```

## Facet Plot via Diagramming

Let us start with the diagramming way.

```lean
/-- The channels of a facet: the horsepower and the miles per gallon. -/
def facetChannels : Array (String × Channel) :=
  #[("x", { source := "Horsepower", domain := some (.interval 40 250) }),
    ("y", { source := "Miles_per_Gallon", domain := some (.interval 0 50) })]

/-- The facets, one plot per origin, with `channels` for each. -/
def facets (channels : Array (String × Channel)) : 𝕋 Mark :=
  (∑ (i := "Origin") (op := (· → ·)) (orderby := "Origin") fun gdf =>
    plotD <| plot channels gdf
      (config := { title := (strs gdf "Origin")[0]!
                   legends := some NilD })).eval df

def facet : 𝕋 Mark := facets facetChannels
```

```viz
fig facet (width := some 800)
```

Note that, in the code above, we are using the `∑` operator to group the dataset `df` using the
column `Origin`. Once the dataset is grouped, we create a plot. Then, the plots are combined
using the beside operator `→`. Julia's `∑` puts the groups in the order in which their values
first appear, and then the last group first; ordering them by origin gives the same order here.

One might wish to apply different colors to each plot. This can be done by creating a scale
function, as shown next:

```lean
/-- The color scale of the origins. -/
def colorscale : Option Scale :=
  ((df.column? "Origin").map fun c =>
    inferScale c "color" { field := "Origin" }).bind (·.toOption)

/-- The color of the origin of a row. -/
def colorOf (row : DataTable) : String :=
  ((colorscale.bind fun s => (row.get? 0 "Origin").bind s).bind
    Value.toString?).getD ""

def coloredFacet : 𝕋 Mark :=
  facets (facetChannels.push
    ("color", { source := .row colorOf, scale := some .identity }))
```

```viz
fig coloredFacet (width := some 800)
```

## Facet Plot via Plot Specification

It is also possible to create a facet plot using a plot specification. The outer plot has no
axes (`coordinate := some .noAxes`, Julia's `coordinate = nothing`) and no frame, and its
graphic draws a plot for the cars of each origin, side by side, with a title below.

```lean
/-- The plot of the cars of one origin, from the data of the outer plot. -/
def innerFacet (gdf : DataTable) : 𝕋 Mark :=
  plotD <| plot
    #[("x", { source := "x", domain := some (.interval 0 250) }),
      ("y", { source := "y", domain := some (.interval 0 50) }),
      ("color", { source := "color", scale := some .identity })]
    gdf (config := { title := (strs gdf "origin")[0]!, legends := some NilD
                     xaxis := { title := some "" } })

def specFacet : 𝕋 Mark := plotD <| plot
  #[("x", { source := "Horsepower", scale := some .identity }),
    ("y", { source := "Miles_per_Gallon", scale := some .identity }),
    ("color", "Origin"),
    ("origin", { source := "Origin", scale := some .identity })]
  df
  (graphic := .ofFn fun data =>
    (∑ (i := "color") (op := fun a b => a →[10] b) (orderby := "origin")
      innerFacet).eval data
      ↓[10]
      text { text := "Horsepower", pos := ![150, 0] })
  (config := { figsize := (300, 200), coordinate := some .noAxes
               frame := some NilD
               legends_transform := some (translate ![1030, 200]) })
```

```viz
fig specFacet (width := some 800)
```

# Nesting

Nested visualizations are those where we place a plot inside another plot. In a sense, we can
think of the previous facet plots as a nested visualization, as can be more clearly seen in the
example using a single plot specification.

Let us start with a common example. We do a pizza plot nested inside a scatter plot: for each
year and number of cylinders, a pie with a slice per origin, as large as its share of the cars.

```lean
/-- The pie of the cars of one year and number of cylinders. -/
def pie (rows : DataTable) : 𝕋 Mark :=
  let cs := strs rows "color"
  let colors := (cs.foldl (fun acc c =>
    if acc.contains c then acc else acc.push c) #[]).qsort (· < ·)
  let angles := colors.map fun c =>
    2 * π * (cs.filter (· == c)).size.toFloat /
      (strs rows "angle").size.toFloat
  translate ![num rows "x", num rows "y"] * (scale (mean rows "size") *
    ((({ angles, colors := colors.map fun c => (Color.of_hex? c).getD black
         style := { stroke_width := some (.px 0.5) } } : Pizza) : Mark) :
      𝕋 Mark))

def pies : 𝕋 Mark := plotD <| plot
  #[("x", { source := "Year", domain := some (.interval 68 84) }),
    ("y", "Cylinders"),
    ("color", { source := "Origin", datatype := some .nominal }),
    ("angle", { source := "Origin", scale := some .identity }),
    ("size", { source := "Acceleration", codomain := some (.interval 2 20) })]
  df (graphic := ∑ (i := "x") (∑ (i := "y") pie))
  (config := { figsize := (500, 300) })
```

```viz
fig pies
```

Next, we do a more complex example, showcasing the customization capabilities: a small plot of
the cars of each number of cylinders and origin, at its place in a larger plot.

```lean
/-- The small plot of the cars of one number of cylinders and origin,
centered at its place. -/
def smallPlot (gdf : DataTable) : 𝕋 Mark :=
  translate ![num gdf "x", num gdf "y"] *
    centralize_graphic (scale 0.19 * plotD (plot
      #[("x", { source := "horsepower", domain := some (.interval 0 250) }),
        ("y", { source := "miles", domain := some (.interval 0 50) }),
        ("color", { source := "color", scale := some .identity })]
      gdf (config := {
        frame_style := { fill_color := some white, fill_opacity := some 1 }
        legends := some NilD, yaxis := { title := some "" }
        xaxis := { title := some "" } })))

/-- The y grid: wide bands, 48 units wide whatever the scale. -/
def bands : Style :=
  { stroke_width := some (.abs 48), stroke_opacity := some 0.03 }

def nested : 𝕋 Mark := plotD <| plot
  #[("x", "Cylinders"), ("y", "Origin"), ("color", "Acceleration"),
    ("horsepower", { source := "Horsepower", scale := some .identity }),
    ("miles", { source := "Miles_per_Gallon", scale := some .identity }),
    ("cylinder", { source := "Cylinders", scale := some .identity
                   datatype := some .ordinal }),
    ("origin", { source := "Origin", scale := some .identity })]
  df
  (graphic := ∑ (i := "cylinder") (orderby := "cylinder") (descend := true)
    (∑ (i := "origin") (orderby := "origin") smallPlot))
  (config := {
    figsize := (400, 170)
    frame := some NilD
    xaxis := { axisarrow := some NilD, tickmark := some NilD }
    yaxis := { axisarrow := some NilD, ticktextangle := π / 2,
               tickmark := some (({ opacity := some 0 } : Style) *
                 ((Prim.circle 2 : Mark) : 𝕋 Mark)) }
    xgrid := { mark := some NilD }
    ygrid := { style := some bands }
    legends_transform := some (translate ![420, 120] * scale 0.5) })
```

```viz
fig nested (width := some 800)
```

# Integrated

Integrated visualizations are those where distinct plots are somehow integrated. A common example
of this would be parallel coordinate plots. The difficulty in creating such visualizations
involves having to coordinate distinct scales.

Our example is inspired by one of the visualizations presented in the paper "DECE: Decision
Explorer with Counterfactual Explanations for Machine Learning Models" (2020, Cheng, Furui and
Ming, Yao and Qu, Huamin).

Let us start with a dataset. Vizagrams.jl draws it at random; here it is read from a file with
the numbers that Julia's code draws (`Random.seed!(4)`, then `toefl = 10randn(100) .+ 300`,
`rating = 10randn(100) .+ 100`, `score = 5rand(100) .+ 5` and `accept = rand([0,0,1],100)`).

```lean
def admissions : DataTable :=
  (DataTable.ofCSV (include_str "data/admissions.csv")).toOption.getD {}

def toefl : Array Float := nums admissions "toefl"
def rating : Array Float := nums admissions "rating"
def score : Array Float := nums admissions "score"
def accept : Array Float := nums admissions "accept"
```

```lean -show
#guard admissions.nrows == 100 ∧ (accept.filter (· == 1)).size == 35
```

Next, we create a horizontal bar plot:

```lean
/-- A horizontal bar of width `w` and height `h`, at height `y`. -/
def hbar (y w h : Float) (s : Style) : 𝕋 Mark :=
  s * (translate ![0, y] *
    ((({ w, h, orientation := .h } : Bar) : Mark) : 𝕋 Mark))

def pltAccept : Except String Plot := plot
  #[("x", { source := .row fun r =>
              (accept.filter (· == num r "accept")).size
            domain := some (.interval 0 70) }),
    ("y", "accept")]
  admissions
  (graphic := ∑ (i := "y") fun rows =>
    hbar (num rows "y") (num rows "x") 50 { fill_color := some steelblue })
  (config := { title := "Acceptance", grid := some NilD
               xaxis := { title := some "count" }
               yaxis := { title := some "" } })
```

```viz
fig (plotD pltAccept)
```

Our goal next is to create histograms for the other variables and stack them horizontally. For
this, we define a function `tohist` to wrap our histogram specification.

```lean
/-- The histogram of `data`, with bars as wide as the bins less 1. -/
def tohist (data : Array Float) (title : String) : Except String Plot :=
  let counts := countbin data
  plot #[("y", .of (bindata data)),
      ("x", { source := .of counts,
              domain := some (.interval 0 (counts.foldl max 0 + 2)) })]
    (graphic := .ofFn fun d =>
      -- the bin width
      let u := (nums d "y").foldl (fun acc v =>
        if acc.contains v then acc else acc.push v) #[] |>.qsort (· < ·)
      let w := u[1]! - u[0]! - 1
      -- each bar
      (∑ (i := "y") fun row =>
        hbar (num row "y") (num row "x") w
          { fill_opacity := some 0.9, fill_color := some steelblue }).eval d)
    (config := { title, grid := some NilD
                 xaxis := { title := some "count" }
                 yaxis := { tickvalues := some ((bin_edges data).map .float)
                            title := some "" } })

def plts : Array (Except String Plot) :=
  #[tohist toefl "TOEFL", tohist rating "RATING", tohist score "SCORE",
    pltAccept]

/-- The plots side by side, 10 apart. -/
def plt : 𝕋 Mark :=
  ((plts.map plotD).toList.tail).foldl (fun a b => a →[10] b)
    (plotD plts[0]!)
```

```viz
fig plt (width := some 800)
```

Up until now, this visualization is simply a sort of facet plot. The next step is to draw lines
across this plot in order to illustrate how a single observed row varies across these different
dimensions.

```lean
/-- CSS `orange`. -/
def orange : Color := .rgb 1 (165 / 255) 0

/-- The transformation of each plot of `plt`. -/
def gs : Array Mat2Vec2 := getmarkpathG Plot plt

/-- The line of row `i` across the plots: its value on the y axis of
each. -/
def lineOf (i : Nat) : 𝕋 Mark :=
  let columns := #["toefl", "rating", "score", "accept"]
  let pts := (Array.range 4).map fun k =>
    let y := ((plts[k]!.toOption.bind (·.getscale "y")).bind fun s =>
      ((admissions.get? i columns[k]!).bind s).bind number?).getD 0
    let g : Mat2Vec2 := gs[k]!
    LinearAlgebra.apply g ![0, y]
  ({ stroke_color := some orange } : Style) *
    ((Prim.polyline pts : Mark) : 𝕋 Mark)

def lines : 𝕋 Mark :=
  (List.range 10).foldl (fun acc i => acc + lineOf i) NilD

def d : 𝕋 Mark := plt + lines
```

```viz
fig d (width := some 800)
```

To draw the lines we must obtain the position on each axis and apply the same translation as
used in each plot. To do this, we must do two things. First, we must get the scale of each
plot, and apply it to the `y` value of our lines. Secondly, we must get how much each plot is
translated to the right, and use this for the `x` value. The first task is done using the
`getscale` function, while the second is done using the `getmarkpathG` function.

```lean -show
end Docs.Tutorials.Composite
```
