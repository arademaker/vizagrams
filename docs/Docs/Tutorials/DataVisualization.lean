import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Basics of Data Visualization" =>
%%%
tag := "tutorial-data-visualization"
htmlSplit := .never
%%%

Vizagrams is more than a diagram drawing package, it is also a tool for data visualization.
The main idea is to integrate diagramming with data visualization, hence increasing the kind of
visualizations we can express. This integration is made possible mainly due to the way
graphical marks are coded.

The way Vizagrams defines graphical marks allows us to create marks such as axes, grids,
legends, and so on, which help us assemble a plot. All these elements are used by a more
general mark called `Plot`. The parameters used to create an instance of `Plot` is what we call
a graphic specification.

Vizagrams is a visualization grammar in the sense that it provides a graphic specification.
Moreover, the specification follows the specification style of
[Vega-Lite](https://vega.github.io/vega-lite/), with some slight modifications. If you know
Vega-Lite, the way Vizagrams defines plots will be very familiar to you. Yet, for those that are
not used to visualization grammars, Vizagrams also provides some quick functions to produce
plots.

```lean -show
namespace Docs.Tutorials.DataVisualization
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
```

Building a plot can fail, for example when the specification names a column that the data does
not have, so the functions that build plots return an `Except String Plot`. We draw the plot,
or nothing when it fails:

```lean
/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD
```

# First Data Visualization

We start with a very simple example. We take some random values, and then create a plot using
the function, you guessed it, `plot`. This function is just a quick way to specify a plot
without having to write the whole specification. The values are the ones Julia's `rand(10)`
gives twice after `Random.seed!(4)`, written out.

```lean
def xs : Array Float := #[0.640560125688334, 0.3244420648938249,
  0.4284151183931746, 0.3539981006442484, 0.6240687276682546,
  0.6093405087159935, 0.8148945670877987, 0.8581761761029205,
  0.6260060524629513, 0.7912881561428027]
def ys : Array Float := #[0.6966641341497006, 0.764546495951604,
  0.7209784728144065, 0.1591317695292458, 0.8555817669895023,
  0.687814626417216, 0.07768876396573299, 0.7090475637643283,
  0.9537446386983737, 0.512258030579508]

def plt : 𝕋 Mark := plotD <| plot #[("x", .of xs), ("y", .of ys)]
```

```viz
fig plt (height := 300)
```

We have a plot. More interestingly, `plt` is a diagram, thus, we can manipulate it and compose
it with other marks.

```lean
def title (text : String) : 𝕋 Mark :=
  ({ font_weight := some .bold } : Style) *
    ((({ text, anchor := .e, fontsize := 14 } : TextMark) : Mark) : 𝕋 Mark)

def d₁ : 𝕋 Mark := plt ↑ title "This is my plot"
def d₂ : 𝕋 Mark :=
  rotate (π / 5) * (plt ↑ title "This is my plot rotated")

-- `d₂` at the right of `d₁`, then 50 further right
def d : 𝕋 Mark := d₁ + (bright d₁ d₂ (translate ![50, 0]) : ℍ) * d₂
```

```viz
fig d
```

# Graphic Specification

For more control over a data visualization, one can use a graphic specification. A
specification is a description of the plot, which contains information such as how to map the
data to the visual variables, which type of graphical marks one must use, how to scale the
data, and so on. As we have stated, Vizagrams follows the specification style from Vega-Lite.

First, let us read a table to be visualized: the `cars` dataset of
[vega-datasets](https://github.com/vega/vega-datasets), without its rows with a missing value,
as Vizagrams does not handle them yet. The year of a car is the text `1970-01-01`.

```lean
def cars : DataTable :=
  (DataTable.ofCSV (include_str "data/cars.csv")).toOption.getD {}
```

```lean
def plt₂ : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Origin" })]
  (graphic := (Prim.circle 5 : Mark))
```

```viz
fig plt₂
```

Note that in the example above, Vizagrams tries to infer the proper scaling and axes for the
given plot based on the underlying data. For example, Vizagrams is guessing that both
`Horsepower` and `Miles_per_Gallon` are quantitative data, while `Origin` is nominal.

Users can provide more parameters to the graphic specification in order to get a graphic
closer to one's preferences. For example, besides the data, the encodings and the graphic, one
can give a `config`, with fields such as `title` and `figsize`. Below we increment the previous
plot with more parameters. The grids that Vizagrams.jl turns on with `xgrid = (flag = true,)`
are drawn by default here.

```lean
def p : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower", datatype := some .quantitative }),
    ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Acceleration"
                codomain := some (.between (.rgb 1 0 0) (.rgb 0 0 1)) }),
    ("size", { field := "Cylinders", datatype := some .ordinal
               codomain := some (.interval 1 3) })]
  (graphic := ({ stroke_color := some (.rgb 0 0 0) } : Style) *
    ((Prim.circle 3 : Mark) : 𝕋 Mark))
  (config := { title := "Plot", figsize := (500, 300) })
```

```viz
fig p (height := 300)
```

The main parts of this specification are the data, the encodings, the graphic and the
configuration:

 * the data is the table to be drawn;
 * the encodings map the visual variables (the positions `x` and `y`, the `color` and the
   `size`) to the columns of the data (`x` goes to `Horsepower`, `y` goes to
   `Miles_per_Gallon`, and so on);
 * the graphic defines how to draw the data inside the plotting context;
 * the configuration (`config`) holds extra attributes for manipulating aesthetic aspects of
   the plot, such as the `title` above the plot, the `figsize` (the size in pixels of the frame
   containing the graphic), grids, axes style, and so on.

All these parameters are somewhat the same as in Vega-Lite, with the exception of the graphic.

In Vega-Lite and other visualization grammars (e.g. ggplot), instead of this field `graphic`
they have a field _mark_ or _geom_ (stands for geometry). Their role is very similar to what we
have called _graphic_ in the sense that they describe the sort of "graphical mark" to be drawn
in the plotting frame. Yet, as will be shown further, the graphic contains what is called a
_graphic expression_, which is a function that maps a set of data to a diagram.

# More Examples

We end this tutorial presenting some more examples. We do not dive into the extra capabilities
of the graphic in this tutorial.

First, we compute the mean horsepower and miles per gallon of the cars of each year and
origin, as the Julia code
`combine(groupby(df, [:Year, :Origin]), :Horsepower => mean, :Miles_per_Gallon => mean)` does:
the groups are kept in the order in which their values first appear.

```lean
/-- The rows of `t` grouped by the values of the columns `cs`, in the
order in which each combination of values first appears. -/
def groups (t : DataTable) (cs : Array String) : Array DataTable :=
  let key (i : Nat) : String := ", ".intercalate <| cs.toList.map fun c =>
    ((t.get? i c).map Axes.julia_string).getD ""
  let keys := (Array.range t.nrows).map key
  let distinct := keys.foldl
    (fun acc k => if acc.contains k then acc else acc.push k) #[]
  distinct.map fun k =>
    t.gather ((Array.range t.nrows).filter fun i => keys[i]! == k)

/-- The mean of the numbers of column `c`. -/
def mean (t : DataTable) (c : String) : Float :=
  let xs := (Array.range t.nrows).map fun i =>
    ((t.get? i c).bind number?).getD 0
  xs.foldl (· + ·) 0 / xs.size.toFloat

/-- The text of column `c` in the first row of each group. -/
def firstStrs (gs : Array DataTable) (c : String) : Array String :=
  gs.map fun g => ((g.get? 0 c).bind Value.toString?).getD ""

def yearOrigin : Array DataTable := groups cars #["Year", "Origin"]

def gdf : DataTable := .ofColumns! #[
  ("Year", .of (firstStrs yearOrigin "Year")),
  ("Origin", .of (firstStrs yearOrigin "Origin")),
  ("Horsepower_mean", .of (yearOrigin.map (mean · "Horsepower"))),
  ("Miles_per_Gallon_mean",
    .of (yearOrigin.map (mean · "Miles_per_Gallon")))]
```

```lean -show
-- the table of DataFrames.jl: 36 groups, the first and the last
#guard gdf.nrows == 36
#guard (gdf.get? 0 "Origin") == some (.string "USA")
#guard (gdf.get? 35 "Origin") == some (.string "Europe")
#guard (mean (gdf.gather #[0]) "Horsepower_mean" - 166.95454545454547).abs < 1e-9
#guard (mean (gdf.gather #[35]) "Miles_per_Gallon_mean" - 34.36).abs < 1e-9
```

Now a line for each origin. `line` is a line with no points: in a plot, it is drawn through the
positions of the data.

```lean
def line : 𝕋 Mark := (Prim.mk (.polyline #[]) {} : Mark)

def yearly (graphic : GraphicExpression DataTable) : 𝕋 Mark :=
  plotD <| Plot.of gdf
    #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" }),
      ("color", { field := "Origin" })]
    graphic (config := { xaxis := { ticktextangle := π / 2 } })

def lines : 𝕋 Mark :=
  yearly (({ stroke_width := some (.px 4) } : Style) * line)
```

```viz
fig lines
```

If we want to draw the points over the line, we can just add the squares.

```lean
def linesSquares : 𝕋 Mark :=
  yearly (({ stroke_width := some (.px 4) } : Style) * line +
    ({ opacity := some 1 } : Style) * ((Prim.square 10 : Mark) : 𝕋 Mark))
```

```viz
fig linesSquares
```

Vizagrams also has default behavior for marks such as bars.

```lean
/-- CSS `steelblue`, `rgb(70, 130, 180)`. -/
def steelblue : Color := .rgb (70 / 255) (130 / 255) (180 / 255)

def bar (b : Bar) : 𝕋 Mark := ((b : Mark) : 𝕋 Mark)

def bars : 𝕋 Mark := plotD <| Plot.of gdf
  #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" })]
  (graphic := ({ fill_color := some steelblue } : Style) * bar { w := 20 })
  (config := { xaxis := { ticktextangle := π / 2 } })
```

```viz
fig bars
```

```lean
def stackedBars : 𝕋 Mark := plotD <| Plot.of gdf
  #[("x", { field := "Year" }),
    ("y", { field := "Horsepower_mean", domain := some (.interval 0 400) }),
    ("color", { field := "Origin" })]
  (graphic := ({ stroke_color := some (.rgb 0 0 0) } : Style) *
    bar { w := 20 })
  (config := { xaxis := { ticktextangle := π / 2 } })
```

```viz
fig stackedBars
```

The last example of Vizagrams.jl draws the deaths caused by natural disasters, from the
`disasters` dataset of vega-datasets. That dataset has terms of use of its own, so here we use
made-up numbers of the same shape instead: a row for each kind of disaster and some of the
decades from 1900 to 2010. They are not real data.

```lean
/-- The kinds of disaster of the `disasters` dataset. -/
def kinds : Array String := #["Drought", "Earthquake", "Epidemic",
  "Extreme temperature", "Extreme weather", "Flood", "Landslide",
  "Mass movement (dry)", "Volcanic activity", "Wildfire"]

/-- Made-up numbers in place of the `disasters` dataset. Not real data. -/
def disasters : DataTable :=
  let rows := (Array.range kinds.size).flatMap fun i =>
    (Array.range 12).filterMap fun j =>
      if (i + j) % 3 == 0 then none
      else some (kinds[i]!, (1900 + 10 * j : Int),
        (((i * 7 + j * 13) % 10 + 1) ^ 3 * 1000 : Int))
  .ofColumns! #[
    ("Entity", .of (rows.map (·.1))),
    ("Year", .of (rows.map (·.2.1))),
    ("Deaths", .of (rows.map (·.2.2)))]

/-- The kinds of disaster, in reverse alphabetical order. -/
def entities : Array Value :=
  (((disasters.unique "Entity").map (·.values.filterMap id)).getD #[]).qsort
    fun a b => (a.toString?.getD "") > (b.toString?.getD "")

def maxDeaths : Float :=
  (((disasters.column? "Deaths").map numbers).getD #[]).foldl max 0

def disastersPlot : 𝕋 Mark := plotD <| Plot.of disasters
  #[("x", { field := "Year", datatype := some .quantitative
            domain := some (.interval 1900 2017) }),
    ("y", { field := "Entity", datatype := some .nominal
            domain := some (.values entities) }),
    ("color", { field := "Entity", legend := some { flag := false } }),
    ("size", { field := "Deaths", datatype := some .quantitative
               domain := some (.interval 0 maxDeaths)
               codomain := some (.interval 2 30) })]
  (graphic := ({ stroke_color := some (.rgb 0 0 0), opacity := some 0.8 } :
    Style) * ((Prim.circle 1 : Mark) : 𝕋 Mark))
  (config := { title := "Disasters", figsize := (500, 400)
               grid := some NilD })
```

```viz
fig disastersPlot
```

```lean -show
end Docs.Tutorials.DataVisualization
```
