import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Graphic Expressions" =>
%%%
tag := "tutorial-expressiveness"
htmlSplit := .never
%%%

It is time to move to more complex graphics. This can be achieved through the use of graphic
expressions, which are given as the `graphic` of the plot specification.

In data visualization, our goal is to represent data as a diagram (drawing) such that we can
infer information about the data from the image generated. For this to work, we need a
"sensible" way of mapping data to graphical marks. This "sensible" way of converting data to
diagrams is done in Vizagrams through _graphic expressions_. The idea of a graphic expression
is that the way we draw graphics can be divided into three components:

 * Coalgebra: how to traverse the data, e.g., we can traverse the data row by row, or we can
   group it by a given column;
 * Expression: a function that says how to take a portion of the data (e.g. a row) and
   express it as a diagram;
 * Algebra: how to combine the diagrams produced by each chunk of data.

The graphic expression can be written in a mathematical notation as:

$$`\begin{aligned}
  &expr : \text{Data}\to \text{Diagram} \\
  &alg : \text{[Diagram]}\to \text{Diagram} \\
  &coalg : \text{Data}\to \text{[Data]}
\end{aligned}`

For those without a mathematical mindset, this might look awfully complicated, but hopefully
we can dispel some of the confusion with some examples.

```lean -show
namespace Docs.Tutorials.Expressiveness
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
open Docs.Tutorials.DataVisualization (plotD cars groups mean firstStrs gdf)
```

We use the `cars` dataset of {ref "tutorial-data-visualization"}[the previous tutorial], and a
few functions to read the values of the rows:

```lean
/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float :=
  ((rows.get? 0 c).bind number?).getD 0

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The points `(x, y)` of the rows (Julia's `rows.x ⊗ rows.y`). -/
def points (rows : DataTable) : Array Vec2 :=
  (nums rows "x").zipWith (fun x y => ![x, y]) (nums rows "y")
```

# Scatter Plots vs. Line Plots

In a scatter plot, the process of drawing the graphic is distinct from that of a line plot. How
so? Suppose we have a dataset with x, y, and color values. For the scatter plot, we traverse the
dataset row by row, drawing a circle in position (x, y) with a given color for each row. Hence,
the circles (or any other mark used to represent a point) will be drawn N times, where N is the
number of rows in the dataset. For the line plot, what we actually want is to group the rows in
the dataset with the same color value, and then draw a line with such color passing through all
these rows.

In terms of graphic expressions, for the scatter plot we have:

$$`\sum_{\text{iterate by row}}^{+} \text{S(:stroke=>row.color)}*\text{Circle(c=[row.x,row.y])},`

where we iterate over each row, creating a circle mark and then summing them together. Note that
the result of the above equation is equal to:

$$`\begin{aligned}
  &\text{S(:stroke=>data[1,:color])}*\text{Circle(c=[data[1,:x],data[1,:y]])} + \\
  &\dots \\
  &+ \text{S(:stroke=>data[N,:color])}*\text{Circle(c=[data[N,:x],data[N,:y]])}
\end{aligned}`

The idea is that `data[n,:x]` means picking row `n`, column `x`, of the dataset.

Now, for the line plot, we have:

$$`\sum^{+}_{\text{group by color}}\text{S(:stroke=>rows.color[1])}*\text{Line(rows.x,rows.y)}.`

Note that, in this case, we are not iterating over each row; instead, we are grouping the data
by the color values. Each iteration contains many rows, thus, `rows.x` is actually a list of
values in column `x`. Since each iteration has the same value for color, we use the color of
the first row to color the whole line.

In {ref "tutorial-data-visualization"}[the previous tutorial], we have shown how to create
scatter plots and line plots simply by picking a mark such as a circle or a line. Under the
hood, what Vizagrams was doing was to infer the graphic expressions for such marks. Now, let us
instead pass the actual graphic expression. The table `gdf` has the mean horsepower of the cars
of each year and origin, as in the previous tutorial.

```lean
/-- The encodings of the plots of `gdf`. -/
def yearly : Array (String × PartialEncoding) :=
  #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" }),
    ("color", { field := "Origin" })]

def scatter : 𝕋 Mark := plotD <| Plot.of gdf yearly
  (∑ fun row =>
    ({ fill_color := row.getColor? 0 "color" } : Style) *
      ((Prim.circle 5 ![num row "x", num row "y"] : Mark) : 𝕋 Mark))
  { xaxis := { ticktextangle := π / 2 } }
```

```viz
fig scatter
```

Note that in our graphic we passed:

```
∑ fun row =>
  ({ fill_color := row.getColor? 0 "color" } : Style) *
    ((Prim.circle 5 ![num row "x", num row "y"] : Mark) : 𝕋 Mark)
```

This is how we write the summation notation for the graphic expression. In the case above, the
sum `∑` is doing the job of $`\sum^{+}_{\text{iterate by row}}`. Each `row` is a table with one
row, whose columns are the encoded values: `num row "x"` is the position of the row on the x
axis, and `row.getColor? 0 "color"` its color.

Let us now show how to do the line plot.

```lean
def lines : 𝕋 Mark := plotD <| Plot.of gdf yearly
  (∑ (i := "color") fun rows =>
    ({ stroke_color := rows.getColor? 0 "color"
       stroke_width := some (.px 3) } : Style) *
      ((Prim.polyline (points rows) : Mark) : 𝕋 Mark))
  { xaxis := { ticktextangle := π / 2 } }
```

```viz
fig lines
```

This time, we used the graphic expression `∑ (i := "color") fun rows => …`. Here, the
`(i := "color")` is how we define that the data must be grouped by `color`. The `i` is to invoke
the idea of indexing; in other words, this is a summation where we are indexing the data by the
color value.

# Exploring Graphic Expressions

Note that the graphic expressions for the scatter plot and the line plot can easily be modified
to produce other plots. Consider, for example, that we wish to create a scatter plot with a
`Face` mark. The specification is almost the same as the one for the scatter plot with circles:

```lean
def faces : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Displacement" }),
    ("color", { field := "Origin"
                codomain := some (.scheme Scales.tableau_superfishel_stone) }),
    ("smile", { field := "Cylinders", codomain := some (.interval (-1) 1) })]
  (∑ fun row =>
    translate ![num row "x", num row "y"] * (scale 5 *
      ((({ headstyle := { fill_color := row.getColor? 0 "color" }
           smile := num row "smile" } : Face) : Mark) : 𝕋 Mark)))
  { title := "MyPlot" }
```

```viz
fig faces (height := 400)
```

The graphic expression is very straightforward. We simply iterate over each row, drawing the
face mark. Instead of passing the x and y positions to the mark, we are using a translation
transformation. We also use the scaling `scale 5` in order to enlarge the mark.

For the encoding specification, the main difference is the `smile` variable,
`("smile", { field := "Cylinders", codomain := some (.interval (-1) 1) })`: we are encoding the
data column `Cylinders` and applying a linear scaling function where the cylinder values are
mapped to values between -1 and 1.

Lines can also be arrows:

```lean
def arrows : 𝕋 Mark := plotD <| Plot.of gdf yearly
  (∑ (i := "color") fun rows =>
    ({ stroke_color := rows.getColor? 0 "color"
       stroke_width := some (.px 2) } : Style) *
      ((({ pts := points rows, headsize := 5
           headstyle := { fill_color := rows.getColor? 0 "color" } } :
        Arrow) : Mark) : 𝕋 Mark))
  { xaxis := { ticktextangle := π / 2 } }
```

```viz
fig arrows
```

Or areas, with the data sorted by year. The pieces of a graphic expression can be ordered by a
column (`orderby`), in ascending or descending order. In Lean, `∑` combines the pieces in the
opposite order to Vizagrams.jl's, so Julia's `descend = false` is `descend := true` here.

```lean
/-- CSS `red`. -/
def red : Color := .rgb 1 0 0

def areas : 𝕋 Mark := plotD <| Plot.of (gdf.orderBy "Year") yearly
  (∑ (i := "color") (orderby := "color") (descend := true) fun rows =>
    ({ stroke_width := some (.px 5) } : Style) *
      ((({ pts := points rows
           color := (rows.getColor? 0 "color").getD red } : Area) : Mark) :
        𝕋 Mark))
  { title := "MyPlot"
    xaxis := { ticktextangle := π / 2 }
    yaxis := { ticktextangle := 0 } }
```

```viz
fig areas
```

Next, bars with the number of cars of each origin, with the number above each bar. `upBy`
places a diagram above another one, and then moves it: it is Julia's `bar ↑ (T(x, 5), text)`.

```lean
/-- `d₁ ↑ (g, d₂)` of Vizagrams.jl: `d₂` above `d₁`, then moved by `g`. -/
def upBy (d₁ : 𝕋 Mark) (g : Mat2Vec2) (d₂ : 𝕋 Mark) : 𝕋 Mark :=
  ℍ.id * d₁ + g * envelope_position_marks d₁ ![0, 1] d₂ 0

def origins : Array DataTable := groups cars #["Origin"]

def totals : DataTable := .ofColumns! #[
  ("Origin", .of (firstStrs origins "Origin")),
  ("Total_Cars", .of (origins.map fun g => (g.nrows : Int)))]

def totalBars : 𝕋 Mark := plotD <| Plot.of totals
  #[("x", { field := "Origin" }), ("y", { field := "Total_Cars" }),
    ("text", { field := "Total_Cars", scale := some .identity })]
  (∑ fun row =>
    let bar := ({ fill_color := some steelblue } : Style) *
      ((({ h := num row "y", c := ![num row "x", 0], w := 40 } : Bar) :
        Mark) : 𝕋 Mark)
    let text : 𝕋 Mark :=
      (({ text := toString (num row "text").round.toInt64 } : TextMark) :
        Mark)
    upBy bar (translate ![num row "x", 5]) text)
  {}
```

```lean -show
#guard firstStrs origins "Origin" == #["USA", "Japan", "Europe"]
#guard origins.map (·.nrows) == #[245, 79, 68]
```

```viz
fig totalBars
```

As we have stated, a graphic expression has a coalgebra (how to iterate over the data), an
expression (how to turn sections of the data into diagrams) and an algebra (how to combine
diagrams). In our previous examples, the graphic expressions use the `+` operator as the
algebra. Yet, different operations could be used, such as stacking. For example:

$$`\sum^{\uparrow}_{\text{iterate by row}} Circle(r=row.size)`

is equal to

$$`Circle(r=data[1,:size]) \uparrow Circle(r=data[2,:size]) \uparrow \dots
  \uparrow Circle(r=data[N,:size]).`

Moreover, we can compose graphic expressions in order to perform a nested iteration. For
example,

$$`\sum^{alg = +}_{i=\text{:x}}\sum^{alg=\uparrow}_{j=\text{:color}} expr`

In this graphic expression, we first group the data by values of `x`, then each group is
further grouped by values of `color`. Think of this as nested for-loops.

The example we just gave is actually how we can construct stacked bar plots. Note:

```lean
def originCylinders : Array DataTable :=
  groups cars #["Origin", "Cylinders"]

def gdf₂ : DataTable := .ofColumns! #[
  ("Origin", .of (firstStrs originCylinders "Origin")),
  ("Cylinders", .of (originCylinders.map fun g =>
    match g.get? 0 "Cylinders" with
    | some (.int c) => c
    | _ => 0)),
  ("Miles_per_Gallon_mean",
    .of (originCylinders.map (mean · "Miles_per_Gallon"))),
  ("Horsepower_mean", .of (originCylinders.map (mean · "Horsepower")))]

/-- The encodings of the stacked bars. -/
def stackedEncodings : Array (String × PartialEncoding) :=
  #[("x", { field := "Cylinders" }),
    ("y", { field := "Miles_per_Gallon_mean"
            domain := some (.interval 0 100) }),
    ("color", { field := "Origin", datatype := some .nominal })]

/-- The bar of a row. -/
def bar (row : DataTable) (w : Float := 40) : 𝕋 Mark :=
  ({ fill_color := row.getColor? 0 "color" } : Style) *
    ((({ h := num row "y", c := ![num row "x", 0], w } : Bar) : Mark) :
      𝕋 Mark)

/-- The stacked bars, with `f` for each row. -/
def stacked (f : DataTable → 𝕋 Mark) : GraphicExpression DataTable :=
  ∑ (i := "x") (op := (· + ·))
    (∑ (i := "color") (op := (· ↑ ·)) (orderby := "color")
      (descend := true) (∑ f))

def stackedBars : 𝕋 Mark :=
  plotD <| Plot.of gdf₂ stackedEncodings (stacked (bar ·)) {}
```

```lean -show
#guard firstStrs originCylinders "Origin" ==
  #["USA", "Japan", "USA", "Europe", "USA", "Japan", "Japan", "Europe",
    "Europe"]
#guard (nums gdf₂ "Cylinders") == #[8, 4, 6, 4, 4, 3, 6, 6, 5]
```

```viz
fig stackedBars (height := 400)
```

The process of drawing the stacked bars can be described as follows:

```
Group data by values of x
    Group data by values of color
        Iterate over each row drawing bar
    Stack bars vertically
Sum the stacked bars
```

This process of grouping and combining is exactly what the graphic expression `stacked` is
doing.

Here is where things start to get interesting. Suppose now we want to add a text with the value
of each bar as a label. We can simply increment the previous graphic expression with a text:

```lean
/-- Julia's `round(x; digits = 1)`. -/
def round1 (x : Float) : Float := (x * 10).round / 10

/-- A number as Julia's `string` writes it. -/
def str (x : Float) : String := Axes.julia_string (.float x)

/-- White text. -/
def whiteText (t : TextMark) : 𝕋 Mark :=
  ({ fill_color := some (.rgb 1 1 1) } : Style) * ((t : Mark) : 𝕋 Mark)

def stackedText : 𝕋 Mark := plotD <| Plot.of gdf₂
  (stackedEncodings.push
    ("text", { field := "Miles_per_Gallon_mean", scale := some .identity }))
  (stacked fun row => bar row +
    whiteText { text := str (round1 (num row "text"))
                pos := ![num row "x", num row "y" / 2], fontsize := 7 })
  {}
```

```viz
fig stackedText (height := 400)
```

And the widths of the bars can encode a variable too, here the mean horsepower, with a legend
of bars:

```lean
def stackedWidths : 𝕋 Mark := plotD <| Plot.of gdf₂
  (stackedEncodings ++ #[
    ("text", { field := "Miles_per_Gallon_mean", scale := some .identity }),
    ("w", { field := "Horsepower_mean", domain := some (.interval 75 160),
            codomain := some (.interval 20 50),
            legend := some { fmark := some fun v =>
              ((({ h := 1, w := (number? v).getD 0 } : Bar) : Mark) :
                𝕋 Mark) } }),
    ("textw", { field := "Horsepower_mean", scale := some .identity })])
  (stacked fun row =>
    let w := num row "w"
    bar row w +
      whiteText { text := str (round1 (num row "text"))
                  pos := ![num row "x" + w / 2 - 2, num row "y" / 2]
                  fontsize := 5, angle := π / 2, anchor := .s } +
      whiteText { text := str (round1 (num row "textw"))
                  pos := ![num row "x", 2], fontsize := 5, anchor := .s })
  {}
```

```viz
fig stackedWidths (height := 400)
```

```lean -show
end Docs.Tutorials.Expressiveness
```
