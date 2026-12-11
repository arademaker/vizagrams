import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Nightingale's Rose Diagram" =>
%%%
tag := "gallery-nightingale"
htmlSplit := .never
%%%

This example recreates the famous rose diagram by Florence Nightingale, of the causes of
mortality in the army in the East. You can read about this plot
[here](https://www.historyofinformation.com/detail.php?entryid=3815).

```lean -show
namespace Docs.Gallery.Nightingale
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
open Docs.Tutorials.DataVisualization (plotD)
```

# Importing the Data

Let us begin simply by importing the data into two tables. The data have already been adjusted
for our plots. They are the files `nightingale1.csv` and `nightingale2.csv` of Vizagrams.jl (MIT
license). There are no date columns yet: the dates are text, used only to group the rows.

```lean
def df1 : DataTable :=
  (DataTable.ofCSV (include_str "data/nightingale1.csv")).toOption.getD {}
def df2 : DataTable :=
  (DataTable.ofCSV (include_str "data/nightingale2.csv")).toOption.getD {}
```

# Initial Polar Plot

With the data adjusted, let us create a single plot in order to get a better sense for the
final diagram. The slices of each date are stacked, in the order of the causes: the outer radius
of a slice (`rmaj`) is the running sum of the radii, and its inner radius (`rmin`) is the outer
radius of the slice before.

```lean
/-- The months, in English. -/
def months : Array String := #["January", "February", "March", "April",
  "May", "June", "July", "August", "September", "October", "November",
  "December"]

/-- The colors close to the original diagram. -/
def colors : Array Value :=
  #["#93bee2ff", "#f2a4abff", "#808080ff"].map .string

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The running sums of `xs`. -/
def cumsum (xs : Array Float) : Array Float :=
  xs.foldl (fun s x => s.push (s.back?.getD 0 + x)) #[]

/-- The rows of one date with the columns `rmaj` and `rmin`, the outer
and inner radii of its slices. -/
def stacked (rows : DataTable) : DataTable :=
  let rmaj := cumsum (nums rows "r")
  let rmin := #[0] ++ rmaj.pop
  ((rows.addColumn "rmaj" (.of rmaj)) >>=
    (·.addColumn "rmin" (.of rmin))).toOption.getD rows

/-- The slices of one date, rotated by `θ` from their angle. -/
def slices (rows : DataTable) (θ : Float) : 𝕋 Mark :=
  (∑ fun row =>
    ({ fill_color := row.getColor? 0 "color", opacity := some 1 } : Style) *
      ((Prim.slice (num row "rmaj") (num row "rmin") ![0, 0] (π / 6)
        (num row "angle" + θ) : Mark) : 𝕋 Mark)).eval (stacked rows)

def plt : Except String Plot :=
  Plot.of df1 #[
      ("r", { field := "countsqr", datatype := some .quantitative,
              domain := some (.interval 0 100) }),
      ("angle", { field := "month", datatype := some .nominal,
                  domain := some (.values (months.map .string)) }),
      ("cause", { field := "order", scale := some .identity }),
      ("color", { field := "cause", codomain := some (.values colors) }),
      ("date", { field := "datetime", scale := some .identity })]
    (∑ (i := "date") (orderby := "cause") fun rows =>
      slices rows (π / 2 - π / 12))
    { raxis := { angle := 3 * π / 4
                 tickvalues := some (#[0, 20, 40, 60, 80, 100].map .float) }
      coordinate := some .polar
      figsize := (300, 300) }
```

```viz
fig (plotD plt)
```

# Rose Diagram

The plot above is very close to the original plot, but there are still some modifications we
must do. For example, we must remove the axes, and write the months next to each slice. Since we
want to create two rose diagrams, let us define a function that takes the data as input and
produces our plot. The function is mostly just passing the complete plot specification with the
data as an argument.

```lean
/-- The slices of one date, and the name of its month at their end. -/
def rose (rows : DataTable) : 𝕋 Mark :=
  let rmaj := cumsum (nums rows "r")
  let rText := max (rmaj.back?.getD 0 + 5) 50
  let angle := num rows "angle"
  let month := ((rows.get? 0 "month").bind (·.toString?)).getD ""
  slices rows (-1.5 * π - π / 12) +
    translate ![Float.cos angle * rText, Float.sin angle * rText] *
      ((({ text := month, angle := angle - π / 2, fontsize := 4 } :
        TextMark) : Mark) : 𝕋 Mark)

/-- The rose diagram of `data`, with a title, and with its legends moved
by `legends` (no legends if `none`). -/
def roseplot (data : DataTable) (title : String := "")
    (legends : Option Mat2Vec2 := some identity) : Except String Plot :=
  Plot.of data #[
      ("r", { field := "countsqr", datatype := some .quantitative,
              domain := some (.interval 0 100)
              codomain := some (.interval 1 150) }),
      ("angle", { field := "month", datatype := some .nominal,
                  domain := some (.values (months.map .string)),
                  codomain := some (.values ((Array.range 12).map fun i =>
                    .float (-2 * π * i.toFloat / 12))) }),
      ("month", { field := "month", datatype := some .nominal
                  scale := some .identity }),
      ("cause", { field := "order", scale := some .identity }),
      ("color", { field := "cause", codomain := some (.values colors) }),
      ("date", { field := "datetime", scale := some .identity })]
    (GraphicExpression.ofFn fun data =>
      rotate (-π / 2) *
        (∑ (i := "date") (orderby := "cause") rose).eval data)
    { titlemark := some (translate ![0, 100] *
        ((({ text := title, fontsize := 8 } : TextMark) : Mark) : 𝕋 Mark))
      coordinate := some .polar
      frame := some NilD
      grid := some NilD
      axes := some NilD
      legends := if legends.isNone then some NilD else none
      legends_transform := legends }
```

With this function implemented, we can create the two diagrams.

```lean
def rose1 : Except String Plot :=
  roseplot df1 "April 1854 to March 1855" none
def rose2 : Except String Plot :=
  roseplot df2 "April 1855 to March 1856"
    (some (translate ![-50, -90] ∘ₜ scale 0.7))

def roses : 𝕋 Mark := plotD rose2 + translate ![300, 0] * plotD rose1
```

```viz
fig roses (height := 400)
```

# Complete Rose Diagram

The previous diagram is very close to the original rose diagram, but we can make it even closer
to the original. In the original, there is a line between the roses that is used to indicate
where the first rose ends and the other begins. We can also add a title over the whole diagram.
The line is dashed with the backend's `dashed` pattern, as only preset dash patterns are drawn
(Vizagrams.jl uses `:strokeDasharray => 5`).

```lean
/-- The angle of April in a rose plot. -/
def april (p : Except String Plot) : Float :=
  ((p.toOption.bind (·.getscale "angle")).bind fun s =>
    (s (.string "April")).bind number?).getD 0

def posrose1 : Vec2 :=
  let ang := -π / 2 + π / 12 + april rose1
  ![Float.cos ang * 90 + 300, Float.sin ang * 90]

def posrose2 : Vec2 :=
  let ang := -π / 2 + π / 12 + april rose2
  ![Float.cos ang * 60, Float.sin ang * 60]

/-- The dashed line between the roses. -/
def l : 𝕋 Mark :=
  ({ stroke_dash := some .dashed } : Style) *
    ((Prim.polyline #[posrose1, ![100, -50], posrose2] : Mark) : 𝕋 Mark)

def maintitle : 𝕋 Mark :=
  (({ text := "Diagram of the Causes of Mortality"
      fontfamily := "monospace" } : TextMark) : Mark)
def subtitle : 𝕋 Mark :=
  (({ text := "in the Army in the East", fontfamily := "monospace" } :
    TextMark) : Mark)
def title : 𝕋 Mark := maintitle ↓[5] subtitle

def d₀ : 𝕋 Mark := roses + l
def d : 𝕋 Mark := d₀ + translate ![0, 150] * (acenter d₀ title * title)
```

```viz
fig d (height := 400)
```

```lean -show
end Docs.Gallery.Nightingale
```
