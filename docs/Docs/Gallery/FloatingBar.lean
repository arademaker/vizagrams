import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "The Chart Missing From ALL Spreadsheet Software" =>
%%%
tag := "gallery-floatingbar"
htmlSplit := .never
%%%

This example is inspired by the [video](https://www.youtube.com/watch?v=5zBg9pH_6bE) of the
Minute Physics channel. The idea is to use floating stacked bars to represent data such as
temperature ranges. Check the video for a discussion on this specific visualization.

```lean -show
namespace Docs.Gallery.FloatingBar
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Sty
open Marks Plots Encodings
open DataTable (Value)
open Docs.Tutorials.DataVisualization (plotD)
```

Vizagrams.jl reads the file `weather.csv` of its documentation; its rows are written here: the
labels of the rows, and the temperatures (°C) of each location.

```lean
/-- The labels of the rows of `weather.csv` (its first column). -/
def labels : Array String :=
  #["winter mean low", "annual mean low", "annual mean", "annual mean high",
    "summer mean high"]

/-- The temperatures of `weather.csv` (°C), by location. -/
def weather : Array (String × Array Float) := #[
  ("Ontario", #[-9, 3, 8, 13, 27]),
  ("England", #[3, 8, 12, 16, 24]),
  ("Kentucky", #[-3, 8, 14, 20, 30])]
```

Once we have the data, we must transform it such that each row contains a pair of temperature
values for a given range. Vizagrams.jl reshapes the table with DataFrames.jl (`stack`,
`groupby`, `combine`); here the rows are built with arrays.

```lean
/-- The consecutive pairs of a list. -/
def pairwise {α : Type} (xs : Array α) : Array (α × α) :=
  xs.zip (xs.extract 1 xs.size)

/-- A row for each location and each pair of consecutive temperatures:
the location, the low and high temperatures and the label of the range. -/
def df : DataTable :=
  let rows := weather.flatMap fun (loc, ts) =>
    (pairwise labels).zip (pairwise ts) |>.map fun ((l₁, l₂), (t₁, t₂)) =>
      (loc, t₁, t₂, l₁ ++ " | " ++ l₂)
  .ofColumns! #[
    ("location", .of (rows.map (·.1))),
    ("low_temp", .of (rows.map (·.2.1))),
    ("high_temp", .of (rows.map (·.2.2.1))),
    ("label_temp", .of (rows.map (·.2.2.2)))]
```

We can now use Vizagrams to express the graphic: each range is a trail, a thick line, from the
low to the high temperature.

```lean
/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

/-- The colors of the ranges. -/
def colors : Array Value :=
  #["#F28E2B", "#4E79A7", "#FFBE7D", "#A0CBE8"].map .string

def plt : Except String Plot :=
  plot #[
      ("x", "location"),
      ("y", { source := "high_temp", domain := some (.interval (-10) 40),
              codomain := some (.interval 0 200) }),
      ("low_y", { source := "low_temp", domain := some (.interval (-10) 40),
                  codomain := some (.interval 0 200) }),
      ("color", { source := "label_temp", codomain := some (.values colors) })]
    df
    (graphic := ∑ fun row =>
      ({ fill_color := row.getColor? 0 "color"
         stroke_color := some (.rgb 1 1 1) } : Style) *
        ((({ pts := #[![num row "x", num row "low_y"],
                      ![num row "x", num row "y"]],
             ws := #[20] } : Trail) : Mark) : 𝕋 Mark))
    (config := { yaxis := { title := some "Temperature (°C)" } })
```

```viz
fig (plotD plt) (height := 400)
```

```lean -show
end Docs.Gallery.FloatingBar
```
