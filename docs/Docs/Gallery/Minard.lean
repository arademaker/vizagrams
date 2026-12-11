import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Minard's Chart" =>
%%%
tag := "gallery-minard"
htmlSplit := .never
%%%

In this example, we reproduce
[Minard's depiction of Napoleon's march on Russia](https://commons.wikimedia.org/wiki/File:Minard.png).
The visualization can be broken down in two subplots. The first contains a `Trail` plot with the
number of troops marching, and the second is the temperature variation.

```lean -show
namespace Docs.Gallery.Minard
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
open Docs.Tutorials.DataVisualization (plotD)
```

The data are the tables `Minard.troops`, `Minard.temp` and `Minard.cities` of the R package
HistData, which Vizagrams.jl reads with RDatasets.jl; here they are files of the gallery's data
(see its README).

```lean
def troops : DataTable :=
  (DataTable.ofCSV (include_str "data/Minard.troops.csv")).toOption.getD {}
def temp : DataTable :=
  (DataTable.ofCSV (include_str "data/Minard.temp.csv")).toOption.getD {}
def cities : DataTable :=
  (DataTable.ofCSV (include_str "data/Minard.cities.csv")).toOption.getD {}
```

First, we create the marching plot, and then draw the text labels over the plot. Each group of
troops, in each direction, is a trail through the points of its rows, as wide as the number of
survivors.

```lean
/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

def plt : Plot :=
  let p := Plot.of troops #[
      ("x", { field := "Long" }),
      ("y", { field := "Lat", domain := some (.interval 53.8 56) }),
      ("color", { field := "Direction", datatype := some .nominal,
                  codomain := some
                    (.values #[.string "#bd9e39", .string "#808080"]) }),
      ("detail", { field := "Group", datatype := some .nominal }),
      ("size", { field := "Survivors", codomain := some (.interval 1 10) })]
    (∑ (i := "detail") (∑ (i := "color") fun row =>
      ({ fill_color := row.getColor? 0 "color" } : Style) *
        ((({ pts := (nums row "x").zip (nums row "y") |>.map
               fun (x, y) => ![x, y]
             ws := nums row "size" } : Trail) : Mark) : 𝕋 Mark)))
    { title := "Minard"
      xaxis := { mark := some NilD }
      yaxis := { titleangle := some (π / 2) }
      figsize := (1000, 300) }
  match p with
  | .ok p => p
  | .error _ =>
    { data := {}, spec := {}, graphic := GraphicExpression.ofFn fun _ => NilD }
```

The names of the cities are placed where the plot puts their longitude and latitude:
`plt row var enc` is the value of the column `var` of a row on the channel `enc` of the plot.

```lean
/-- Where `plt` puts the value of column `var` of a row on channel `enc`. -/
def at₀ (row : DataTable) (var enc : String) : Float :=
  (((plt row var enc)[0]?).bind id |>.bind number?).getD 0

def citiesGraphic : 𝕋 Mark :=
  (∑ fun row =>
    let city := ((row.get? 0 "City").bind (·.toString?)).getD ""
    translate ![at₀ row "Long" "x", at₀ row "Lat" "y"] *
      ((({ text := city } : TextMark) : Mark) : 𝕋 Mark)).eval cities

def march : 𝕋 Mark := ((plt : Mark) : 𝕋 Mark) + citiesGraphic
```

```viz
fig march (width := some 800)
```

Next, we produce the temperature plot, with the scale of the longitudes of the marching plot.

```lean
def black : Color := .rgb 0 0 0

def pltTemp : Except String Plot :=
  Plot.of temp #[
      ("x", { field := "Long", scale := plt.getscale "x" }),
      ("y", { field := "Temp" })]
    (GraphicExpression.ofTree
      (({ stroke_color := some black } : Style) *
          ((Prim.polyline #[![0, 0], ![1, 1]] : Mark) : 𝕋 Mark) +
        ({ fill_color := some black, opacity := some 1 } : Style) *
          ((Prim.square 10 : Mark) : 𝕋 Mark)))
    { figsize := (1000, 100)
      ygrid := { mark := some NilD }
      xaxis := { title := some "Logitude" }
      yaxis := { title := some "Temperature", titleangle := some (π / 2) } }
```

```viz
fig (plotD pltTemp) (width := some 800)
```

Finally, the full visualization.

```lean
def full : 𝕋 Mark := march ↓ plotD pltTemp
```

```viz
fig full (width := some 800)
```

```lean -show
end Docs.Gallery.Minard
```
