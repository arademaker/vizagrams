import Vizagrams

/-!
# Gallery: Minard's Chart

The gallery page "Minard's Chart" of Vizagrams.jl (`docs/src/gallery/minard.md`, commit
1d9923a), with the Julia code in comments above the Lean code: Minard's depiction of
Napoleon's march on Russia, a `Trail` plot of the number of troops marching over a plot of
the temperatures.

- The data are the tables of HistData that Julia reads with RDatasets.jl, copied to
  `Test/Gallery/data/` (see its README) and read when this file is compiled.
- `:gray` is the CSS color `#808080`.
- `row.x ⊗ row.y` (the points of the rows) is written with `Array.zip`.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)

namespace Gallery.Minard

/-
using RDatasets
troops = RDatasets.dataset("HistData", "Minard.troops")
temp = RDatasets.dataset("HistData", "Minard.temp")
cities = RDatasets.dataset("HistData", "Minard.cities");
-/
def troops : DataTable := (DataTable.ofCSV (include_str "data/Minard.troops.csv")).toOption.getD {}
def temp : DataTable := (DataTable.ofCSV (include_str "data/Minard.temp.csv")).toOption.getD {}
def cities : DataTable := (DataTable.ofCSV (include_str "data/Minard.cities.csv")).toOption.getD {}

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-
plt = Plot(
    title="Minard",
    config=(
        xaxis=NilD(),
        yaxis=(titleangle=π/2,),
    ),
    figsize=(1000,300),
    data=troops,
    encodings=(
        x = (field = :Long,),
        y = (field = :Lat,scale_domain=(53.8,56)),
        color = (field = :Direction, datatype=:n, scale_range=["#bd9e39",:gray]),
        detail = (field = :Group, datatype=:n),
        size = (field=:Survivors, scale_range=(1,10)),
    ),
    graphic = ∑(i=:detail,∑(i=:color) do row
        S(:fill=>row.color[1])Trail(pts=row.x ⊗ row.y,ws=row.size)
    end)
)
-/
def plt : Plot :=
  let p := Plot.of troops #[
      ("x", { field := "Long" }),
      ("y", { field := "Lat", domain := some (.interval 53.8 56) }),
      ("color", { field := "Direction", datatype := some .nominal,
                  codomain := some (.values #[.string "#bd9e39", .string "#808080"]) }),
      ("detail", { field := "Group", datatype := some .nominal }),
      ("size", { field := "Survivors", codomain := some (.interval 1 10) })]
    (∑ (i := "detail") (∑ (i := "color") fun row =>
      ({ fill_color := row.getColor? 0 "color" } : Style) *
        ((({ pts := (nums row "x").zip (nums row "y") |>.map fun (x, y) => ![x, y],
             ws := nums row "size" } : Trail) : Mark) : 𝕋 Mark)))
    { title := "Minard"
      xaxis := { mark := some NilD }
      yaxis := { titleangle := some (π / 2) }
      figsize := (1000, 300) }
  match p with
  | .ok p => p
  | .error _ => { data := {}, spec := {}, graphic := GraphicExpression.ofFn fun _ => NilD }

/-
cities_graphic = ∑() do row
    T(plt(row,:Long,:x),plt(row,:Lat,:y))*TextMark(text=row.City)
end(cities);

draw(plt + cities_graphic, height=nothing, width=800)
-/
/-- Where `plt` puts the value of column `var` of a row on channel `enc` (`plt(row, var, enc)`). -/
def at₀ (row : DataTable) (var enc : String) : Float :=
  (((plt row var enc)[0]?).bind id |>.bind number?).getD 0

def citiesGraphic : 𝕋 Mark :=
  (∑ fun row =>
    let city := ((row.get? 0 "City").bind (·.toString?)).getD ""
    translate ![at₀ row "Long" "x", at₀ row "Lat" "y"] *
      ((({ text := city } : TextMark) : Mark) : 𝕋 Mark)).eval cities

def march : 𝕋 Mark := ((plt : Mark) : 𝕋 Mark) + citiesGraphic

#diagram VizBackend.draw₁ march

/-
plt_temp = Plot(
    figsize=(1000,100),
    config = (
        ygrid=NilD(),
        xaxis=(title="Logitude",),
        yaxis=(title="Temperature",titleangle=π/2),
        ),
    data=temp,
    encodings=(
        x = (field = :Long,scale = getscale(plt,:x)),
        y = (field = :Temp,),
    ),
    graphic = S(:stroke=>:black)Line() + S(:fill=>:black, :opacity=>1)Square(l=10)
)

draw(plt_temp, height=nothing, width=800)
-/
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

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

#diagram VizBackend.draw₁ (plotD pltTemp)

/-
draw((plt + cities_graphic) ↓ plt_temp, height=nothing, width=800)
-/
def full : 𝕋 Mark := march ↓ plotD pltTemp

#diagram VizBackend.draw₁ full

end Gallery.Minard
