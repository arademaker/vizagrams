import Vizagrams

/-!
# Gallery: The Chart Missing From ALL Spreadsheet Software

The gallery page "The Chart Missing From ALL Spreadsheet Software" of Vizagrams.jl
(`docs/src/gallery/floatingbar.md`, commit 1d9923a), with the Julia code in comments above
the Lean code. Floating stacked bars show ranges of temperatures, as in the video
https://www.youtube.com/watch?v=5zBg9pH_6bE of the Minute Physics channel.

- Julia reads `docs/src/assets/weather.csv` of Vizagrams.jl; its five rows are written here.
- Julia reshapes the table with DataFrames.jl (`stack`, `groupby`, `combine`); here the rows
  are built with arrays.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Sty
open Marks Plots Encodings
open DataTable (Value)

namespace Gallery.FloatingBar

/-
path = joinpath(pkgdir(Vizagrams), "docs", "src", "assets", "weather.csv")
df = DataFrame(CSV.File(path))
-/
/-- The labels of the rows of `weather.csv` (its first column). -/
def labels : Array String :=
  #["winter mean low", "annual mean low", "annual mean", "annual mean high", "summer mean high"]

/-- The temperatures of `weather.csv` (°C), by location. -/
def weather : Array (String × Array Float) := #[
  ("Ontario", #[-9, 3, 8, 13, 27]),
  ("England", #[3, 8, 12, 16, 24]),
  ("Kentucky", #[-3, 8, 14, 20, 30])]

/-
df = stack(df, [:Ontario, :England, :Kentucky], variable_name=:location, value_name=:value)

coalg_pairwise(lst) = [(lst[i],lst[i+1]) for i in 1:length(lst)-1]
df = combine(groupby(df,:location)) do gdf
    hcat(
        DataFrame(coalg_pairwise(gdf[!,:Column1]),[:label_low,:label_high]),
        DataFrame(coalg_pairwise(gdf[!,:value]),[:low_temp,:high_temp])
    )
end
df[!,:label_temp] = df[!,:label_low] .* " | " .* df[!,:label_high]
-/
/-- The consecutive pairs of a list (`coalg_pairwise`). -/
def pairwise {α : Type} (xs : Array α) : Array (α × α) := xs.zip (xs.extract 1 xs.size)

/-- A row for each location and each pair of consecutive temperatures: the location, the
low and high temperatures and the label of the range. -/
def df : DataTable :=
  let rows := weather.flatMap fun (loc, ts) =>
    (pairwise labels).zip (pairwise ts) |>.map fun ((l₁, l₂), (t₁, t₂)) =>
      (loc, t₁, t₂, l₁ ++ " | " ++ l₂)
  .ofColumns! #[
    ("location", .of (rows.map (·.1))),
    ("low_temp", .of (rows.map (·.2.1))),
    ("high_temp", .of (rows.map (·.2.2.1))),
    ("label_temp", .of (rows.map (·.2.2.2)))]

/-
plt = Plot(
    config = (;yaxis=(;title="Temperature (°C)")),
    data=df,
    x = :location,
    y = (field=:high_temp,scale_domain=(-10,40), scale_range=(0,200)),
    low_y = (field=:low_temp,scale_domain=(-10,40), scale_range=(0,200)),
    color = (field=:label_temp,scale_range=["#F28E2B","#4E79A7","#FFBE7D","#A0CBE8"]),
    graphic =
        ∑() do row
            S(:fill=>row.color,:stroke=>:white)*
            Trail([[row.x,row.low_y],[row.x,row.y]],20)
        end
)

draw(plt, height=400)
-/
/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float := ((row.get? 0 c).bind number?).getD 0

/-- The colors of the ranges. -/
def colors : Array Value := #["#F28E2B", "#4E79A7", "#FFBE7D", "#A0CBE8"].map .string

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
      ({ fill_color := row.getColor? 0 "color", stroke_color := some (.rgb 1 1 1) } : Style) *
        ((({ pts := #[![num row "x", num row "low_y"], ![num row "x", num row "y"]],
             ws := #[20] } : Trail) : Mark) : 𝕋 Mark))
    (config := { yaxis := { title := some "Temperature (°C)" } })

#diagram VizBackend.draw₁ (match plt with | .ok p => ((p : Mark) : 𝕋 Mark) | .error _ => NilD)

end Gallery.FloatingBar
