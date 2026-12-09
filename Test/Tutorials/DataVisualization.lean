import Vizagrams

/-!
# Tutorial 3: Basics of Data Visualization

The tutorial "3 - Basics of Data Visualization" of Vizagrams.jl
(`docs/src/tutorials/3_datavisualization.md`, commit 1d9923a), with the Julia code in comments
above the Lean code.

- Julia reads the `cars` and `disasters` datasets with VegaDatasets.jl. Here `cars` is a
  subset of vega-datasets' copy (https://github.com/vega/vega-datasets), two cars for each
  year and origin; the data comes from the StatLib Datasets Archive
  (http://lib.stat.cmu.edu/datasets/), distributed in 1982 for educational and scientific
  purposes. The year of a car is an integer: there are no date columns yet (#54).
- The `disasters` dataset (EM-DAT, processed by Our World in Data) has terms of use of its
  own, so the last example uses made-up numbers of the same shape instead: they are not
  real data.
- Julia's `combine(groupby(df, [:Year, :Origin]), …)` is written with `DataTable.groupBy`.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings VizBackend
open DataTable (Value)

namespace Tutorials.DataVisualization

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-! ## 1. First Data Visualization -/

/-
Random.seed!(4)
plt = plot(x=rand(10),y=rand(10))
draw(plt,height=300)
-/
-- the numbers of Julia's `rand(10)` twice after `Random.seed!(4)`
def xs : Array Float := #[0.640560125688334, 0.3244420648938249, 0.4284151183931746,
  0.3539981006442484, 0.6240687276682546, 0.6093405087159935, 0.8148945670877987,
  0.8581761761029205, 0.6260060524629513, 0.7912881561428027]
def ys : Array Float := #[0.6966641341497006, 0.764546495951604, 0.7209784728144065,
  0.1591317695292458, 0.8555817669895023, 0.687814626417216, 0.07768876396573299,
  0.7090475637643283, 0.9537446386983737, 0.512258030579508]

def plt : 𝕋 Mark := plotD <| plot #[("x", .of xs), ("y", .of ys)]

#diagram draw₁ plt

/-
d1 = plt↑S(:fontWeight => :bold)TextMark(; text="This is my plot", anchor=:e, fontsize=14)
d2 =
    R(π / 5) * (
        plt↑(
            S(:fontWeight => :bold) *
            TextMark(; text="This is my plot rotated", anchor=:e, fontsize=14)
        )
    )

d = d1 → (T(50, 0), d2)
draw(d)
-/
def bold : Style := { font_weight := some .bold }

def title (text : String) : 𝕋 Mark :=
  bold * ((({ text, anchor := .e, fontsize := 14 } : TextMark) : Mark) : 𝕋 Mark)

def d1 : 𝕋 Mark := plt ↑ title "This is my plot"
def d2 : 𝕋 Mark := rotate (π / 5) * (plt ↑ title "This is my plot rotated")
-- `d1 → (T(50, 0), d2)`: `d2` at the right of `d1`, then 50 further right
def d : 𝕋 Mark := d1 + (bright d1 d2 (translate ![50, 0]) : ℍ) * d2

#diagram draw₁ d

/-! ## 2. Graphic Specification -/

/-- A subset of the cars dataset: two cars for each year and origin. -/
def cars : DataTable := .ofColumns! #[
  ("Name", .of #[
    "volkswagen 1131 deluxe sedan", "peugeot 504", "toyota corona mark ii", "datsun pl510",
    "chevrolet chevelle malibu", "buick skylark 320", "opel 1900", "peugeot 304",
    "datsun pl510", "toyota corona", "chevrolet vega 2300", "amc gremlin",
    "volkswagen type 3", "volvo 145e (sw)", "toyota corona hardtop", "mazda rx2 coupe",
    "dodge colt hardtop", "chevrolet vega", "volkswagen super beetle", "fiat 124 sport coupe",
    "toyota carina", "datsun 610", "buick century 350", "amc matador",
    "audi fox", "volkswagen dasher", "datsun b210", "toyota corolla 1200",
    "plymouth duster", "amc hornet", "volkswagen dasher", "volkswagen rabbit",
    "toyota corolla", "toyota corona", "plymouth valiant custom", "chevrolet nova",
    "fiat 131", "opel 1900", "honda civic", "datsun b-210",
    "capri ii", "dodge colt", "renault 5 gtl", "volkswagen rabbit custom",
    "honda Accelerationord cvcc", "datsun f-10 hatchback", "buick opel isuzu deluxe", "plymouth arrow gs",
    "volkswagen rabbit custom diesel", "audi 5000", "mazda glc deluxe", "datsun b210 gx",
    "ford fiesta", "oldsmobile cutlass salon brougham", "vw rabbit custom", "mercedes benz 300d",
    "maxda glc deluxe", "datsun 210", "pontiac lemans v6", "mercury zephyr 6",
    "vw rabbit", "audi 4000", "toyota corolla tercel", "datsun 310",
    "chevrolet chevette", "chevrolet citation", "volkswagen jetta", "peugeot 505s turbo diesel",
    "toyota starlet", "honda civic 1300", "plymouth reliant", "buick skylark"]),
  ("Year", .of #[(1970 : Int),
    1970, 1970, 1970, 1970, 1970, 1971, 1971, 1971, 1971, 1971, 1971, 1972,
    1972, 1972, 1972, 1972, 1972, 1973, 1973, 1973, 1973, 1973, 1973, 1974,
    1974, 1974, 1974, 1974, 1974, 1975, 1975, 1975, 1975, 1975, 1975, 1976,
    1976, 1976, 1976, 1976, 1976, 1977, 1977, 1977, 1977, 1977, 1977, 1978,
    1978, 1978, 1978, 1978, 1978, 1979, 1979, 1979, 1979, 1979, 1979, 1980,
    1980, 1980, 1980, 1980, 1980, 1982, 1982, 1982, 1982, 1982, 1982]),
  ("Origin", .of #[
    "Europe", "Europe", "Japan", "Japan", "USA", "USA", "Europe", "Europe",
    "Japan", "Japan", "USA", "USA", "Europe", "Europe", "Japan", "Japan",
    "USA", "USA", "Europe", "Europe", "Japan", "Japan", "USA", "USA",
    "Europe", "Europe", "Japan", "Japan", "USA", "USA", "Europe", "Europe",
    "Japan", "Japan", "USA", "USA", "Europe", "Europe", "Japan", "Japan",
    "USA", "USA", "Europe", "Europe", "Japan", "Japan", "USA", "USA",
    "Europe", "Europe", "Japan", "Japan", "USA", "USA", "Europe", "Europe",
    "Japan", "Japan", "USA", "USA", "Europe", "Europe", "Japan", "Japan",
    "USA", "USA", "Europe", "Europe", "Japan", "Japan", "USA", "USA"]),
  ("Horsepower", .of #[(46 : Int),
    87, 95, 88, 130, 165, 90, 70, 88, 95, 90, 100, 54,
    112, 95, 97, 80, 90, 46, 90, 88, 94, 175, 150, 83,
    67, 67, 65, 95, 100, 71, 70, 75, 96, 95, 105, 86,
    81, 53, 70, 92, 79, 58, 78, 68, 70, 80, 96, 48,
    103, 52, 70, 66, 110, 71, 77, 65, 65, 115, 85, 76,
    78, 60, 65, 70, 90, 74, 80, 58, 60, 84, 84]),
  ("Miles_per_Gallon", .of #[
    26.0, 25.0, 24.0, 27.0, 18.0, 15.0, 28.0, 30.0, 27.0, 25.0,
    28.0, 19.0, 23.0, 18.0, 24.0, 19.0, 25.0, 20.0, 26.0, 26.0,
    20.0, 22.0, 13.0, 14.0, 29.0, 26.0, 31.0, 32.0, 20.0, 19.0,
    25.0, 29.0, 29.0, 24.0, 19.0, 18.0, 28.0, 25.0, 33.0, 32.0,
    25.0, 26.0, 36.0, 29.0, 31.5, 33.5, 30.0, 25.5, 43.1, 20.3,
    32.8, 39.4, 36.1, 19.9, 31.9, 25.4, 34.1, 31.8, 21.5, 19.8,
    41.5, 34.3, 38.1, 37.2, 32.1, 28.0, 33.0, 28.1, 39.1, 35.1,
    27.2, 26.6]),
  ("Acceleration", .of #[
    20.5, 17.5, 15.0, 14.5, 12.0, 11.5, 14.0, 19.5, 14.5, 14.0,
    15.5, 13.0, 23.5, 14.5, 15.5, 13.5, 17.0, 19.5, 21.0, 15.5,
    19.0, 16.5, 13.0, 11.5, 16.5, 15.5, 19.0, 21.0, 16.5, 16.0,
    16.5, 14.0, 16.0, 13.5, 16.0, 16.0, 15.5, 16.9, 17.4, 17.0,
    14.9, 17.7, 18.6, 14.5, 18.5, 16.8, 14.8, 15.5, 21.5, 15.9,
    19.4, 18.6, 14.4, 15.5, 14.0, 20.1, 15.2, 19.2, 15.4, 18.2,
    14.7, 15.8, 18.8, 16.4, 15.5, 16.5, 14.2, 20.4, 16.9, 16.1,
    15.7, 16.4]),
  ("Cylinders", .of #[(4 : Int),
    4, 4, 4, 8, 8, 4, 4, 4, 4, 4, 6, 4, 4, 4, 3, 4,
    4, 4, 4, 4, 4, 8, 8, 4, 4, 4, 4, 6, 6, 4, 4, 4,
    4, 6, 6, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4,
    5, 4, 4, 4, 8, 4, 5, 4, 4, 6, 6, 4, 4, 4, 4, 4,
    4, 4, 4, 4, 4, 4, 4])]

/-
plt = Plot(
    data=df,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Miles_per_Gallon,),
        color=(field=:Origin,)
    ),
    graphic=Circle(r=5)
)
draw(plt)
-/
def plt₂ : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Origin" })]
  (graphic := (Prim.circle 5 : Mark))

#diagram draw₁ plt₂

/-
p = Plot(
    title="Plot",
    figsize=(500,300),
    config=(
        xgrid=(flag=true,),
        ygrid=(flag=true,)
        ),
    data=df,
    encodings=(
        x=(field=:Horsepower,datatype=:q),
        y=(field=:Miles_per_Gallon,),
        color=(field=:Acceleration,scale_range=(:red,:blue)),
        size = (field = :Cylinders,datatype=:o, scale_range=(1,3)),
    ),
    graphic=S(:stroke=>:black)Circle(r=3)
)

draw(p, height=300)
-/
-- The grids are drawn by default, so `flag=true` has no counterpart.
def p : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower", datatype := some .quantitative }),
    ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Acceleration", codomain := some (.between (.rgb 1 0 0) (.rgb 0 0 1)) }),
    ("size", { field := "Cylinders", datatype := some .ordinal, codomain := some (.interval 1 3) })]
  (graphic := ({ stroke_color := some (.rgb 0 0 0) } : Style) * ((Prim.circle 3 : Mark) : 𝕋 Mark))
  (config := { title := "Plot", figsize := (500, 300) })

#diagram draw₁ p

/-! ## 3. More Examples -/

/-- The mean of the numbers of a column. -/
def mean (t : DataTable) (name : String) : Float :=
  let xs := ((t.column? name).map Encodings.numbers).getD #[]
  xs.foldl (· + ·) 0 / xs.size.toFloat

/-
gdf = combine(groupby(df,[:Year,:Origin]),:Horsepower=>mean,:Miles_per_Gallon=>mean)
-/
def gdf : DataTable :=
  let groups := ((cars.groupBy "Year").getD #[]).flatMap fun g => (g.groupBy "Origin").getD #[]
  .ofColumns! #[
    ("Year", .of (groups.map fun g => match g.get? 0 "Year" with
      | some (.int y) => some y
      | _ => none)),
    ("Origin", .of (groups.map fun g => (g.get? 0 "Origin").bind Value.toString?)),
    ("Horsepower_mean", .of (groups.map (mean · "Horsepower"))),
    ("Miles_per_Gallon_mean", .of (groups.map (mean · "Miles_per_Gallon")))]

/-
plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic= S(:strokeWidth=>4)Line()
)
draw(plt)
-/
def line : 𝕋 Mark := (Prim.mk (.polyline #[]) {} : Mark)

def yearly (graphic : GraphicExpression DataTable) : 𝕋 Mark := plotD <| Plot.of gdf
  #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" }),
    ("color", { field := "Origin" })]
  graphic (config := { xaxis := { ticktextangle := π / 2 } })

def lines : 𝕋 Mark := yearly (({ stroke_width := some (.px 4) } : Style) * line)

#diagram draw₁ lines

/-
plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic= S(:strokeWidth=>4)Line() + S(:opacity=>1)Square(l=10)
)
draw(plt)
-/
def linesSquares : 𝕋 Mark := yearly (({ stroke_width := some (.px 4) } : Style) * line +
  ({ opacity := some 1 } : Style) * ((Prim.square 10 : Mark) : 𝕋 Mark))

#diagram draw₁ linesSquares

/-
gdf = combine(groupby(df,[:Year,:Origin]),:Horsepower=>mean,:Miles_per_Gallon=>mean)

plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
    ),
    graphic= S(:fill=>:steelblue)Bar(w=20)
)
draw(plt)
-/
/-- CSS `steelblue`, `rgb(70, 130, 180)`. -/
def steelblue : Color := .rgb (70 / 255) (130 / 255) (180 / 255)

def bar (b : Bar) : 𝕋 Mark := ((b : Mark) : 𝕋 Mark)

def bars : 𝕋 Mark := plotD <| Plot.of gdf
  #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" })]
  (graphic := ({ fill_color := some steelblue } : Style) * bar { w := 20 })
  (config := { xaxis := { ticktextangle := π / 2 } })

#diagram draw₁ bars

/-
plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,scale_domain=(0,400)),
        color=(field=:Origin,),
    ),
    graphic= S(:stroke=>:black)Bar(w=20)
)
draw(plt)
-/
def stackedBars : 𝕋 Mark := plotD <| Plot.of gdf
  #[("x", { field := "Year" }),
    ("y", { field := "Horsepower_mean", domain := some (.interval 0 400) }),
    ("color", { field := "Origin" })]
  (graphic := ({ stroke_color := some (.rgb 0 0 0) } : Style) * bar { w := 20 })
  (config := { xaxis := { ticktextangle := π / 2 } })

#diagram draw₁ stackedBars

/-
disasters = DataFrame(dataset("disasters"))
disasters = dropmissing(disasters);
-- (here made-up numbers of the same shape)
disasters = filter(Cols(:Entity)=>x->x!="All natural disasters", disasters);
-/
/-- The kinds of disaster of the `disasters` dataset. -/
def kinds : Array String := #["Drought", "Earthquake", "Epidemic", "Extreme temperature",
  "Extreme weather", "Flood", "Landslide", "Mass movement (dry)", "Volcanic activity",
  "Wildfire"]

/-- Made-up numbers in place of the `disasters` dataset, which has terms of use of its own:
a row for each kind of disaster and each decade from 1900 to 2010, but a third of them, with
a number of deaths between 1000 and 1000000. Not real data. -/
def disasters : DataTable :=
  let rows := (List.range kinds.size).toArray.flatMap fun i =>
    (List.range 12).toArray.filterMap fun j =>
      if (i + j) % 3 == 0 then none
      else some (kinds[i]!, (1900 + 10 * j : Int), (((i * 7 + j * 13) % 10 + 1) ^ 3 * 1000 : Int))
  .ofColumns! #[
    ("Entity", .of (rows.map (·.1))),
    ("Year", .of (rows.map (·.2.1))),
    ("Deaths", .of (rows.map (·.2.2)))]

/-
plt = Plot(
    title="Disasters",
    config = (
        grid=NilD(),
        ),
    figsize=(500,400),
    data=disasters,
    encodings=(
        x = (field = :Year, datatype = :q, scale_domain=(1900,2017)),
        y = (field = :Entity,datatype=:n, scale_domain=unique(sort(disasters.Entity, rev=true))),
        color = (field = :Entity,legend=(flag=false,)),
        size = (field = :Deaths,datatype=:q, scale_domain =(0,maximum(disasters.Deaths)), scale_range=(2,30))
    ),
    graphic = S(:stroke=>:black,:opacity=>0.8)Circle()
)

draw(plt, height=500)
-/
def entities : Array Value :=
  (((disasters.unique "Entity").map (·.values.filterMap id)).getD #[]).qsort
    (fun a b => (a.toString?.getD "") > (b.toString?.getD ""))

def maxDeaths : Float :=
  (((disasters.column? "Deaths").map Encodings.numbers).getD #[]).foldl max 0

def deaths : PartialEncoding :=
  { field := "Deaths", datatype := some .quantitative, domain := some (.interval 0 maxDeaths),
    codomain := some (.interval 2 30) }

def disastersPlot : 𝕋 Mark := plotD <| Plot.of disasters
  #[("x", { field := "Year", datatype := some .quantitative, domain := some (.interval 1900 2017) }),
    ("y", { field := "Entity", datatype := some .nominal, domain := some (.values entities) }),
    ("color", { field := "Entity", legend := some { flag := false } }),
    ("size", deaths)]
  (graphic := ({ stroke_color := some (.rgb 0 0 0), opacity := some 0.8 } : Style) *
    ((Prim.circle 1 : Mark) : 𝕋 Mark))
  (config := { title := "Disasters", figsize := (500, 400), grid := some NilD })

#diagram draw₁ disastersPlot

end Tutorials.DataVisualization
