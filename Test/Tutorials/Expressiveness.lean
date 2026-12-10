import Vizagrams

/-!
# Tutorial 4: Graphic Expressions

The tutorial "4 - Graphic Expressions" of Vizagrams.jl
(`docs/src/tutorials/4_expressiveness.md`, commit 1d9923a), with the Julia code in comments
above the Lean code.

A graphic expression says how to draw data in three parts: how to split the data into pieces
(the rows, or the groups of rows with the same value of a column), how to draw each piece (a
function from the piece to a diagram), and how to combine the drawings (`+`, or stacking
with `↑`, `→`, …). `∑ (i := "color") f` groups the data by the column `color`, draws each
group with `f` and adds the drawings; `∑ f` draws each row.

- Julia reads the `cars` dataset with VegaDatasets.jl and drops the rows with a missing
  value. Here `docs/Docs/Tutorials/data/cars.csv` is that dataset, without those rows (392 of 406 cars; see
  `data/README.md`). The year of a car is the text `1970-01-01`, as in Julia.
- Julia's `combine(groupby(df, cols), …)` keeps the groups in the order in which their
  values first appear; `groups` does the same.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings VizBackend
open DataTable (Value)

namespace Tutorials.Expressiveness

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float := ((rows.get? 0 c).bind number?).getD 0

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The mean of the numbers of column `c`. -/
def mean (t : DataTable) (c : String) : Float :=
  let xs := nums t c
  xs.foldl (· + ·) 0 / xs.size.toFloat

/-- The points `(x, y)` of the rows (`rows.x ⊗ rows.y`). -/
def points (rows : DataTable) : Array Vec2 :=
  (nums rows "x").zipWith (fun x y => ![x, y]) (nums rows "y")

/-- `d₁ ↑ (g, d₂)` of Vizagrams.jl: `d₂` above `d₁`, then moved by `g`. -/
def upBy (d₁ : 𝕋 Mark) (g : Mat2Vec2) (d₂ : 𝕋 Mark) : 𝕋 Mark :=
  ℍ.id * d₁ + g * envelope_position_marks d₁ ![0, 1] d₂ 0

/-- Julia's `round(x; digits = 1)`. -/
def round1 (x : Float) : Float := (x * 10).round / 10

/-- A number as Julia's `string` writes it. -/
def str (x : Float) : String := Axes.julia_string (.float x)

/-
df = DataFrame(dataset("cars"));
df = dropmissing(df);
-/
def df : DataTable :=
  (DataTable.ofCSV (include_str "../../docs/Docs/Tutorials/data/cars.csv")).toOption.getD {}

/-- The rows of `t` grouped by the values of the columns `cs`, in the order in which each
combination of values first appears (`groupby(df, cs)` of DataFrames.jl). -/
def groups (t : DataTable) (cs : Array String) : Array DataTable :=
  let key (i : Nat) : String :=
    ", ".intercalate (cs.toList.map fun c => ((t.get? i c).map Axes.julia_string).getD "")
  let keys := (Array.range t.nrows).map key
  let distinct := keys.foldl (fun acc k => if acc.contains k then acc else acc.push k) #[]
  distinct.map fun k => t.gather ((Array.range t.nrows).filter fun i => keys[i]! == k)

/-- The text column `c` of the first row of each group. -/
def firstStrs (gs : Array DataTable) (c : String) : Array String :=
  gs.map fun g => ((g.get? 0 c).bind Value.toString?).getD ""

/-! ## 1. Scatter Plots v.s. Line Plots -/

/-
gdf = combine(groupby(df,[:Year,:Origin]),:Horsepower=>mean,:Miles_per_Gallon=>mean)
-/
def yearOrigin : Array DataTable := groups df #["Year", "Origin"]

def gdf : DataTable := .ofColumns! #[
  ("Year", .of (firstStrs yearOrigin "Year")),
  ("Origin", .of (firstStrs yearOrigin "Origin")),
  ("Horsepower_mean", .of (yearOrigin.map (mean · "Horsepower"))),
  ("Miles_per_Gallon_mean", .of (yearOrigin.map (mean · "Miles_per_Gallon")))]

-- the table of DataFrames.jl: 36 groups, the first and the last
#guard gdf.nrows == 36
#guard firstStrs #[gdf] "Origin" == #["USA"]
#guard (num gdf "Horsepower_mean" - 166.95454545454547).abs < 1e-9
#guard (gdf.get? 35 "Origin") == some (.string "Europe")
#guard ((nums gdf "Miles_per_Gallon_mean")[35]! - 34.36).abs < 1e-9

/-- The encodings of the plots of `gdf`. -/
def yearly : Array (String × PartialEncoding) :=
  #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" }),
    ("color", { field := "Origin" })]

/-
plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic = ∑() do row
        S(:fill=>row.color)Circle(r=5,c=[row.x,row.y])
    end
)
draw(plt)
-/
def scatter : 𝕋 Mark := plotD <| Plot.of gdf yearly
  (∑ fun row =>
    ({ fill_color := row.getColor? 0 "color" } : Style) *
      ((Prim.circle 5 ![num row "x", num row "y"] : Mark) : 𝕋 Mark))
  { xaxis := { ticktextangle := π / 2 } }

#diagram draw₁ scatter

/-
plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic= ∑(i=:color) do rows
        S(:stroke=>rows.color[1],:strokeWidth=>3)Line(rows.x,rows.y)
    end
)
draw(plt)
-/
def lines : 𝕋 Mark := plotD <| Plot.of gdf yearly
  (∑ (i := "color") fun rows =>
    ({ stroke_color := rows.getColor? 0 "color", stroke_width := some (.px 3) } : Style) *
      ((Prim.polyline (points rows) : Mark) : 𝕋 Mark))
  { xaxis := { ticktextangle := π / 2 } }

#diagram draw₁ lines

/-! ## 2. Exploring Graphic Expressions -/

/-
plt = Plot(
    title="MyPlot",
    data=df,
    encodings=(
        x = (field = :Horsepower,),
        y = (field = :Displacement,),
        color = (field = :Origin, scale_range=:tableau_superfishel_stone),
        smile = (field = :Cylinders, scale_range=(-1,1),),
    ),
    graphic = ∑() do row
        T(row[:x],row[:y])U(5)Face(headstyle=S(:fill=>row[:color]),smile=row[:smile])
    end
)
draw(plt, height=400)
-/
def faces : 𝕋 Mark := plotD <| Plot.of df
  #[("x", { field := "Horsepower" }), ("y", { field := "Displacement" }),
    ("color", { field := "Origin", codomain := some (.scheme Scales.tableau_superfishel_stone) }),
    ("smile", { field := "Cylinders", codomain := some (.interval (-1) 1) })]
  (∑ fun row =>
    translate ![num row "x", num row "y"] * (scale 5 *
      ((({ headstyle := { fill_color := row.getColor? 0 "color" }, smile := num row "smile" } :
        Face) : Mark) : 𝕋 Mark)))
  { title := "MyPlot" }

#diagram draw₁ faces

/-
plt = Plot(
    config=(xaxis=(ticktextangle=π/2,),),
    data=gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic= ∑(i=:color) do rows
        S(:stroke=>rows.color[1],:strokeWidth=>2)*
        Arrow(rows.x,rows.y,headsize=5,headstyle=S(:fill=>rows.color[1]))
    end
)
draw(plt)
-/
def arrows : 𝕋 Mark := plotD <| Plot.of gdf yearly
  (∑ (i := "color") fun rows =>
    ({ stroke_color := rows.getColor? 0 "color", stroke_width := some (.px 2) } : Style) *
      ((({ pts := points rows, headsize := 5,
           headstyle := { fill_color := rows.getColor? 0 "color" } } : Arrow) : Mark) : 𝕋 Mark))
  { xaxis := { ticktextangle := π / 2 } }

#diagram draw₁ arrows

/-
gdf = combine(groupby(df,[:Year,:Origin]),:Horsepower=>mean,:Miles_per_Gallon=>mean)

gdf = sort(gdf,:Year)

plt = Plot(
    title="MyPlot",
    config=(
            xaxis=(ticktextangle=π/2,),
            yaxis=(ticktextangle=0,ticktextanchor=:c),
        ),
    data = gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
    ),
    graphic = ∑(i=:color,orderby=:color,descend=false) do row
        S(:strokeWidth=>5)Area(pts=row.x ⊗ row.y,color=row.color[1])
    end
)

draw(plt)
-/
-- `ticktextanchor` is not an option of Vizagrams.jl's axes: Julia ignores it.
def areas : 𝕋 Mark := plotD <| Plot.of (gdf.orderBy "Year") yearly
  -- Lean's `∑` adds the pieces in the opposite order to Julia's, hence `descend := true`
  (∑ (i := "color") (orderby := "color") (descend := true) fun rows =>
    ({ stroke_width := some (.px 5) } : Style) *
      ((({ pts := points rows, color := (rows.getColor? 0 "color").getD red } : Area) : Mark) :
        𝕋 Mark))
  { title := "MyPlot"
    xaxis := { ticktextangle := π / 2 }
    yaxis := { ticktextangle := 0 } }

#diagram draw₁ areas

/-
gdf = combine(groupby(df,[:Origin]),nrow,)
gdf = rename(gdf, :nrow=>:Total_Cars);

plt = Plot(
    data=gdf,
    encodings=(
        x=(field=:Origin,),
        y=(field=:Total_Cars,),
        text=(field=:Total_Cars,scale=IdScale()),
    ),
    graphic= ∑() do row
        bar = S(:fill=>:steelblue)*Bar(h=row[:y],c=[row[:x],0],w=40)
        text= TextMark(text=row[:text])
        return bar ↑ (T(row[:x],5),text)
    end
)
draw(plt)
-/
def origins : Array DataTable := groups df #["Origin"]

def totals : DataTable := .ofColumns! #[
  ("Origin", .of (firstStrs origins "Origin")),
  ("Total_Cars", .of (origins.map fun g => (g.nrows : Int)))]

#guard firstStrs origins "Origin" == #["USA", "Japan", "Europe"]
#guard origins.map (·.nrows) == #[245, 79, 68]

def totalBars : 𝕋 Mark := plotD <| Plot.of totals
  #[("x", { field := "Origin" }), ("y", { field := "Total_Cars" }),
    ("text", { field := "Total_Cars", scale := some .identity })]
  (∑ fun row =>
    let bar := ({ fill_color := some steelblue } : Style) *
      ((({ h := num row "y", c := ![num row "x", 0], w := 40 } : Bar) : Mark) : 𝕋 Mark)
    let text : 𝕋 Mark :=
      (({ text := toString (num row "text").round.toInt64 } : TextMark) : Mark)
    upBy bar (translate ![num row "x", 5]) text)
  {}

#diagram draw₁ totalBars

/-
gdf = combine(groupby(df,[:Origin, :Cylinders]),:Miles_per_Gallon=>mean,:Horsepower=>mean);
plt = Plot(
    data=gdf,
    encodings=(
        x=(field=:Cylinders,),
        y=(field=:Miles_per_Gallon_mean,scale_domain = (0,100)),
        color=(field=:Origin,datatype=:n),
    ),
    graphic =
        ∑(i=:x,op=+,
            ∑(i=:color,op=↑,orderby=:color, descend=false,
                ∑() do row
                    S(:fill=>row[:color])Bar(h=row[:y],c=[row[:x],0], w = 40)
                end
            )
        )
    )
draw(plt, height=400)
-/
def originCylinders : Array DataTable := groups df #["Origin", "Cylinders"]

def gdf₂ : DataTable := .ofColumns! #[
  ("Origin", .of (firstStrs originCylinders "Origin")),
  ("Cylinders", .of (originCylinders.map fun g => match g.get? 0 "Cylinders" with
    | some (.int c) => c
    | _ => 0)),
  ("Miles_per_Gallon_mean", .of (originCylinders.map (mean · "Miles_per_Gallon"))),
  ("Horsepower_mean", .of (originCylinders.map (mean · "Horsepower")))]

#guard firstStrs originCylinders "Origin" ==
  #["USA", "Japan", "USA", "Europe", "USA", "Japan", "Japan", "Europe", "Europe"]
#guard (nums gdf₂ "Cylinders") == #[8, 4, 6, 4, 4, 3, 6, 6, 5]

/-- The encodings of the stacked bars. -/
def stackedEncodings : Array (String × PartialEncoding) :=
  #[("x", { field := "Cylinders" }),
    ("y", { field := "Miles_per_Gallon_mean", domain := some (.interval 0 100) }),
    ("color", { field := "Origin", datatype := some .nominal })]

/-- The bar of a row. -/
def bar (row : DataTable) (w : Float := 40) : 𝕋 Mark :=
  ({ fill_color := row.getColor? 0 "color" } : Style) *
    ((({ h := num row "y", c := ![num row "x", 0], w } : Bar) : Mark) : 𝕋 Mark)

/-- The stacked bars, with `f` for each row (Lean's `∑` stacks in the opposite order to
Julia's, hence `descend := true`). -/
def stacked (f : DataTable → 𝕋 Mark) : GraphicExpression DataTable :=
  ∑ (i := "x") (op := (· + ·))
    (∑ (i := "color") (op := (· ↑ ·)) (orderby := "color") (descend := true) (∑ f))

def stackedBars : 𝕋 Mark := plotD <| Plot.of gdf₂ stackedEncodings (stacked (bar ·)) {}

#diagram draw₁ stackedBars

/-
plt = Plot(;
    data=gdf,
    encodings=(
        x=(field=:Cylinders,),
        y=(field=:Miles_per_Gallon_mean, scale_domain=(0, 100)),
        color=(field=:Origin, datatype=:n),
        text=(field=:Miles_per_Gallon_mean, scale=x -> x),
    ),
    graphic=∑(i=:x, op=+,
        ∑(i=:color, op=↑, orderby=:color, descend=false,
            ∑() do row
                S(:fill => row[:color])Bar(; h=row[:y], c=[row[:x], 0], w=40) +
                S(:fill => :white) * TextMark(;
                    text=round(row[:text]; digits=1), pos=[row[:x], row[:y] / 2], fontsize=7
                )
            end,
        ),
    ),
)
draw(plt; height=400)
-/
def white : Color := .rgb 1 1 1

/-- White text. -/
def whiteText (t : TextMark) : 𝕋 Mark :=
  ({ fill_color := some white } : Style) * ((t : Mark) : 𝕋 Mark)

def stackedText : 𝕋 Mark := plotD <| Plot.of gdf₂
  (stackedEncodings.push ("text", { field := "Miles_per_Gallon_mean", scale := some .identity }))
  (stacked fun row => bar row +
    whiteText { text := str (round1 (num row "text")), pos := ![num row "x", num row "y" / 2],
                fontsize := 7 })
  {}

#diagram draw₁ stackedText

/-
plt = Plot(;
    data=gdf,
    encodings=(
        x=(field=:Cylinders,),
        y=(field=:Miles_per_Gallon_mean, scale_domain=(0, 100)),
        color=(field=:Origin, datatype=:n),
        text=(field=:Miles_per_Gallon_mean, scale=IdScale()),
        w=(
            field=:Horsepower_mean,
            scale_domain=(75, 160),
            scale_range=(20, 50),
            legend=(fmark=x -> Bar(; h=1, w=x),),
        ),
        textw=(field=:Horsepower_mean, scale=IdScale()),
    ),
    graphic=∑(i=:x, op=+,
        ∑(i=:color, op=↑, orderby=:color, descend=false,
            ∑() do row
                S(:fill => row[:color])Bar(; h=row[:y], c=[row[:x], 0], w=row[:w]) +
                S(:fill => :white) * TextMark(;
                    text=round(row[:text]; digits=1),
                    pos=[row[:x] + row[:w] / 2 - 2, row[:y] / 2],
                    fontsize=5,
                    angle=π / 2,
                    anchor=:s,
                ) +
                S(:fill => :white) * TextMark(;
                    text=round(row[:textw]; digits=1),
                    pos=[row[:x], 2],
                    fontsize=5,
                    anchor=:s,
                )
            end,
        ),
    ),
)
draw(plt; height=400)
-/
def stackedWidths : 𝕋 Mark := plotD <| Plot.of gdf₂
  (stackedEncodings ++ #[
    ("text", { field := "Miles_per_Gallon_mean", scale := some .identity }),
    ("w", { field := "Horsepower_mean", domain := some (.interval 75 160),
            codomain := some (.interval 20 50),
            legend := some { fmark := some fun v =>
              ((({ h := 1, w := (number? v).getD 0 } : Bar) : Mark) : 𝕋 Mark) } }),
    ("textw", { field := "Horsepower_mean", scale := some .identity })])
  (stacked fun row =>
    let w := num row "w"
    bar row w +
      whiteText { text := str (round1 (num row "text")),
                  pos := ![num row "x" + w / 2 - 2, num row "y" / 2], fontsize := 5,
                  angle := π / 2, anchor := .s } +
      whiteText { text := str (round1 (num row "textw")), pos := ![num row "x", 2],
                  fontsize := 5, anchor := .s })
  {}

#diagram draw₁ stackedWidths

end Tutorials.Expressiveness
