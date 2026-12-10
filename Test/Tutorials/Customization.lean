import Test.Tutorials.Expressiveness

/-!
# Tutorial 5: Customizing Visualizations

The tutorial "5 - Customizing Visualizations" of Vizagrams.jl
(`docs/src/tutorials/5_customization.md`, commit 1d9923a), with the Julia code in comments
above the Lean code: legends, frames, axes and titles of a plot.

The data is the cars dataset of tutorial 4 (`Test/Tutorials/Expressiveness.lean`).
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings VizBackend
open DataTable (Value)
open Tutorials.Expressiveness (plotD num nums mean groups firstStrs df white)

namespace Tutorials.Customization

/-- `d₁ v (h, d₂)` of Vizagrams.jl, Julia's `beside(d₁, d₂, v; h, g)`: `d₂` beside `d₁` in
direction `v`, then `d₁` moved by `h` and `d₂` by `g` (`d₁ ↓ (T(0, -5), d₂)` is
`beside d₁ d₂ ![0, -1] (g := translate ![0, -5])`). -/
def beside (d₁ d₂ : 𝕋 Mark) (v : Vec2) (h g : Mat2Vec2 := translate ![0, 0]) : 𝕋 Mark :=
  h * d₁ + g * envelope_position_marks d₁ v d₂ 0

def black : Color := .rgb 0 0 0

/-- A face (`Face(…)`). -/
def face (f : Face) : 𝕋 Mark := ((f : Mark) : 𝕋 Mark)

/-- A text (`TextMark(…)`). -/
def text (t : TextMark) : 𝕋 Mark := ((t : Mark) : 𝕋 Mark)

/-! ## 1. Legends -/

/-- The encodings of the face plots. -/
def faceEncodings (smileLegend : Option LegendConfig) : Array (String × PartialEncoding) :=
  #[("x", { field := "Horsepower" }), ("y", { field := "Displacement" }),
    ("color", { field := "Origin", codomain := some (.scheme Scales.tableau_superfishel_stone) }),
    ("smile", { field := "Cylinders", codomain := some (.interval (-1) 1),
                legend := smileLegend })]

/-- The faces of the rows. -/
def faceGraphic : GraphicExpression DataTable :=
  ∑ fun row =>
    translate ![num row "x", num row "y"] * (scale 5 *
      face { headstyle := { fill_color := row.getColor? 0 "color" }, smile := num row "smile" })

/-
plt = Plot(
    title="MyPlot",
    data=df,
    encodings=(
        x = (field = :Horsepower,),
        y = (field = :Displacement,),
        color = (field = :Origin, scale_range=:tableau_superfishel_stone),
        smile = (field = :Cylinders, scale_range=(-1,1), legend=(fmark=x->Face(size=7,smile=x),)),
    ),
    graphic = ∑() do row
        T(row[:x],row[:y])U(5)Face(headstyle=S(:fill=>row[:color]),smile=row[:smile])
    end
)
draw(plt, height=400)
-/
def faceLegend : 𝕋 Mark := plotD <| Plot.of df
  (faceEncodings (some { fmark := some fun v => face { size := 7, smile := (number? v).getD 0 } }))
  faceGraphic { title := "MyPlot" }

#diagram draw₁ faceLegend

/-
plt = Plot(
    title="MyPlot",
    data=df,
    encodings=(
        x = (field = :Horsepower,),
        y = (field = :Displacement,),
        color = (field = :Origin, scale_range=:tableau_superfishel_stone),
        smile = (field = :Cylinders, scale_range=(-1,1)),
    ),
    graphic = ∑() do row
        T(row[:x],row[:y])U(5)Face(headstyle=S(:fill=>row[:color]),smile=row[:smile])
    end
)

legend_title = S(:fontWeight => "bold")TextMark(fontfamily="Helvetica",text="Smile",fontsize=8)
legend_marks =
        Face(smile=-1) ↓
        (T(0,-0.4),TextMark(text="Cylinders = 3",fontsize=0.6)) →
        (T(2,0),TextMark(text="...",fontsize=1)) →
        (T(2,0),Face(smile=1) ↓
        (T(0,-0.4),TextMark(text="Cylinders = 3",fontsize=0.6)))
legend = legend_title ↓ (T(0,-10),U(8)legend_marks)

draw(plt + T(plt.config.figsize[1]+30,130)legend, height=400)
-/
def facePlot : Except String Plot :=
  Plot.of df (faceEncodings none) faceGraphic { title := "MyPlot" }

def legendTitle : 𝕋 Mark :=
  ({ font_weight := some .bold } : Style) *
    text { fontfamily := "Helvetica", text := "Smile", fontsize := 8 }

/-- The marks of the legend. In Julia `↓` binds tighter than `→` (it has the precedence of
`^`, and `→` that of the arrows, which group to the right), so `a ↓ b → c → d` is
`(a ↓ b) → (c → d)`; a pair `(g, d)` moves `d` by `g`. -/
def legendMarks : 𝕋 Mark :=
  let cyl := text { text := "Cylinders = 3", fontsize := 0.6 }
  let first := beside (face { smile := -1 }) cyl ![0, -1] (g := translate ![0, -0.4])
  let last := beside (face { smile := 1 }) cyl ![0, -1] (g := translate ![0, -0.4])
  let right := beside (text { text := "...", fontsize := 1 }) last ![1, 0]
    (h := translate ![2, 0]) (g := translate ![2, 0])
  beside first right ![1, 0]

def legend : 𝕋 Mark :=
  beside legendTitle (scale 8 * legendMarks) ![0, -1] (g := translate ![0, -10])

def customLegend : 𝕋 Mark :=
  let w := match facePlot with
    | .ok p => Float.ofNat p.config.figsize.1
    | .error _ => 300
  plotD facePlot + translate ![w + 30, 130] * legend

#diagram draw₁ customLegend

/-! ## 2. Frames and Axes -/

/-- Julia's `median`: the middle value, or the mean of the two middle values. -/
def median (xs : Array Float) : Float :=
  let s := xs.qsort (· < ·)
  if s.size == 0 then 0
  else if s.size % 2 == 1 then s[s.size / 2]!
  else (s[s.size / 2 - 1]! + s[s.size / 2]!) / 2

/-
gdf = combine(groupby(df,[:Year,:Origin]),:Horsepower=>mean,:Miles_per_Gallon=>mean,:Cylinders=>median)

gdf = sort(gdf,:Year)
-/
def yearOrigin : Array DataTable := groups df #["Year", "Origin"]

def gdf : DataTable := DataTable.orderBy (.ofColumns! #[
  ("Year", .of (firstStrs yearOrigin "Year")),
  ("Origin", .of (firstStrs yearOrigin "Origin")),
  ("Horsepower_mean", .of (yearOrigin.map (mean · "Horsepower"))),
  ("Miles_per_Gallon_mean", .of (yearOrigin.map (mean · "Miles_per_Gallon"))),
  ("Cylinders_median", .of (yearOrigin.map fun g => median (nums g "Cylinders")))]) "Year"

/-
plt = Plot(
    config=(
            frame_style=S(:stroke=>:white),
            xgrid = (;style=S(:strokeWidth=>30,:strokeOpacity=>0.05)),
            xaxis=(
                    title="years",
                    titleangle=π/2,
                    titlefontsize=8,
                    ticktextangle=π/2,
                    ticktexts=collect(1970:1982),
                    axisarrow=S(:stroke=>:red,:fill=>:red)Arrow(pts=[[0,0],[300,0]],headsize=5),
            ),
            ygrid=NilD(),
            yaxis=(
                    title=TextMark(text="Mean Horsepower",fontsize=7,style= S(:fontWeight=>:bold), angle=π/2),
                    ticktextangle=π/2,
                    tickmark=T(2,0)Square(l=6),
            ),
        ),
    data = gdf,
    encodings=(
        x=(field=:Year,),
        y=(field=:Horsepower_mean,),
        color=(field=:Origin,),
        size = (field = :Cylinders_median,),
    ),
    graphic = S(:opacity=>0.5,:stroke=>:black)Circle()
)

draw(plt,height=400,pad=30)
-/
/-- The title of the y axis, a mark. -/
def yTitle : 𝕋 Mark :=
  text { text := "Mean Horsepower", fontsize := 7, style := { font_weight := some .bold },
         angle := π / 2 }

-- Julia does not pass `titlefontsize` from the plot's configuration to the axis: it has no
-- effect there, and none here.
def framesAxes : 𝕋 Mark := plotD <| Plot.of gdf
  #[("x", { field := "Year" }), ("y", { field := "Horsepower_mean" }),
    ("color", { field := "Origin" }), ("size", { field := "Cylinders_median" })]
  (({ opacity := some 0.5, stroke_color := some black } : Style) *
    ((Prim.circle 1 : Mark) : 𝕋 Mark))
  { frame_style := { stroke_color := some white }
    xgrid := { style := some { stroke_width := some (.px 30), stroke_opacity := some 0.05 } }
    xaxis := {
      title := some "years"
      titleangle := some (π / 2)
      ticktextangle := π / 2
      -- Julia's `ticktexts = collect(1970:1982)`, numbers written as text
      ticktexts := some ((Array.range 13).map fun i => toString (1970 + i))
      axisarrow := some (({ stroke_color := some red, fill_color := some red } : Style) *
        ((({ pts := #[![0, 0], ![300, 0]], headsize := 5 } : Arrow) : Mark) : 𝕋 Mark)) }
    ygrid := { mark := some NilD }
    yaxis := {
      titlemark := some yTitle
      ticktextangle := π / 2
      tickmark := some (translate ![2, 0] * ((Prim.square 6 : Mark) : 𝕋 Mark)) } }

#diagram draw₁ framesAxes

/-! ## 3. Titles -/

/-
plt = Plot(
    data=df,
    encodings=(
        x = (field = :Horsepower,),
        y = (field = :Displacement,),
        size = (field = :Cylinders,),
    ),
    graphic = S(:fill=>:steelblue,:opacity=>0.2,:stroke=>:black)Circle()
)

maintitle = S(:fontWeight=>:bold)TextMark(text="Main Title", anchor=:e,fontfamily="monospace")
subtitle = S(:fontStyle=>:italic)TextMark(text="Subtitle", anchor=:e, fontsize=8,fontfamily="monospace")

title = maintitle ↓ (T(0,-5),subtitle)

d = plt ↑ title

draw(d, height=400)
-/
def titled : 𝕋 Mark :=
  let plt := plotD <| Plot.of df
    #[("x", { field := "Horsepower" }), ("y", { field := "Displacement" }),
      ("size", { field := "Cylinders" })]
    (({ fill_color := some steelblue, opacity := some 0.2, stroke_color := some black } :
        Style) * ((Prim.circle 1 : Mark) : 𝕋 Mark))
    {}
  let maintitle := ({ font_weight := some .bold } : Style) *
    text { text := "Main Title", anchor := .e, fontfamily := "monospace" }
  let subtitle := ({ font_style := some .italic } : Style) *
    text { text := "Subtitle", anchor := .e, fontsize := 8, fontfamily := "monospace" }
  let title := beside maintitle subtitle ![0, -1] (g := translate ![0, -5])
  plt ↑ title

#diagram draw₁ titled

end Tutorials.Customization
