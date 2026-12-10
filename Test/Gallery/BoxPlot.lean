import Vizagrams

/-!
# Gallery: BoxPlot

The gallery page "BoxPlot" of Vizagrams.jl (`docs/src/gallery/boxplot.md`, commit 1d9923a),
with the Julia code in comments above the Lean code. Vizagrams already has a `BoxPlot` mark
(`Marks.BoxPlot`); the page recreates it to show how a mark is made.

- The penguins are the Palmer Penguins dataset, without the rows with missing values
  (`Test/Gallery/data/penguins.csv`, see its README), read when this file is compiled.
- `median` and `quantile` are `Marks.BoxPlot.quantile` (the type 7 quantile of Statistics.jl).
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Sty
open Marks Plots Encodings

namespace Gallery.BoxPlot

/-! ## 1. Creating the BoxPlot Mark -/

/-
struct BoxPlot <: Mark
    data
    box_width::Real
end
BoxPlot(;data=[-3,-1,0,1,4],box_width=1) = BoxPlot(data,box_width)

function Vizagrams.ζ(boxplot::BoxPlot)
    (;data, box_width) = boxplot

    # Computing Statistics
    m = median(data)
    q1=quantile(data,0.25)
    q3=quantile(data,0.75)
    iqr = q3 - q1
    li = max(q1 - 1.5*iqr,minimum(data))
    ls = min(q3 + 1.5*iqr,maximum(data))


    # Drawing box elements
    boxbottom = T(0,m)T(0,-(m-q1)/2)Rectangle(h=m-q1,w=box_width)
    boxtop = T(0,m)T(0,(q3-m)/2)Rectangle(h=q3-m,w=box_width)
    linetop    = S(:strokeWidth=>1)*Line([[0,q3],[0,ls]])
    linebottom = S(:strokeWidth=>1)*Line([[0,q1],[0,li]])
    linem = S(:strokeWidth=>2,:stroke=>:white)*Line([[-box_width/2,m],[box_width/2,m]])
    return boxtop + boxbottom + linem + linetop + linebottom
end
-/
structure BoxPlot where
  data : Array Float := #[-3, -1, 0, 1, 4]
  box_width : Float := 1
deriving TypeName

instance : MarkZeta BoxPlot := .mk fun b =>
  let quantile := Marks.BoxPlot.quantile b.data
  -- Computing Statistics
  let m := quantile 0.5
  let q1 := quantile 0.25
  let q3 := quantile 0.75
  let iqr := q3 - q1
  let li := max (q1 - 1.5 * iqr) (b.data.foldl min (b.data.getD 0 0))
  let ls := min (q3 + 1.5 * iqr) (b.data.foldl max (b.data.getD 0 0))
  -- Drawing box elements
  let rect (h : Float) : 𝕋 Mark := (Prim.rect h b.box_width ![0, 0] : Mark)
  let line (p q : Vec2) : 𝕋 Mark := (Prim.polyline #[p, q] : Mark)
  let boxbottom := translate ![0, m] * (translate ![0, -(m - q1) / 2] * rect (m - q1))
  let boxtop := translate ![0, m] * (translate ![0, (q3 - m) / 2] * rect (q3 - m))
  let linetop := ({ stroke_width := some (.px 1) } : Style) * line ![0, q3] ![0, ls]
  let linebottom := ({ stroke_width := some (.px 1) } : Style) * line ![0, q1] ![0, li]
  let linem := ({ stroke_width := some (.px 2), stroke_color := some (.rgb 1 1 1) } : Style) *
    line ![-b.box_width / 2, m] ![b.box_width / 2, m]
  boxtop + boxbottom + linem + linetop + linebottom

instance : Coe BoxPlot Mark := ⟨Mark.mk⟩

/-! ## 2. Plot Specification using BoxPlot -/

/-
using PalmerPenguins
df = DataFrame(PalmerPenguins.load())
df = dropmissing(df);
-/
def df : DataTable := (DataTable.ofCSV (include_str "data/penguins.csv")).toOption.getD {}

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).filterMap fun i => (d.get? i c).bind number?

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float := ((rows.get? 0 c).bind number?).getD 0

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-
plt = plot(df,x=:species,color=:species,y=:body_mass_g,
    graphic=∑(i=:x) do rows
        S(:fill=>rows.color[1])T(rows.x[1],0)BoxPlot(data=rows.y,box_width=40)
    end
)
draw(plt)
-/
def plt : Except String Plot :=
  plot #[("x", "species"), ("color", "species"), ("y", "body_mass_g")] df
    (graphic := ∑ (i := "x") fun rows =>
      ({ fill_color := rows.getColor? 0 "color" } : Style) *
        (translate ![num rows "x", 0] *
          ((({ data := nums rows "y", box_width := 40 } : BoxPlot) : Mark) : 𝕋 Mark)))

#diagram VizBackend.draw₁ (plotD plt)

/-
function GraphicExpression(box::BoxPlot)
    return ∑(; i=:x) do rows
        S(:fill => rows.color[1])T(rows.x[1], 0)BoxPlot(; data=rows.y, box_width=40)
    end
end

plt = plot(df,x=:species,color=:species,y=:body_mass_g,
    graphic=BoxPlot()
)
draw(plt)
-/
-- The graphic of a mark is found by `GraphicExpression.ofMark`, which knows the marks of the
-- library: this is the graphic of `Marks.BoxPlot`, the same as the one above.
def pltMark : Except String Plot :=
  plot #[("x", "species"), ("color", "species"), ("y", "body_mass_g")] df
    (graphic := GraphicExpression.ofMark (({} : Marks.BoxPlot) : Mark))

#diagram VizBackend.draw₁ (plotD pltMark)

/-! ## 3. Altering Axis -/

/-
plt = plot(df,y=:species,color=:species,x=:body_mass_g,
    graphic=∑(i=:y) do rows
        S(:fill=>rows.color[1])T(0,rows.y[1])R(-π/2)BoxPlot(data=rows.x,box_width=40)
    end
)

draw(plt)
-/
def pltH : Except String Plot :=
  plot #[("y", "species"), ("color", "species"), ("x", "body_mass_g")] df
    (graphic := ∑ (i := "y") fun rows =>
      ({ fill_color := rows.getColor? 0 "color" } : Style) *
        (translate ![0, num rows "y"] * (rotate (-π / 2) *
          ((({ data := nums rows "x", box_width := 40 } : BoxPlot) : Mark) : 𝕋 Mark))))

#diagram VizBackend.draw₁ (plotD pltH)

end Gallery.BoxPlot
