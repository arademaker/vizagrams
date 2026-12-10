import Vizagrams

/-!
# Gallery: Penguins Plot

The gallery page "Penguins Plot" of Vizagrams.jl (`docs/src/gallery/penguins.md`, commit
1d9923a), with the Julia code in comments above the Lean code: a custom mark, a penguin's
bill, used in plots of the Palmer Penguins dataset.

- The penguins are the Palmer Penguins dataset, without the rows with missing values
  (`Test/Gallery/data/penguins.csv`, see its README), read when this file is compiled.
- `median` is `Marks.BoxPlot.quantile · 0.5` (Statistics.jl's).
- CSS colors are written as RGB: `:orange` is `(255, 165, 0)`, `:grey` is `(128, 128, 128)`.
- Julia's `∑` combines the pieces in the reverse order of the data, Lean's in their order
  (DEVIATIONS.md, "`∑` combines the pieces in the order of the data"). In the last plot the
  sexes are stacked with `↑`, so their rows are sorted the other way (`descend := false`),
  which stacks them as in Julia.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty
open Marks Plots Encodings

namespace Gallery.Penguins

def orange : Color := .rgb 1 (165 / 255) 0
def white : Color := .rgb 1 1 1
def grey : Color := .rgb (128 / 255) (128 / 255) (128 / 255)

/-! ## 1. Creating our Penguin Mark -/

/-
struct PenguinBill <: Mark
    bill_length::Real
    bill_depth::Real
end
PenguinBill(;bill_length=40, bill_depth=20) = PenguinBill(bill_length, bill_depth)

function Vizagrams.ζ(p::PenguinBill)::TMark
    (;bill_depth, bill_length) = p
    bill = R(-π/2)U(1/30)Polygon([[-bill_depth,0],[0,bill_length],[bill_depth,0]])
    bill = S(:fill=>:orange)T(0.5,0)*bill
    splash = T(-0.2,0)*QBezierPolygon([[0.2,0],[1,0]],[[1.,1],[0.5,-1]])
    splash = R(π/4)T(-0.1,0.1)S(:fill=>:white)*splash
    eye = T(0.3,0.3)S(:fill=>:orange)Circle(r=0.1) + T(0.3,0.3)Circle(r=0.05)
    return bill + Circle() + splash + eye
end

draw(PenguinBill(),height=200)
-/
structure PenguinBill where
  bill_length : Float := 40
  bill_depth : Float := 20
deriving TypeName

instance : MarkZeta PenguinBill := .mk fun p =>
  let bill : 𝕋 Mark := rotate (-π / 2) * (scale (1 / 30) *
    ((Prim.polygon #[![-p.bill_depth, 0], ![0, p.bill_length], ![p.bill_depth, 0]] : Mark) :
      𝕋 Mark))
  let bill := ({ fill_color := some orange } : Style) * (translate ![0.5, 0] * bill)
  let splash : 𝕋 Mark := translate ![-0.2, 0] *
    ((Prim.mk (.qbezier_polygon #[![0.2, 0], ![1, 0]] #[![1, 1], ![0.5, -1]]) {} : Mark) :
      𝕋 Mark)
  let splash := rotate (π / 4) * (translate ![-0.1, 0.1] *
    (({ fill_color := some white } : Style) * splash))
  let eye : 𝕋 Mark :=
    translate ![0.3, 0.3] * (({ fill_color := some orange } : Style) *
      ((Prim.circle 0.1 : Mark) : 𝕋 Mark)) +
    translate ![0.3, 0.3] * ((Prim.circle 0.05 : Mark) : 𝕋 Mark)
  bill + ((Prim.circle 1 : Mark) : 𝕋 Mark) + splash + eye

instance : Coe PenguinBill Mark := ⟨Mark.mk⟩

def penguin : 𝕋 Mark := (({} : PenguinBill) : Mark)

#diagram VizBackend.draw₁ penguin

/-! ## 2. A Simple Plot -/

/-
df = DataFrame(PalmerPenguins.load())
df = dropmissing(df);
-/
def df : DataTable := (DataTable.ofCSV (include_str "data/penguins.csv")).toOption.getD {}

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).filterMap fun i => (d.get? i c).bind number?

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float := ((rows.get? 0 c).bind number?).getD 0

/-- `median` -/
def median (xs : Array Float) : Float := Marks.BoxPlot.quantile xs 0.5

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-
plt = plot(df,x=:island,y=:species,graphic = PenguinBill())
draw(plt)
-/
def plt1 : Except String Plot :=
  plot #[("x", "island"), ("y", "species")] df
    (graphic := GraphicExpression.ofMark (({} : PenguinBill) : Mark))

#diagram VizBackend.draw₁ (plotD plt1)

/-
plt = plot(df;
    x=:island,
    y=:species,
    graphic=Mark(
        U(20)S(:opacity => 1)PenguinBill())
)
draw(plt)
-/
def plt2 : Except String Plot :=
  plot #[("x", "island"), ("y", "species")] df
    (graphic := GraphicExpression.ofMark (Mark.mk (scale 20 *
      (({ opacity := some 1 } : Style) * penguin))))

#diagram VizBackend.draw₁ (plotD plt2)

/-- The bill of the penguins of `rows`, of their median sizes. -/
def bill (rows : DataTable) : 𝕋 Mark :=
  let pb : PenguinBill := {
    bill_length := median (nums rows "bill_length")
    bill_depth := median (nums rows "bill_depth") }
  ((pb : Mark) : 𝕋 Mark)

/-
plt = plot(df,
    x=:island,
    y=:species,
    color=:species,
    bill_length= (field=:bill_length_mm,scale=IdScale()),
    bill_depth= (field=:bill_depth_mm,scale=IdScale()),
    graphic= ∑(i=:x, ∑(i=:y) do row
        T(row.x[1],row.y[1])U(20)*
        S(:fill=>row.color[1])*
        PenguinBill(
            bill_length=median(row.bill_length),
            bill_depth=median(row.bill_depth)
        )
    end)
)
draw(plt)
-/
def plt3 : Except String Plot :=
  plot #[("x", "island"), ("y", "species"), ("color", "species"),
      ("bill_length", { source := "bill_length_mm", scale := some .identity }),
      ("bill_depth", { source := "bill_depth_mm", scale := some .identity })] df
    (graphic := ∑ (i := "x") (∑ (i := "y") fun row =>
      translate ![num row "x", num row "y"] * (scale 20 *
        (({ fill_color := row.getColor? 0 "color" } : Style) * bill row))))

#diagram VizBackend.draw₁ (plotD plt3)

/-! ## 3. More Complex Example -/

/-
plt = plot(df,
    x=:island,
    y=:species,
    sex=(field=:sex,scale=IdScale()),
    color=:species,
    bill_length= (field=:bill_length_mm,scale_range=[10,100],),
    bill_depth= (field=:bill_depth_mm,scale_range=[10,30]),

    graphic= ∑(i=:x, ∑(i=:y,orderby=:sex, descend=true, ∑(i=:sex,op=↑) do row
                T(0,-10)*
                T(row.x[1],row.y[1])U(10)*
                S(:fill=>row.color[1])*
                (
                    PenguinBill(bill_length=median(row.bill_length),bill_depth=median(row.bill_depth))
                    ←
                    (T(-0.5,0),S(:fill=>:grey)TextMark(text=row.sex[1],fontsize=0.7,fontfamily="monospace"))
                )
    end
    ))
)
draw(plt,height=500)
-/
/-- The bill of one sex, with the sex at its left. -/
def billOfSex (row : DataTable) : 𝕋 Mark :=
  let sex := ((row.get? 0 "sex").bind (·.toString?)).getD ""
  let pb : PenguinBill := {
    bill_length := median (nums row "bill_length")
    bill_depth := median (nums row "bill_depth") }
  let bill : 𝕋 Mark := ((pb : Mark) : 𝕋 Mark)
  let text : 𝕋 Mark := ({ fill_color := some grey } : Style) *
    ((({ text := sex, fontsize := 0.7, fontfamily := "monospace" } : TextMark) : Mark) : 𝕋 Mark)
  translate ![0, -10] * (translate ![num row "x", num row "y"] * (scale 10 *
    (({ fill_color := row.getColor? 0 "color" } : Style) * (bill ←[0.5] text))))

def plt4 : Except String Plot :=
  plot #[("x", "island"), ("y", "species"),
      ("sex", { source := "sex", scale := some .identity }), ("color", "species"),
      ("bill_length", { source := "bill_length_mm", codomain := some (.interval 10 100) }),
      ("bill_depth", { source := "bill_depth_mm", codomain := some (.interval 10 30) })] df
    (graphic := ∑ (i := "x")
      (∑ (i := "y") (orderby := "sex") (descend := false)
        (∑ (i := "sex") (op := (· ↑ ·)) billOfSex)))

#diagram VizBackend.draw₁ (plotD plt4)

end Gallery.Penguins
