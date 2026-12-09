import Vizagrams

/-!
# Tutorial 6: Polar Visualizations

The tutorial "6 - Polar Visualizations" of Vizagrams.jl (`docs/src/tutorials/6_polar.md`,
commit 1d9923a), with the Julia code in comments above the Lean code.

- Julia's `rand([0,1],6)` and `rand([1,2,3],6)` after `Random.seed!(4)` are written out as
  the numbers they give.
- A Julia graphic that calls `getscale(plt, :angle)` refers to the plot it belongs to. In Lean
  a definition cannot refer to itself, so the specification is defined first, and the plot is
  built from it and the graphic (`{ data, spec, graphic : Plot }`).
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings VizBackend
open DataTable (Value)

namespace Tutorials.Polar

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-! ## 1. Pizza Plot -/

/-
Random.seed!(4)
df = DataFrame(x=[1, 2, 3, 5, 1, 2], y=[10, 10, 20, 10, 20, 30],
    c=["a", "b", "a", "a", "b", "a"],d=rand([0,1],6),e=rand([1,2,3],6),
    k=["key1","key2","key3","key4","key5","key6"]
)
-/
def df : DataTable := .ofColumns! #[
  ("x", .of #[(1 : Int), 2, 3, 5, 1, 2]),
  ("y", .of #[(10 : Int), 10, 20, 10, 20, 30]),
  ("c", .of #["a", "b", "a", "a", "b", "a"]),
  -- `rand([0,1],6)` and `rand([1,2,3],6)` after `Random.seed!(4)`
  ("d", .of #[(1 : Int), 1, 1, 1, 0, 0]),
  ("e", .of #[(1 : Int), 3, 2, 3, 2, 3]),
  ("k", .of #["key1", "key2", "key3", "key4", "key5", "key6"])]

/-- `sum(df.x)`. -/
def total : Float := 14

/-
plt = Plot(
    figsize=(300,250),
    data=df,
    encodings=(
        color=(field=:k,datatype=:n),
        angle = (field = :x, datatype=:q, scale_domain=(0,sum(df.x)), scale_range=(0,2π)),
        r = (field=:y, scale_range=(80,120))
    ),
    graphic = Pizza()
)
draw(plt)
-/
def pieChannels : Array (String × PartialEncoding) := #[
  ("color", { field := "k", datatype := some .nominal }),
  ("angle", { field := "x"
              datatype := some .quantitative
              domain := some (.interval 0 total)
              codomain := some (.interval 0 (2 * π)) }),
  ("r", { field := "y", codomain := some (.interval 80 120) })]

def pizzaPlt : 𝕋 Mark :=
  plotD <| Plot.of df pieChannels (graphic := ((({} : Pizza) : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 250) })

#diagram draw₁ pizzaPlt

/-
plt = Plot(
    figsize=(300,250),
    data=df,
    encodings=(…the same…),
    graphic = data -> begin
        acc = cumsum(vcat(0,getscale(plt,:angle)(df.x)[begin:end-1]))
        data = hconcat(data,acc=acc)
        ∑() do row
            S(:fill=>row.color)Slice(rmajor=row.r,ang=row.angle,θ=row.acc,rminor=20)
        end(data)
    end
)
draw(plt)
-/
-- The slices have no stroke here: Julia gives a `Slice` a black stroke by default
-- (DEVIATIONS.md, "Default style of Slice and CBezierPolygon").
/-- The specification of the pie charts. -/
def pieSpec : Spec := (Spec.of df pieChannels { figsize := (300, 250) }).toOption.getD {}

/-- `cumsum(vcat(0, getscale(plt, :angle)(df.x)[begin:end-1]))`: the angle at which each slice
starts. -/
def acc (spec : Spec) : Array Float :=
  let angle := (spec.getscale "angle").getD .identity
  let xs := ((df.column? "x").map (·.values)).getD #[] |>.map fun v =>
    ((v.bind angle).bind number?).getD 0
  (#[0] ++ xs.pop).foldl (fun s a => s.push (s.back?.getD 0 + a)) #[]

/-- `hconcat(data, acc = acc)`. -/
def withAcc (spec : Spec) (data : DataTable) : DataTable :=
  (data.addColumn "acc" (.of (acc spec))).toOption.getD data

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float := ((row.get? 0 c).bind number?).getD 0

def slicePlt : Plot := {
  data := df, spec := pieSpec
  graphic := GraphicExpression.ofFn fun data =>
    (∑ fun row =>
      ({ fill_color := row.getColor? 0 "color" } : Style) *
        ((Prim.slice (num row "r") 20 ![0, 0] (num row "angle") (num row "acc") : Mark) :
          𝕋 Mark)).eval (withAcc pieSpec data) }

#diagram draw₁ ((slicePlt : Mark) : 𝕋 Mark)

/-
plt = Plot(
    figsize=(300,250),
    data=df,
    encodings=(
        color=(field=:k,datatype=:n),
        angle = (field = :x, datatype=:q, scale_domain=(0,sum(df.x)), scale_range=(0,2π)),
        r = (field=:y, scale_range=(80,120)),
        text = (field=:y, scale=IdScale()),
    ),
    graphic = data -> begin
        acc = cumsum(vcat(0,getscale(plt,:angle)(df.x)[begin:end-1]))
        data = hconcat(data,acc=acc)
        ∑() do row
            r = row.r + 15
            x = r*cos(row.acc-π/2+row.angle/2)
            y = r*sin(row.acc-π/2+row.angle/2)
            S(:fill=>row.color,:stroke=>:white)Slice(rmajor=row.r,ang=row.angle,θ=row.acc,rminor=20) +
            S(:fill=>row.color)T(x,y)TextMark(text=row.text,fontsize=8)
        end(data)
    end
)
draw(plt)
-/
def labelSpec : Spec :=
  (Spec.of df (pieChannels.push ("text", { field := "y", scale := some .identity }))
    { figsize := (300, 250) }).toOption.getD {}

def labelPlt : Plot := {
  data := df, spec := labelSpec
  graphic := GraphicExpression.ofFn fun data =>
    (∑ fun row =>
      let r := num row "r" + 15
      let a := num row "acc" - π / 2 + num row "angle" / 2
      let text := ((row.get? 0 "text").map Axes.julia_string).getD ""
      ({ fill_color := row.getColor? 0 "color", stroke_color := some (.rgb 1 1 1) } : Style) *
          ((Prim.slice (num row "r") 20 ![0, 0] (num row "angle") (num row "acc") : Mark) :
            𝕋 Mark) +
        ({ fill_color := row.getColor? 0 "color" } : Style) *
          (translate ![r * Float.cos a, r * Float.sin a] *
            ((({ text, fontsize := 8 } : TextMark) : Mark) : 𝕋 Mark))).eval
      (withAcc labelSpec data) }

#diagram draw₁ ((labelPlt : Mark) : 𝕋 Mark)

/-! ## 2. Radar Plot -/

/-- `collect(range(0,2π,length=length(unique(df.k))+1))[begin:end-1]`. -/
def keyAngles : Codomain := .values ((linspace 0 (2 * π) 7).pop.map .float)

/-
plt = Plot(
    figsize=(300,300),
    data=df,
    config=(coordinate=:polar,),
    encodings=(
        r = (field=:y, datatype=:q, scale_domain =(0,maximum(df[!,:y])), scale_range=(0,150)),
        angle = (field=:k, datatype=:n,
            scale_range=collect(range(0,2π,length=length(unique(df.k))+1))[begin:end-1]),
    ),
    graphic = Polygon() + S(:fill=>:steelblue,:opacity=>1)Circle(r=10)
);
draw(plt)
-/
def radar : 𝕋 Mark :=
  plotD <| Plot.of df
    #[("r", { field := "y"
              datatype := some .quantitative
              domain := some (.interval 0 30)
              codomain := some (.interval 0 150) }),
      ("angle", { field := "k", datatype := some .nominal, codomain := some keyAngles })]
    (graphic := ((Prim.polygon #[![0, 0], ![1, 0], ![0, 1]] : Mark) : 𝕋 Mark) +
      ({ fill_color := some steelblue, opacity := some 1 } : Style) *
        ((Prim.circle 10 : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 300), coordinate := some .polar })

#diagram draw₁ radar

/-
plt = Plot(
    figsize=(300,300),
    data=df,
    config=(
        guide=(a_tick_flag=:in,),
        coordinate=:polar,),
    encodings=(
        r = (field=:y, datatype=:q, scale_domain =(0,maximum(df[!,:y])+10), scale_range=(70,150)),
        angle = (field=:k, datatype=:n,
            scale_range=collect(range(0,2π,length=length(unique(df.k))+1))[begin:end-1]),
        color=(field=:d,datatype=:n),
        size=(field=:e,datatype=:q),
    ),
    graphic = Line() + S(:opacity=>1)Circle()
);
draw(plt)
-/
-- `guide = (a_tick_flag = :in,)` is not read by Vizagrams.jl (DEVIATIONS.md, "Polar plots")
def radarDonut : 𝕋 Mark :=
  plotD <| Plot.of df
    #[("r", { field := "y"
              datatype := some .quantitative
              domain := some (.interval 0 40)
              codomain := some (.interval 70 150) }),
      ("angle", { field := "k", datatype := some .nominal, codomain := some keyAngles }),
      ("color", { field := "d", datatype := some .nominal }),
      ("size", { field := "e", datatype := some .quantitative })]
    (graphic := ((Prim.polyline #[![0, 0], ![1, 1]] : Mark) : 𝕋 Mark) +
      ({ opacity := some 1 } : Style) * ((Prim.circle 1 : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 300), coordinate := some .polar })

#diagram draw₁ radarDonut

end Tutorials.Polar
