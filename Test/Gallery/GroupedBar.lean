import Vizagrams

/-!
# Gallery: Grouped Bar Chart

The gallery page "Grouped Bar Chart" of Vizagrams.jl (`docs/src/gallery/groupedbar.md`, commit
1d9923a), with the Julia code in comments above the Lean code.

- Julia's `∑` combines the pieces in the reverse order of the data (`c op (b op (a op init))`),
  Lean's in their order (DEVIATIONS.md, "`∑` combines the pieces in the order of the data").
  With `op=→`, Julia puts the last group on the left; here the groups are sorted the other
  way (`descend := true`), which draws them in the same places.
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings

namespace Gallery.GroupedBar

/-
df = DataFrame(
    :category => ["A", "A", "A", "B", "B", "B", "C", "C", "C"],
    :group => ["x", "y", "z", "x", "y", "z", "x", "y", "z"],
    :value => [0.1, 0.6, 0.9, 0.7, 0.2, 1.1, 0.6, 0.1, 0.2]
);
-/
def df : DataTable := .ofColumns! #[
  ("category", .of #["A", "A", "A", "B", "B", "B", "C", "C", "C"]),
  ("group", .of #["x", "y", "z", "x", "y", "z", "x", "y", "z"]),
  ("value", .of #[0.1, 0.6, 0.9, 0.7, 0.2, 1.1, 0.6, 0.1, 0.2])]

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float := ((row.get? 0 c).bind number?).getD 0

/-- The width and the height of the bounding box of a diagram (`boundingwidth`,
`boundingheight`). -/
def boundingSize (d : 𝕋 Mark) : Float × Float :=
  let b := bounding_box_𝕋 d
  (b.upper 0 - b.lower 0, b.upper 1 - b.lower 1)

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-
plt = Plot(
    data=df,
    encodings=(
        x=(field=:category,),
        y=(field=:value,),
        color=(field=:group,datatype=:n),
    ),
    graphic =
        ∑(i=:x,op=+,
            ∑(i=:color,op=→,orderby=:color, descend=false,
                data-> begin
                w = 20
                bars = ∑() do row
                    S(:fill=>row[:color])Bar(h=row[:y],c=[row[:x],0], w = w)
                end(data)
                total_width = boundingwidth(bars)
                T(-total_width/2-w/2,0)bars
            end
            )
        )
)

draw(plt)
-/
def plt : Except String Plot :=
  plot #[("x", "category"), ("y", "value"),
      ("color", { source := "group", datatype := some .nominal })]
    df
    (graphic :=
      ∑ (i := "x") (op := (· + ·))
        (∑ (i := "color") (op := (· → ·)) (orderby := "color") (descend := true) fun data =>
          let w := 20
          let bars := (∑ fun row =>
            ({ fill_color := row.getColor? 0 "color" } : Style) *
              ((({ h := num row "y", c := ![num row "x", 0], w } : Bar) : Mark) :
                𝕋 Mark)).eval data
          let totalWidth := (boundingSize bars).1
          translate ![-totalWidth / 2 - w / 2, 0] * bars))

#diagram VizBackend.draw₁ (plotD plt)

/-
plt = Plot(
    data=df,
    figsize=(400,300),
    encodings=(
        x=(field=:value,),
        y=(field=:category,),
        color=(field=:group,datatype=:n),
    ),
    graphic =
        ∑(i=:y,op=+,
            ∑(i=:color,op=↑,orderby=:color, descend=false,
                data-> begin
                w = 20
                bars = ∑() do row
                    S(:fill=>row[:color])T(0,row[:y])R(-π/2)Bar(h=row[:x], w = w)
                end(data)
                total_height = boundingheight(bars)
                T(0,-total_height/2-w/2)bars
            end
            )
        )
)
draw(plt)
-/
def pltH : Except String Plot :=
  plot #[("x", "value"), ("y", "category"),
      ("color", { source := "group", datatype := some .nominal })]
    df
    (graphic :=
      ∑ (i := "y") (op := (· + ·))
        (∑ (i := "color") (op := (· ↑ ·)) (orderby := "color") (descend := true) fun data =>
          let w := 20
          let bars := (∑ fun row =>
            ({ fill_color := row.getColor? 0 "color" } : Style) *
              (translate ![0, num row "y"] * (rotate (-π / 2) *
                ((({ h := num row "x", w } : Bar) : Mark) : 𝕋 Mark)))).eval data
          let totalHeight := (boundingSize bars).2
          translate ![0, -totalHeight / 2 - w / 2] * bars))
    (config := { figsize := (400, 300) })

#diagram VizBackend.draw₁ (plotD pltH)

end Gallery.GroupedBar
