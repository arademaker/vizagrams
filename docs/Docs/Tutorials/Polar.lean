import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Polar Visualizations" =>
%%%
tag := "tutorial-polar"
htmlSplit := .never
%%%

At the moment, all our plots have used the typical Cartesian coordinates. In this tutorial, we
explore data visualizations that use the polar coordinate system.

```lean -show
namespace Docs.Tutorials.Polar
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
open Docs.Tutorials.DataVisualization (plotD)
```

# Pizza Plot

Let us start with the very common pizza plot (pie chart). To construct such a plot, we must map
a data column to angles. Moreover, we need to compute the cumulative angle, in order to rotate
the slices by the right amount. Note that this plot does not have any coordinate axes, as we
don't use x and y when specifying the pizza.

The quick way of producing this plot is by using the preset mark `Pizza`. The columns `d` and
`e` of the data are drawn at random by Vizagrams.jl (`rand([0,1],6)` and `rand([1,2,3],6)` after
`Random.seed!(4)`); here they are the numbers Julia gives, written out.

```lean
def df : DataTable := .ofColumns! #[
  ("x", .of #[(1 : Int), 2, 3, 5, 1, 2]),
  ("y", .of #[(10 : Int), 10, 20, 10, 20, 30]),
  ("c", .of #["a", "b", "a", "a", "b", "a"]),
  ("d", .of #[(1 : Int), 1, 1, 1, 0, 0]),
  ("e", .of #[(1 : Int), 3, 2, 3, 2, 3]),
  ("k", .of #["key1", "key2", "key3", "key4", "key5", "key6"])]

/-- The sum of the column `x`. -/
def total : Float := 14

def pieChannels : Array (String × PartialEncoding) := #[
  ("color", { field := "k", datatype := some .nominal }),
  ("angle", { field := "x"
              datatype := some .quantitative
              domain := some (.interval 0 total)
              codomain := some (.interval 0 (2 * π)) }),
  ("r", { field := "y", codomain := some (.interval 80 120) })]

def pizzaPlt : 𝕋 Mark :=
  plotD <| Plot.of df pieChannels
    (graphic := ((({} : Pizza) : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 250) })
```

```viz
fig pizzaPlt
```

Note that we must adjust the scale for the angle so that the domain goes from `0` to the sum of
the values of `x`, and the range from 0 to 2π. We must also adjust the scale for the radius
variable `r`, so that our pizza is large enough compared to the `figsize`.

We can replicate the pizza plot using `Slice` marks instead. This makes the construction
process more explicit and allows us to more easily create new types of visualizations.

The main hurdle to specify the pizza plot is to compute the cumulative angle. This must be done
over the whole dataset, before we draw each slice. In Vizagrams.jl the graphic is a function of
the data (`data -> …`) that asks the plot for its angle scale (`getscale(plt, :angle)`). In
Lean a definition cannot refer to itself, so we first define the specification, and then build
the plot from its data, its specification and the graphic, which reads the scale of the
specification.

```lean
/-- The specification of the pie charts. -/
def pieSpec : Spec :=
  (Spec.of df pieChannels { figsize := (300, 250) }).toOption.getD {}

/-- The angle at which each slice starts: the cumulative sum of the
scaled angles, starting from 0. -/
def acc (spec : Spec) : Array Float :=
  let angle := (spec.getscale "angle").getD .identity
  let xs := ((df.column? "x").map (·.values)).getD #[] |>.map fun v =>
    ((v.bind angle).bind number?).getD 0
  (#[0] ++ xs.pop).foldl (fun s a => s.push (s.back?.getD 0 + a)) #[]

/-- The data with the column `acc`. -/
def withAcc (spec : Spec) (data : DataTable) : DataTable :=
  (data.addColumn "acc" (.of (acc spec))).toOption.getD data

/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

def slicePlt : Plot := {
  data := df, spec := pieSpec
  graphic := GraphicExpression.ofFn fun data =>
    (∑ fun row =>
      ({ fill_color := row.getColor? 0 "color" } : Style) *
        ((Prim.slice (num row "r") 20 ![0, 0] (num row "angle")
          (num row "acc") : Mark) : 𝕋 Mark)).eval (withAcc pieSpec data) }
```

```viz
fig ((slicePlt : Mark) : 𝕋 Mark)
```

We compute the cumulative angle and append it to the data. We then can simply loop over each
row drawing the slices. The slices have no stroke here, while Vizagrams.jl gives a `Slice` a
black stroke by default.

The advantage of such an approach is that we can now easily add labels. We add a new variable
`text` to our specification, compute the x and y positions for the labels, and add the text
marks.

```lean
def labelSpec : Spec :=
  (Spec.of df (pieChannels.push
      ("text", { field := "y", scale := some .identity }))
    { figsize := (300, 250) }).toOption.getD {}

def labelPlt : Plot := {
  data := df, spec := labelSpec
  graphic := GraphicExpression.ofFn fun data =>
    (∑ fun row =>
      let r := num row "r" + 15
      let a := num row "acc" - π / 2 + num row "angle" / 2
      let text := ((row.get? 0 "text").map Axes.julia_string).getD ""
      ({ fill_color := row.getColor? 0 "color"
         stroke_color := some (.rgb 1 1 1) } : Style) *
          ((Prim.slice (num row "r") 20 ![0, 0] (num row "angle")
            (num row "acc") : Mark) : 𝕋 Mark) +
        ({ fill_color := row.getColor? 0 "color" } : Style) *
          (translate ![r * Float.cos a, r * Float.sin a] *
            ((({ text, fontsize := 8 } : TextMark) : Mark) : 𝕋 Mark))).eval
      (withAcc labelSpec data) }
```

```viz
fig ((labelPlt : Mark) : 𝕋 Mark)
```

# Radar Plot

Our next examples are radar plots. These are distinct from pizza plots in the sense that they
actually use polar coordinates. In order to use polar coordinates in a graphic specification,
we must simply pass `coordinate := some .polar` in the configuration. While the Cartesian
coordinates require the `x` and `y` encoding variables, the polar coordinates require the radius
variable `r` and the `angle`. Vizagrams then computes the `x` and `y` values automatically,
which can be used in graphic expressions.

Let us first do a simple example. The angles of the keys are evenly spaced around the circle:

```lean
/-- Six angles evenly spaced from 0 to 2π (2π left out). -/
def keyAngles : Codomain :=
  .values ((linspace 0 (2 * π) 7).pop.map .float)

def radar : 𝕋 Mark :=
  plotD <| Plot.of df
    #[("r", { field := "y"
              datatype := some .quantitative
              domain := some (.interval 0 30)
              codomain := some (.interval 0 150) }),
      ("angle", { field := "k", datatype := some .nominal
                  codomain := some keyAngles })]
    (graphic := ((Prim.polygon #[![0, 0], ![1, 0], ![0, 1]] : Mark) : 𝕋 Mark) +
      ({ fill_color := some steelblue, opacity := some 1 } : Style) *
        ((Prim.circle 10 : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 300), coordinate := some .polar })
```

```viz
fig radar
```

Using a polygon together with circles we can produce the radar plot: in a plot, the polygon is
drawn through the positions of the data, whatever its own points. Other marks could also be used
in order to produce other types of visualizations. In the next example, we change the radius
scale range so that the frame resembles a donut. Vizagrams.jl's tutorial also passes
`guide = (a_tick_flag = :in,)` to place the ticks on the inner radius, but Vizagrams.jl does not
read that option, so it has no counterpart here.

```lean
def radarDonut : 𝕋 Mark :=
  plotD <| Plot.of df
    #[("r", { field := "y"
              datatype := some .quantitative
              domain := some (.interval 0 40)
              codomain := some (.interval 70 150) }),
      ("angle", { field := "k", datatype := some .nominal
                  codomain := some keyAngles }),
      ("color", { field := "d", datatype := some .nominal }),
      ("size", { field := "e", datatype := some .quantitative })]
    (graphic := ((Prim.polyline #[![0, 0], ![1, 1]] : Mark) : 𝕋 Mark) +
      ({ opacity := some 1 } : Style) * ((Prim.circle 1 : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 300), coordinate := some .polar })
```

```viz
fig radarDonut
```

```lean -show
end Docs.Tutorials.Polar
```
