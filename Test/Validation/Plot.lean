import Test.Helpers

/-! # Tests for the graphics of scaled data, specifications and plots

The drawings are compared with Vizagrams.jl in the golden tests (`plot_*`: the thesis's Code
5.10, 5.11 and 5.12, a line plot and a plot with a title). These check the structure of the
plot tree, the scatter and line graphics, the legends and the configuration. -/

open LinearAlgebra GraphicalPrimitive GeometricPrimitive GraphicalMark FreeMonad Envelope Sty Test
open DataTable (Value)
open Marks Plots


def data : DataTable := .ofColumns! #[
  ("a", .of #[1.0, 2.0, 3.0, 4.0]),
  ("b", .of #[10.0, 20.0, 15.0, 30.0]),
  ("k", .of #["p", "q", "p", "q"])]

def channels : Array (String × Encodings.PartialEncoding) :=
  #[("x", { field := "a" }), ("y", { field := "b" }), ("color", { field := "k" })]

def plot! (p : Except String Plot) : Plot :=
  match p with
  | .ok p => p
  | .error _ => { data := {}, spec := {}, graphic := GraphicExpression.ofFn fun _ => NilD }

/-- The marks at the leaves of a tree, from left to right, leaving out the empty marks (the
`init` of folds). -/
def leaves : 𝕋 Mark → List Mark
  | .pure m => if m.typeName == ``Nil then [] else [m]
  | .liftBind .comp k => leaves (k (0 : Fin 2)) ++ leaves (k (1 : Fin 2))
  | .liftBind (.act _) k => leaves (k (0 : Fin 1))

/-- The names of the types of the marks at the leaves of a tree. -/
def leafNames (t : 𝕋 Mark) : List Lean.Name := (leaves t).map (·.typeName)

/-- The leaves of a tree, each with the transformations above it. -/
def leavesPlaced : 𝕋 Mark → Array (𝕋 Mark)
  | .pure m => if m.typeName == ``Nil then #[] else #[.pure m]
  | .liftBind .comp k => leavesPlaced (k (0 : Fin 2)) ++ leavesPlaced (k (1 : Fin 2))
  | .liftBind (.act h) k => (leavesPlaced (k (0 : Fin 1))).map (.act h)

def legendData : DataTable := .ofColumns! #[
  ("a", .of #[1.0, 2.0]), ("k", .of #["p", "q"]), ("s", .of #[1.0, 5.0])]

def p₀ : Plot := plot! (Plot.of data channels)

/-! ## The plot tree -/


-- `ζ(plot) = spec + graphic(scaled data)`: the spec, then one circle per row
#guard leafNames p₀.ζ == ``Marks.Spec :: List.replicate 4 ``Prim
-- the guides of the spec are marks found by type: the frame, the grids, the axes, the title
-- (twice the frame, grids and axes, as in Julia) and the legend of the colors
#guard leafNames p₀.spec.ζ ==
  [``Marks.Frame, ``Marks.Grid, ``Marks.Grid, ``Marks.XAxis, ``Marks.YAxis,
   ``Marks.Frame, ``Marks.Grid, ``Marks.Grid, ``Marks.XAxis, ``Marks.YAxis, ``Marks.Title,
   ``Marks.Legend]
-- a plot is a mark, which composes with other marks and keeps its type
#guard leafNames (((p₀ : Mark) : 𝕋 Mark) + (Prim.circle 1 : Mark)) == [``Marks.Plot, ``Prim]
#guard (((p₀ : Mark).get? Plot).map (·.encodings.size)) == some 3
-- the axes are the plot's: titles from the fields, the y title turned, 5 ticks
#guard
  let ms := leaves p₀.spec.ζ
  (ms.filterMap (·.get? XAxis)).map (·.title) == ["a", "a"] &&
  (ms.filterMap (·.get? YAxis)).map (fun a => (a.title, a.titleangle, a.nticks)) ==
    [("b", π / 2, 5), ("b", π / 2, 5)]
-- the coordinates are cartesian since there is an `x` encoding; without it, no axes or grids
#guard p₀.config.coordinate == some .cartesian
#guard
  let p := plot! (Plot.of data #[("color", { field := "k" })])
  p.config.coordinate.isNone &&
    !(leafNames p.spec.ζ).any (· ∈ [``Marks.XAxis, ``Marks.YAxis, ``Marks.Grid, ``Marks.Frame])
-- `noAxes` (Julia's `coordinate = nothing`): no axes, grids or frame, even with an `x`
-- encoding; the background is a transparent rectangle
#guard
  let p := plot! (Plot.of data #[("x", { field := "a" }), ("y", { field := "b" })]
    (config := { coordinate := some .noAxes }))
  p.config.coordinate == some .noAxes &&
    !(leafNames p.spec.ζ).any (· ∈ [``Marks.XAxis, ``Marks.YAxis, ``Marks.Grid, ``Marks.Frame])
-- a field that is not a column fails
#guard match Plot.of data #[("x", { field := "z" })] with | .error _ => true | .ok _ => false

/-! ## Configuration -/

-- a mark replaces an axis, a grid, the legends, or all the guides
#guard
  let c : Config := { xaxis := { mark := some (Prim.square 1 : Mark) },
                      ygrid := { mark := some NilD } }
  let p := plot! (Plot.of data channels (config := c))
  let ns := leafNames p.spec.ζ
  !ns.contains ``Marks.XAxis && ns.contains ``Marks.YAxis && ns.count ``Marks.Grid == 2
#guard
  let p := plot! (Plot.of data channels (config := { guide := some (Prim.square 1 : Mark) }))
  leafNames p.spec.ζ == [``Prim]
#guard
  let p := plot! (Plot.of data channels (config := { legends := some NilD }))
  !(leafNames p.spec.ζ).contains ``Marks.Legend
-- a legend is turned off with its flag, or given a title
#guard
  let p := plot! (Plot.of data
    #[("x", { field := "a" }), ("color", { field := "k", legend := some { flag := false } })])
  !(leafNames p.spec.ζ).contains ``Marks.Legend
#guard
  let p := plot! (Plot.of data
    #[("x", { field := "a" }), ("color", { field := "k", legend := some { title := some "Kind" } })])
  ((leaves p.spec.ζ).filterMap (·.get? Legend)).map (·.title) == ["Kind"]
-- the scales are inferred on the figure size
#guard
  let p := plot! (Plot.of data channels (config := { figsize := (100, 50) }))
  match p.spec.encoding? "x" with
  | some { scale := .linear l, .. } => approx l.codomain.2 100
  | _ => false

/-! ## Legends -/

-- legends for colors and sizes only, unless another channel has legend options; they are
-- stacked in columns of two, so a third one goes to a second column, at the right
#guard
  let p := plot! (Plot.of legendData #[("x", { field := "a" }), ("color", { field := "k" }),
    ("size", { field := "s" }), ("opacity", { field := "s" })])
  ((leaves (generatelegends p.spec)).filterMap (·.get? Legend)).map (·.title) == ["k", "s"]
#guard
  let p := plot! (Plot.of legendData #[("color", { field := "k" }), ("size", { field := "s" }),
    ("opacity", { field := "s", legend := some { title := some "o" } })])
  let ls := (leaves (generatelegends p.spec)).filterMap (·.get? Legend)
  let boxes := (leavesPlaced (generatelegends p.spec)).map bounding_box_𝕋
  ls.map (·.title) == ["k", "s", "o"] && boxes.size == 3 &&
    -- the first two in a column, left-aligned, the third at the right
    approx boxes[0]!.lower.x boxes[1]!.lower.x && boxes[1]!.upper.y < boxes[0]!.lower.y &&
    boxes[2]!.lower.x > boxes[0]!.upper.x

/-! ## Scatter plots -/

def scaled (rows : Array (String × DataTable.Column)) : DataTable := .ofColumns! rows

-- each row draws the mark at `(x, y)`, scaled by `size`, filled with `color`, at opacity 0.6
#guard
  let d := scaled #[("x", .of #[1.0, 5.0]), ("y", .of #[2.0, 6.0]), ("size", .of #[2.0, 3.0]),
    ("color", .of #["#FF0000", "#0000FF"])]
  let ps := flat ((GraphicExpression.scatter (Prim.circle 1 : Mark)).eval d)
  ps.size == 2 && gapprox ps[0]!.geom (.circle 2 ![1, 2]) && gapprox ps[1]!.geom (.circle 3 ![5, 6]) &&
    ps[0]!.style.fill_color == some (.rgb 1 0 0) && ps[1]!.style.opacity == some 0.6
-- an absent channel gets its default: position 0, scale 1, no fill (the mark's own style)
#guard
  let ps := flat ((GraphicExpression.scatter (Prim.circle 1 : Mark)).eval (scaled #[("x", .of #[4.0])]))
  ps.size == 1 && gapprox ps[0]!.geom (.circle 1 ![4, 0]) && ps[0]!.style.fill_color.isNone
-- a mark with its own fill keeps it
#guard
  let m : 𝕋 Mark := ({ fill_color := some (.rgb 1 1 1) } : Style) * (Prim.circle 1 : Mark)
  let ps := flat ((GraphicExpression.scatter m).eval (scaled #[("color", .of #["#FF0000"])]))
  ps[0]!.style.fill_color == some (.rgb 1 1 1)
-- a row where a channel is missing is not drawn
#guard
  let d := scaled #[("x", .of #[some 1.0, none, some 3.0]), ("y", .of #[1.0, 2.0, 3.0])]
  (flat ((GraphicExpression.scatter (Prim.circle 1 : Mark)).eval d)).size == 2
-- a diagram wrapped in a mark is scattered whole, under the scatter's style, so the white
-- circle stays white and the square takes the color. Unwrapped, it is taken apart (`ofTree`):
-- each part is scattered, and the outer style of the white circle overrides the scatter's
-- (`▷`); the square, with no style of its own, takes the color.
#guard
  let d : 𝕋 Mark := ({ fill_color := some (.rgb 1 1 1) } : Style) * (Prim.circle 1 : Mark) +
    (Prim.square 1 : Mark)
  let rows := scaled #[("x", .of #[1.0, 2.0]), ("color", .of #["#FF0000", "#00FF00"])]
  let whole := flat ((GraphicExpression.ofMark (Mark.mk d)) rows)
  let apart := flat ((GraphicExpression.ofTree d) rows)
  let white := some (Color.rgb 1 1 1)
  whole.size == 4 && apart.size == 4 &&
    whole[0]!.style.fill_color == white && whole[1]!.style.fill_color == some (.rgb 1 0 0) &&
    apart[0]!.style.fill_color == white && apart[1]!.style.fill_color == white &&
    apart[2]!.style.fill_color == some (.rgb 1 0 0) && apart[3]!.style.fill_color == some (.rgb 0 1 0)

/-! ## Line plots -/

-- a line becomes a line plot: one line per color, of width 2, through the rows in order
#guard
  let d := scaled #[("x", .of #[0.0, 1.0, 2.0, 3.0]), ("y", .of #[0.0, 1.0, 0.0, 1.0]),
    ("color", .of #["#FF0000", "#FF0000", "#0000FF", "#0000FF"])]
  let ps := flat ((GraphicExpression.ofMark (Prim.mk (.polyline #[]) {})) d)
  ps.size == 2 && gapprox ps[0]!.geom (.polyline #[![0, 0], ![1, 1]]) &&
    ps[1]!.style.stroke_color == some (.rgb 0 0 1) && ps[1]!.style.stroke_width == some (.px 2)
-- without colors: one blue line
#guard
  let d := scaled #[("x", .of #[0.0, 1.0, 2.0]), ("y", .of #[0.0, 1.0, 0.0])]
  let ps := flat ((GraphicExpression.ofMark (Prim.mk (.polyline #[]) {})) d)
  ps.size == 1 && ps[0]!.style.stroke_color == some (.rgb 0 0 1)

/-! ## `▷` -/

-- `h ▷ d` puts `h`'s style over the outer style of `d`; `h * d` keeps `d`'s
#guard
  let red : Style := { fill_color := some (.rgb 1 0 0) }
  let d : 𝕋 Mark := ({ fill_color := some (.rgb 0 0 1) } : Style) * (Prim.circle 1 : Mark)
  let h : ℍ := ⟨red, translate ![1, 0]⟩
  (flat (h ▷ d))[0]!.style.fill_color == some (.rgb 1 0 0) &&
    (flat (h * d))[0]!.style.fill_color == some (.rgb 0 0 1) &&
    gapprox (flat (h ▷ d))[0]!.geom (.circle 1 ![1, 0])

/-! ## `plot` of columns given by their values (`plot(x = [...], y = [...])`) -/

-- each channel gets a column of its name, which is its field
#guard match plot #[("x", .of #[1.0, 2.0, 3.0]), ("y", .of #[3.0, 1.0, 2.0])] with
  | .ok p => p.data.columnNames == #["x", "y"] &&
      (p.encodings.map fun (c, e) => (c, e.field)) == #[("x", "x"), ("y", "y")]
  | .error _ => false
-- columns of different lengths
#guard (plot #[("x", .of #[1.0, 2.0]), ("y", .of #[1.0])]).toOption.isNone

/-! ## `plot` of data, with channels that are not columns of it (`plot(data; x = …)`) -/

/-- The data of the plot, and the field of each channel. -/
def fieldsOf (p : Except String Plot) : Option (Array String × Array (String × String)) :=
  p.toOption.map fun p => (p.data.columnNames, p.encodings.map fun (c, e) => (c, e.field))

-- a column of values and a function of the rows are added to the data, named after their
-- channel, with `_` in front when the data has a column of that name
#guard fieldsOf (plot #[("x", "a"), ("y", .row fun r => r.getFloatD 0 "a" * 2),
    ("b", .of #[1.0, 1, 2, 2])] data) ==
  some (#["a", "b", "k", "y", "_b"], #[("x", "a"), ("y", "y"), ("b", "_b")])
-- the function sees the columns added before it
#guard match plot #[("x", .of #[5.0, 6, 7, 8]), ("y", .row fun r => r.getFloatD 0 "x" + 1)] data with
  | .ok p => (p.data.column? "y") == some (.of #[6.0, 7, 8, 9])
  | .error _ => false
-- a second name taken fails (`hconcat` of Julia throws)
#guard (plot #[("x", .of #[1.0, 2, 3, 4])]
  (DataTable.ofColumns! #[("x", .of #[0.0, 0, 0, 0]), ("_x", .of #[0.0, 0, 0, 0])])).toOption.isNone
-- so do a column of the wrong length and a function giving values of different types
#guard (plot #[("x", "a"), ("y", .of #[1.0, 2])] data).toOption.isNone
def mixed : FieldSource :=
  .computed fun _ => DataTable.Column.ofValues #[some (.float 1), some (.string "p"), none, none]
#guard (plot #[("x", "a"), ("y", mixed)] data).toOption.isNone
-- the options of a channel hold whatever their order, unlike Julia, which drops `datatype`
-- in `x = (datatype = :n, value = [...])` with data, and fails without data
#guard match plot #[("x", { datatype := some .nominal, source := .of #[3.0, 1, 2, 4] })] data with
  | .ok p => (p.encodings.find? (·.1 == "x")).map (·.2.datatype) == some .nominal
  | .error _ => false

/-! ## `getscale` -/

-- the scale of a channel, applied to a value of its field (`getscale(plt, :x)(a)`); none for a
-- channel the plot does not encode
#guard ((p₀.getscale "x").bind fun s => (s (.float 1)).bind Encodings.number?) ==
  ((p₀.scaledData.toOption.bind (·.get? 0 "x")).bind Encodings.number?)
#guard (p₀.getscale "angle").isNone

/-! ## `replot` and `context` -/

/-- A plot of `b` against `a` with no color. -/
def p₁ : Plot := plot! (Plot.of data #[("x", { field := "a" }), ("y", { field := "b" })])

-- `replot(plt1, plt2)`: both plots, the second with the encodings of both (its own win) and no
-- guides
#guard
  let ms := leaves (Plot.replot p₁ p₀)
  let p₂ := ms[1]? |>.bind (·.get? Plot)
  ms.map (·.typeName) == [``Marks.Plot, ``Marks.Plot] &&
    (p₂.map fun p => (p.encodings.map (·.1), leafNames p.spec.ζ)) ==
      some (#["x", "y", "color"], [])
-- the encodings of the first plot that the second lacks are kept
#guard
  let ms := leaves (Plot.replot p₀ p₁)
  ((ms[1]? |>.bind (·.get? Plot)).map fun p => p.encodings.map (·.1)) ==
    some #["color", "x", "y"]
-- `∘` is `replot`
section
open Plot
#guard leafNames (p₀ ∘ p₁) == leafNames (Plot.replot p₀ p₁)
end

-- `context(plt, data, var, enc)`: the column `var`, where the scale of `enc` puts it
#guard
  let xs := (p₀.context data "a" "x").map (·.bind Encodings.number?)
  xs == (Array.range 4).map fun i =>
    (p₀.scaledData.toOption.bind (·.get? i "x")).bind Encodings.number?
-- `plt(data, var, enc)`
#guard p₀ data "b" "y" == p₀.context data "b" "y"
-- missing for a column that is not there or a channel the plot does not encode
#guard p₀.context data "z" "x" == Array.replicate 4 none
#guard p₀.context data "a" "angle" == Array.replicate 4 none
-- `context(plt, data, var)`: every channel whose field is `var`
#guard (p₀.contextAll data "a").map (·.1) == #["x"]
#guard (p₀.contextAll data "z").isEmpty
