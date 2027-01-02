/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.GraphicExpression
import Vizagrams.Encoding
import Vizagrams.Envelope
import Vizagrams.Marks.Hist
import Vizagrams.Marks.Area
import Vizagrams.Marks.BoxPlot
import Vizagrams.Marks.Pizza

/-!
# Graphics of a scaled dataset

Port of `encoding/encoding.jl` of Vizagrams.jl: the graphic expressions that a plot uses when
its graphic is given as a mark (thesis §5.4, Code 5.10).

A plot draws its *scaled* dataset (`Encodings.scaleData`): one column per channel, named after
the channel (`x`, `y`, `color`, `size`, …), holding positions, sizes and colors. The graphic
expressions here read those columns by name:

- `scatter mark` draws `mark` once per row, moved to `(x, y)`, turned by `θ`, scaled by `size`
  and filled with `color`, at opacity 0.6;
- `lineplot` draws a line through the points `(x, y)`, one line per color;
- `bars b` draws a bar like `b` per row, from `0` up to `y` at `x`, with the bars of the same
  `x` stacked by color;
- `hist` draws the histogram of the columns `x` and `y`;
- `areas` draws an area through the points `(x, y)` of each color;
- `boxplots` draws a box plot of `y` for each value of `x`;
- `pizzas` draws a pie chart of `angle`;
- `polygons` draws a polygon through the points `(x, y)` of each color.

A mark given as the graphic of a plot is turned into a graphic expression by `ofTree`, as
Julia's `GraphicExpression(mark)` does: a line becomes a line plot, a `Bar` a bar chart, a
`Hist` a histogram, an `Area` an area chart, a `BoxPlot` box plots, a `Pizza` a pie chart,
a polygon a polygon per color, any other mark a scatter plot, and a tree is taken apart (`a + b` gives the sum of the graphics of `a` and `b`; `h * t`
gives `h ▷` the graphic of `t`). A diagram used whole as the mark of a scatter is wrapped in
`Mark.mk` first (Code 5.11, `graphic = Mark(d)`).

| Vizagrams.jl | Lean |
|---|---|
| `scatter(; x, y, θ, s, color, opacity, mark, style)` | `scatter mark x y θ s color opacity style` |
| `lineplot(; x, y, detail, orderby, style, expr)` | `lineplot x y detail orderby style expr` |
| `GraphicExpression(bar::Bar)` | `bars bar` |
| `GraphicExpression(hist::Hist)` | `hist` |
| `GraphicExpression(area::Area)` | `areas area` |
| `GraphicExpression(box::BoxPlot)` | `boxplots` |
| `GraphicExpression(p::Pizza)` | `pizzas p` |
| `GraphicExpression(p::Polygon)` | `polygons` |
| `GraphicExpression(mark)` | `GraphicExpression.ofTree t`, `ofMark m` |
| `h ▷ d`, `h ▷ Σ` | `h ▷ d`, `h ▷ Σ` |
| `mark + Σ`, `Σ + mark` | `mark + Σ`, `Σ + mark` |

Differences from Vizagrams.jl (see `DEVIATIONS.md`): a row in which a channel present in the
data is missing is not drawn.
-/

open GraphicalMark FreeMonad LinearAlgebra GraphicalPrimitive
open DataTable (Value)
open Sty (Style Color)

namespace GraphicalMark

/-- `h ▷ d` applies `h` to `d` so that the style of `h` overrides the outer style of each
part of `d` (`▷` of `trees/operations.jl`): an action of `d` takes `h`'s style over its own
and `h`'s transformation after its own, a composition passes `h` to both sides, and a leaf
gets `h` as it is. `h * d` instead keeps the styles of `d`. -/
def ℍ.override (h : ℍ) : 𝕋 Mark → 𝕋 Mark
  | .liftBind (.act h') k => .act ⟨h'.s ++ h.s, h.g ∘ₜ h'.g⟩ (k (0 : Fin 1))
  | .liftBind .comp k => .comp (ℍ.override h (k (0 : Fin 2))) (ℍ.override h (k (1 : Fin 2)))
  | .pure m => .act h (.pure m)

@[inherit_doc ℍ.override]
infixr:75 " ▷ " => ℍ.override

end GraphicalMark

namespace GraphicExpression

/-- `h ▷ Σ` overrides the style of the drawing of each piece with `h` (`▷` of Julia). -/
def override (h : ℍ) (ge : GraphicExpression DataTable) : GraphicExpression DataTable :=
  { ge with expr := fun d => h ▷ ge.expr d }

@[inherit_doc GraphicExpression.override]
infixr:75 " ▷ " => GraphicExpression.override

/-- What a row gives for a channel: the default when the data has no such column, the value
when it has one, and `none` when the value is missing (the row is then not drawn). -/
private def channel {α : Type} (row : DataTable) (name : String) (read : Value → Option α)
    (default : α) : Option α :=
  if row.hasColumn name then (row.get? 0 name).bind read else some default

/-- The scatter plot of `mark` (`scatter` of Julia): for each row of the scaled data,

```
S(fill = color, opacity = opacity) * style * T(x, y) * R(θ) * U(size) * mark
```

A channel the data does not have gets Julia's default: position 0, angle 0, scale 1, and no
fill, so that the mark keeps its own. The style of the scatter goes outside the mark's own
style, so a mark with its own fill keeps it, as in Julia. A row where a channel is missing
is not drawn. -/
def scatter (mark : 𝕋 Mark := (Prim.circle 3 : Mark)) (x : String := "x") (y : String := "y")
    (θ : String := "θ") (s : String := "size") (color : String := "color")
    (opacity : Float := 0.6) (style : Style := {}) : GraphicExpression DataTable :=
  ∑ fun row =>
    let fill := if row.hasColumn color then
        ((row.get? 0 color).bind Value.toString? |>.bind Color.of_hex?).map some
      else some none
    match channel row x Encodings.number? 0, channel row y Encodings.number? 0,
        channel row θ Encodings.number? 0, channel row s Encodings.number? 1, fill with
    | some px, some py, some a, some u, some c =>
      ({ fill_color := c, opacity := some opacity } : Style) *
        (style * (translate ![px, py] * (rotate a * (LinearAlgebra.scale u * mark))))
    | _, _, _, _, _ => NilD

/-- The points `(x, y)` of the rows, in their order (`data.x ⊗ data.y`); rows with a missing
coordinate are left out. -/
def points (x : String := "x") (y : String := "y") (d : DataTable) : Array Vec2 :=
  (List.range d.nrows).toArray.filterMap fun i =>
    match (d.get? i x).bind Encodings.number?, (d.get? i y).bind Encodings.number? with
    | some px, some py => some ![px, py]
    | _, _ => none

/-- The line through the points `(x, y)` of the rows, in their order (`Line(data.x, data.y)`);
rows with a missing coordinate are left out. -/
def line (x : String := "x") (y : String := "y") (d : DataTable) : 𝕋 Mark :=
  (Prim.polyline (points x y d) : Mark)

/-- Blue (`:blue`), the stroke of a line plot without colors. -/
def blue : Color := .rgb 0 0 1

/-- The line plot (`lineplot` of Julia), drawing each group with `expr` (a line through the
points by default):

- `detail := none`: a single blue line through all the rows;
- `detail := some "color"` (the default): a line per color, of width 2, stroked with it;
- `detail := some c`: a blue line of width 2 per value of column `c` (one line through all
  the rows if there is no such column).

`orderby` sorts the rows first. -/
def lineplot (x : String := "x") (y : String := "y") (detail : Option String := some "color")
    (orderby : Option String := none) (style : Style := {})
    (expr : DataTable → 𝕋 Mark := line x y) : GraphicExpression DataTable :=
  match detail with
  | none => ofFn fun d => ({ stroke_color := some blue } : Style) * (style * expr d)
  | some "color" => ∑ (i := some "color") (orderby := orderby) fun rows =>
      let c := (rows.get? 0 "color").bind Value.toString? |>.bind Color.of_hex?
      ({ stroke_color := c, stroke_width := some (.px 2) } : Style) * (style * expr rows)
  | some c => ∑ (i := some c) (orderby := orderby) (groupAll := true) fun rows =>
      ({ stroke_color := some blue, stroke_width := some (.px 2) } : Style) * (style * expr rows)

/-- The bar chart of `b` (`GraphicExpression(::Bar)` of Julia): for each row, `b` with height
`y` and the middle of its base at `(x, 0)`, filled with `color` if the data has colors. The
bars of the same `x` are stacked (`↑`), one color on top of the other, and the stacks are
composed (`+`):

```
∑ (i := "x") (∑ (i := "color") (op := ↑) (orderby := "color") (∑ bar))
```

Julia sorts the colors in ascending order and its `∑` combines them in reverse, so the first
color is on top. Here `∑` combines them in order (DEVIATIONS.md, "`∑` combines the pieces in
the order of the data"), so they are sorted in descending order to stack them as Julia does.
A row where `x`, `y` or the color is missing is not drawn. -/
def bars (b : Marks.Bar := {}) : GraphicExpression DataTable :=
  let bar : DataTable → 𝕋 Mark := fun row =>
    let fill := if row.hasColumn "color" then
        ((row.get? 0 "color").bind Value.toString? |>.bind Color.of_hex?).map some
      else some none
    match (row.get? 0 "x").bind Encodings.number?, (row.get? 0 "y").bind Encodings.number?,
        fill with
    | some x, some y, some c =>
      let m : 𝕋 Mark := (({ b with h := y, c := ![x, 0] } : Marks.Bar) : Mark)
      match c with
      | some c => ({ fill_color := some c } : Style) * m
      | none => m
    | _, _, _ => NilD
  ∑ (i := some "x")
    (∑ (i := some "color") (op := (· ↑ ·)) (orderby := some "color") (descend := true)
      (groupAll := true) (∑ bar))

/-- The histogram of the columns `x` and `y` of the scaled data (`GraphicExpression(::Hist)`
of Julia): `Hist` with `xs` and `ys` taken from them, leaving out the rows where either is
missing. As in Julia, the parameters of the `Hist` given as the graphic are not used. -/
def hist : GraphicExpression DataTable := ofFn fun d =>
  let pts := (List.range d.nrows).toArray.filterMap fun i =>
    match (d.get? i "x").bind Encodings.number?, (d.get? i "y").bind Encodings.number? with
    | some x, some y => some (x, y)
    | _, _ => none
  (({ xs := pts.map (·.1), ys := pts.map (·.2) } : Marks.Hist) : Mark)

/-- The area chart of `a` (`GraphicExpression(::Area)` of Julia): a line plot (`lineplot`)
that draws, for each color, `a` through the points `(x, y)` of its rows, with its fill and
its line in that color. Without a color column, Julia fails; here the whole data is one
area, with the colors of `a` (`lineplot (detail := none)`). -/
def areas (a : Marks.Area := {}) : GraphicExpression DataTable :=
  let expr (d : DataTable) : 𝕋 Mark :=
    let c := (d.get? 0 "color").bind Value.toString? |>.bind Color.of_hex?
    (({ a with
        pts := points "x" "y" d
        areastyle := a.areastyle ++ { fill_color := c }
        linestyle := a.linestyle ++ { stroke_color := c } } : Marks.Area) : Mark)
  ofFn fun d =>
    if d.hasColumn "color" then (lineplot (expr := expr)).eval d
    else (lineplot (detail := none) (expr := expr)).eval d

/-- The box plots of the columns `y` by `x` (`GraphicExpression(::BoxPlot)` of Julia): for
each value of `x`, a `BoxPlot` 40 wide of the values of `y` at that `x`, moved to `(x, 0)`
and filled with the color of its first row. As in Julia, the parameters of the `BoxPlot`
given are not used. Without a color column, Julia fails; here the boxes keep their own fill.
Rows where `y` is missing are left out. -/
def boxplots : GraphicExpression DataTable :=
  ∑ (i := some "x") fun rows =>
    let ys := (List.range rows.nrows).toArray.filterMap fun i =>
      (rows.get? i "y").bind Encodings.number?
    match (rows.get? 0 "x").bind Encodings.number? with
    | none => NilD
    | some x =>
      let box : 𝕋 Mark := translate ![x, 0] *
        ((({ data := ys, box_width := 40 } : Marks.BoxPlot) : Mark) : 𝕋 Mark)
      match (rows.get? 0 "color").bind Value.toString? |>.bind Color.of_hex? with
      | some c => ({ fill_color := some c } : Style) * box
      | none => box

/-- The pie chart of the column `angle` (`GraphicExpression(::Pizza)` of Julia): a single
`Pizza` of all the rows, a slice per row, with the angles of `angle`, the outer radii of `r`,
the inner radii of `rminor` and the colors of `color`. A column the data does not have gives
the radii of `p`, and steelblue slices; `p.angleinit` is kept. Rows where `angle` is
missing are left out. -/
def pizzas (p : Marks.Pizza := {}) : GraphicExpression DataTable := ofFn fun d =>
  let rows := (List.range d.nrows).toArray.filter fun i =>
    ((d.get? i "angle").bind Encodings.number?).isSome
  let col (c : String) (default : Array Float) : Array Float :=
    if d.hasColumn c then rows.map fun i => ((d.get? i c).bind Encodings.number?).getD 0
    else default
  let colors := if d.hasColumn "color" then
      rows.map fun i => ((d.get? i "color").bind Value.toString? |>.bind Color.of_hex?).getD
        Marks.steelblue
    else rows.map fun _ => Marks.steelblue
  (({ angles := col "angle" #[], colors, rmajor := col "r" p.rmajor,
      rminor := col "rminor" p.rminor, angleinit := p.angleinit } : Marks.Pizza) : Mark)

/-- The polygons of the points `(x, y)` (`GraphicExpression(::Polygon)` of Julia): a polygon
per color through the points of its rows, in their order, filled with the color at opacity
0.2 and stroked with it; steelblue without a color column. Julia gives the whole color
column of the group as the fill and the stroke, which is not a valid SVG color; here it is the
color of the first row (`DEVIATIONS.md`, "Polygons"). -/
def polygons : GraphicExpression DataTable :=
  ∑ (i := some "color") (groupAll := true) fun rows =>
    let c := if rows.hasColumn "color" then
        ((rows.get? 0 "color").bind Value.toString? |>.bind Color.of_hex?).getD Marks.steelblue
      else Marks.steelblue
    ({ fill_opacity := some 0.2, stroke_color := some c, fill_color := some c } : Style) *
      (Prim.polygon (points "x" "y" rows) : Mark)

/-- The graphic of a mark (`GraphicExpression(mark)` of Julia): a line (a polyline primitive)
gives a line plot, a line per color if the data has colors, per `detail` if it has that
column, or one line; a `Bar` gives a bar chart (`bars`); a `Hist` a histogram (`hist`); an
`Area` an area chart (`areas`); a `BoxPlot` box plots (`boxplots`); a `Pizza` a pie chart
(`pizzas`); a polygon (a polygon primitive) a polygon per color (`polygons`); any other mark
gives the scatter plot of the mark. -/
def ofMark (m : Mark) : GraphicExpression DataTable :=
  if let some a := m.get? Marks.Area then areas a else
  if (m.get? Marks.BoxPlot).isSome then boxplots else
  if let some p := m.get? Marks.Pizza then pizzas p else
  match m.get? Prim, m.get? Marks.Bar, m.get? Marks.Hist with
  | some { geom := .polygon _, .. }, _, _ => polygons
  | some { geom := .polyline _, .. }, _, _ => ofFn fun d =>
    if d.hasColumn "color" then (lineplot).eval d
    else if d.hasColumn "detail" then (lineplot (detail := some "detail")).eval d
    else (lineplot (detail := none)).eval d
  | _, some b, _ => bars b
  | _, _, some _ => hist
  | _, _, _ => scatter (.pure m)

/-- The graphic of a tree of marks (`GraphicExpression(::𝕋{Mark})` of Julia), taken apart:
`a + b` gives the sum of the graphics of `a` and `b`, `h * t` gives `h ▷` the graphic of `t`,
and a mark gives `ofMark`. -/
def ofTree : 𝕋 Mark → GraphicExpression DataTable
  | .pure m => ofMark m
  | .liftBind .comp k => ofTree (k (0 : Fin 2)) + ofTree (k (1 : Fin 2))
  | .liftBind (.act h) k => h ▷ ofTree (k (0 : Fin 1))

instance : Coe Mark (GraphicExpression DataTable) := ⟨ofMark⟩
instance : Coe (𝕋 Mark) (GraphicExpression DataTable) := ⟨ofTree⟩

/-- `t + Σ` is `ofTree t + Σ`: the mark becomes a scatter plot (Julia's `mark + Σ`). -/
instance : HAdd (𝕋 Mark) (GraphicExpression DataTable) (GraphicExpression DataTable) where
  hAdd t ge := ofTree t + ge

/-- `Σ + t` is `Σ + ofTree t`. -/
instance : HAdd (GraphicExpression DataTable) (𝕋 Mark) (GraphicExpression DataTable) where
  hAdd ge t := ge + ofTree t

end GraphicExpression
