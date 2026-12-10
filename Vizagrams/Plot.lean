/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Legend
import Vizagrams.Graphics
import Vizagrams.Marks.Frame
import Vizagrams.Marks.Grid

/-!
# Specifications and plots

Port of `marks/spec.jl`, `marks/plot.jl`, `marks/legends.jl` and
`cartesian_axes_grid_config` (`axes/inferaxis.jl`) of Vizagrams.jl (thesis §4.7.3, §5.4).

A plot is a mark (thesis Code 5.9):

```
Plot(config = (…), encodings = (channel = (field, scale, …), …), graphic = (…))
```

- the *config* holds what the guides need: the title, the figure size, the options of the
  axes, grids and legends;
- the *encodings* map channels to fields of the data, through scales (`Encodings`);
- the *graphic* is a graphic expression, which draws the scaled data.

`Spec` holds the config and the encodings, and is a mark too: its ζ draws the guides, a
background frame, the grids and axes, the title above them and the legends at their right.
`Plot` adds the data and the graphic. Its ζ is the specification plus the graphic of the
scaled data (§4.7.3: `Graphic Expression ∘ Scale(Data, Encodings)`):

```
ζ(plot) = spec + graphic(scaleData(data, encodings))
```

Since a plot is a mark, plots compose with other diagrams (Code 5.12), and their guides are
nodes of the tree (`XAxis`, `YAxis`, `Grid`, `Legend`, `Title`), found by type.

| Vizagrams.jl | Lean |
|---|---|
| `Plot(; data, encodings, config, graphic, x = (field = :a,), …)` | `Plot.of data #[("x", { field := "a" }), …] graphic config` |
| `plot(x = [...], y = [...])` | `plot #[("x", .of xs), ("y", .of ys)] (graphic := g) (config := c)` |
| `plot(data; x = :a, y = row -> …, color = [...])` | `plot #[("x", "a"), ("y", .row fun r => …), ("color", .of cs)] data` |
| `x = (value = [...], datatype = :n)`, `x = (field = :a, datatype = :n)` | `("x", { source := .of xs, datatype := some .n })`, `("x", { source := "a", datatype := some .n })` |
| `Plot(data, spec, graphic)` | `{ data, spec, graphic : Plot }` |
| `Spec(; data, encodings, config, …)` | `Spec.of data channels config` |
| `config = (title, figsize, xaxis = (…), yaxis = (…), xgrid = (…), …)` | `Config` |
| `config = (coordinate = nothing,)` | `{ coordinate := some .noAxes }` |
| `config = (coordinate = :polar, raxis = (angle, tickvalues, ticktexts, mark), rgrid = (mark = m,), …)` | `{ coordinate := some .polar, raxis := { angle, … }, rgrid := some m, … }` |
| `config = (xaxis = mark,)`, `(xgrid = mark,)`, `(legends = mark,)`, … | `{ xaxis := { mark := some m } }`, `{ legends := some m }`, … |
| `color = (field = :a, legend = (title, fmark, flag, n, pad))` | `("color", { field := "a", legend := some { title, fmark, flag, n, pad } })` |
| `generatelegends(spec)` | `generatelegends spec` |
| `scaledata(plt)`, `graphic(plt)` | `plt.scaledData`, `plt.graphicTree` |
| `replot(plt1, plt2)`, `plt1 ∘ plt2` | `Plot.replot plt1 plt2`, `plt1 ∘ plt2` (`open Marks.Plot`) |
| `context(plt, data, var, enc)`, `plt(data, var, enc)` | `plt.context data var enc`, `plt data var enc` |
| `context(plt, data, var)`, `plt(data, var)` | `plt.contextAll data var` |
| `getscale(plt, :angle)`, `getscale(spec, :angle)` | `plt.getscale "angle"`, `spec.getscale "angle"` (an `Option`) |
| `IdScale()` | `Scale.identity` |
| `getmark(XAxis, plt)`, `replacemark(Frame, m, plt)`, … | `getmark XAxis plt`, `replacemark Frame m plt`, … (`Vizagrams/TreeManipulation.lean`) |

A plot is cartesian when it has an `x` encoding, unless `config.coordinate` says otherwise;
polar plots (`coordinate := some .polar`) use the `r` and `angle` encodings, and their scaled
data gets the columns `x` and `y` of the points. See `DEVIATIONS.md`, "Plot configuration" and
"Polar plots".
-/

open GraphicalMark FreeMonad LinearAlgebra GraphicalPrimitive Encodings Envelope
open DataTable (Value)
open Sty (Style Color)

namespace Plots

export Encodings (Coordinate)

/-- The options of an axis (`config.xaxis`, `config.yaxis`). The defaults are those of a plot,
not of the axis marks: 5 ticks, a 1 × 4 tick for the x axis and 4 × 1 for the y axis, an axis
as long as the figure, the field as title, and a y title turned by π/2. -/
structure AxisConfig where
  title : Option String := none
  /-- A mark that replaces the title (`config.xaxis.title = mark` in Vizagrams.jl). -/
  titlemark : Option (𝕋 Mark) := none
  titleangle : Option Float := none
  tickvalues : Option (Array Value) := none
  ticktexts : Option (Array String) := none
  nticks : Nat := 5
  ticktextangle : Float := 0
  axislength : Option Float := none
  axis_style : Style := {}
  axisarrow : Option (𝕋 Mark) := none
  tickmark : Option (𝕋 Mark) := none
  /-- A mark that replaces the axis (`config.xaxis = mark`). -/
  mark : Option (𝕋 Mark) := none
deriving Inhabited

/-- The options of the radius axis of a polar plot (`config.raxis`). By default the ticks are
5 values evenly spaced over the domain of the scale of `r` (its categories for a categorical
scale), and the axis points up (`angle = π / 2`). -/
structure RAxisConfig where
  angle : Float := π / 2
  tickvalues : Option (Array Value) := none
  ticktexts : Option (Array String) := none
  /-- A mark that replaces the axis (`config.raxis.mark`). -/
  mark : Option (𝕋 Mark) := none
deriving Inhabited

/-- The options of a grid (`config.xgrid`, `config.ygrid`). -/
structure GridConfig where
  /-- The style of the lines (by default the `Grid`'s, dotted grey). -/
  style : Option Style := none
  /-- A mark that replaces the grid (`config.xgrid = mark`). -/
  mark : Option (𝕋 Mark) := none
deriving Inhabited

/-- The configuration of a plot (Julia's `config`, a free nested named tuple there). -/
structure Config where
  /-- The title, in Helvetica 13 above the plot. -/
  title : String := ""
  /-- A mark that replaces the title. -/
  titlemark : Option (𝕋 Mark) := none
  figsize : Nat × Nat := (300, 200)
  /-- Cartesian if there is an `x` encoding (`Plot.of` and `Spec.of` set it). -/
  coordinate : Option Coordinate := none
  xaxis : AxisConfig := {}
  yaxis : AxisConfig := {}
  xgrid : GridConfig := {}
  ygrid : GridConfig := {}
  /-- The radius axis of a polar plot. -/
  raxis : RAxisConfig := {}
  /-- Marks that replace the angle axis, the circles of the radius grid and the lines of the
  angle grid of a polar plot (`config.angleaxis.mark`, `config.rgrid.mark`,
  `config.anglegrid.mark`). -/
  angleaxis : Option (𝕋 Mark) := none
  rgrid : Option (𝕋 Mark) := none
  anglegrid : Option (𝕋 Mark) := none
  /-- Marks that replace both axes, or both grids. -/
  axes : Option (𝕋 Mark) := none
  grid : Option (𝕋 Mark) := none
  /-- The frame (a `Frame` of the figure size for cartesian plots), and its style. -/
  frame : Option (𝕋 Mark) := none
  frame_style : Style := {}
  /-- A mark that replaces the background (the frame, drawn below everything else). -/
  background : Option (𝕋 Mark) := none
  /-- A mark that replaces the legends, placed as they are. -/
  legends : Option (𝕋 Mark) := none
  /-- Where the generated legends go (by default at the right of the plot, 20 apart, with
  their tops aligned). -/
  legends_transform : Option Mat2Vec2 := none
  /-- A mark that replaces all the guides (`config.guide`). -/
  guide : Option (𝕋 Mark) := none
deriving Inhabited

end Plots

open Plots

namespace Marks

/-- The specification of a plot (`Spec` of Julia, after Vega-Lite's unit specification): its
configuration and its encodings, inferred. Its ζ draws the guides. -/
structure Spec where
  config : Config := {}
  encodings : Array (String × Encoding) := #[]
deriving TypeName, Inhabited

/-- The encoding of `channel`, if any. -/
def Spec.encoding? (s : Spec) (channel : String) : Option Encoding :=
  (s.encodings.find? (·.1 == channel)).map (·.2)

/-- The scale of `channel` (`getscale(spec, channel)`), if the specification encodes it. -/
def Spec.getscale (s : Spec) (channel : String := "x") : Option Scale :=
  (s.encoding? channel).map (·.scale)

/-- The default style of the grid lines (`S(:opacity => 0.6, :stroke => :grey,
:strokeDasharray => 2, :strokeWidth => 0.8)`), the `Grid`'s. -/
private def gridStyle : Style := ({} : Grid).style

/-- The axes and the grids of a cartesian plot (`cartesian_axes_grid_config`): an `XAxis`
mark (in `axis_style`) and vertical grid lines at its ticks for the `x` encoding, a `YAxis`
and horizontal grid lines for `y`; each can be replaced by a mark. -/
def cartesianAxesGrid (c : Config) (encodings : Array (String × Encoding)) :
    𝕋 Mark × 𝕋 Mark :=
  let (w, h) := (Float.ofNat c.figsize.1, Float.ofNat c.figsize.2)
  let enc (ch : String) := (encodings.find? (·.1 == ch)).map (·.2)
  let axis (a : AxisConfig) (e : Encoding) : XAxis :=
    { scale := e.scale, title := a.title.getD e.field, titlemark := a.titlemark,
      nticks := a.nticks,
      tickvalues := a.tickvalues, ticktexts := a.ticktexts, ticktextangle := a.ticktextangle,
      axisarrow := a.axisarrow }
  let ticks (a : AxisConfig) (e : Encoding) : Array Float :=
    (Axes.get_tickvalues e.scale a.nticks a.tickvalues a.ticktexts).1.filterMap
      (Axes.position e.scale)
  let (xaxis, xgrid) : 𝕋 Mark × 𝕋 Mark := match enc "x" with
    | none => (NilD, NilD)
    | some e =>
      let a := c.xaxis
      let m : XAxis := { axis a e with
        titleangle := a.titleangle.getD 0, axislength := some (a.axislength.getD w),
        tickmark := some (a.tickmark.getD (Prim.rect 4 1 : Mark)) }
      let g : Grid := { positions := (ticks a e).map (![·, 0]), l := h, angle := π / 2,
                        style := c.xgrid.style.getD gridStyle }
      (a.axis_style * (m : Mark), (g : Mark))
  let (yaxis, ygrid) : 𝕋 Mark × 𝕋 Mark := match enc "y" with
    | none => (NilD, NilD)
    | some e =>
      let a := c.yaxis
      let m : YAxis := { toXAxis := { axis a e with
        titleangle := a.titleangle.getD (π / 2), axislength := some (a.axislength.getD h),
        tickmark := some (a.tickmark.getD (Prim.rect 1 4 : Mark)) } }
      let g : Grid := { positions := (ticks a e).map (![0, ·]), l := w, angle := 0,
                        style := c.ygrid.style.getD gridStyle }
      (a.axis_style * (m : Mark), (g : Mark))
  let xgrid := c.xgrid.mark.getD xgrid
  let xaxis := c.xaxis.mark.getD xaxis
  let ygrid := c.ygrid.mark.getD ygrid
  let yaxis := c.yaxis.mark.getD yaxis
  (xaxis + yaxis, xgrid + ygrid)

/-- The sum of the diagrams, or the empty diagram. -/
private def sumAll (ds : Array (𝕋 Mark)) : 𝕋 Mark :=
  match ds.toList with
  | [] => NilD
  | d :: ds => ds.foldl (· + ·) d

/-- The axes and the grids of a polar plot (`polar_axes_grid_config`).

- For the `r` encoding: the radius axis (`Axes.inferraxis`) in the direction
  `config.raxis.angle`, with 5 tick values evenly spaced over the domain of its scale (its
  categories for a categorical scale), written by `showoff` unless they are strings; and a
  grey circle (stroke opacity 0.5) at the radius of each tick value.
- For the `angle` encoding: the angle axis (`Axes.inferangleaxis`) on the outer circle of the
  codomain of `r`, with about 5 ticks; and a grey line (stroke opacity 0.3) at each tick,
  from the inner to the outer circle.

Each can be replaced by a mark. Julia fails without an `r` encoding, or with an `angle` one
alone; here the missing parts are empty, and so are the angle axis and grid without `r`. -/
def polarAxesGrid (c : Config) (encodings : Array (String × Encoding)) : 𝕋 Mark × 𝕋 Mark :=
  let enc (ch : String) := (encodings.find? (·.1 == ch)).map (·.2)
  let grey : Color := .rgb (128 / 255) (128 / 255) (128 / 255)
  let (raxis, rgrid) : 𝕋 Mark × 𝕋 Mark := match enc "r" with
    | none => (NilD, NilD)
    | some e =>
      let vs : Array Value := c.raxis.tickvalues.getD <| match e.scale with
        | .linear s => (linspace s.domain.1 s.domain.2 5).map .float
        | .categorical s => s.domain
        | .categoricalTo s => s.domain
        | .categoricalColor s => s.domain
        | _ => #[]
      let texts := c.raxis.ticktexts.getD <| match vs.mapM Value.toString? with
        | some ts => ts
        | none => match vs.mapM number? with
          | some xs => Showoff.showoff xs
          | none => vs.map Axes.julia_string
      let raxis := Axes.inferraxis e.scale (tickvalues := some vs) (ticktexts := some texts)
        (angle := c.raxis.angle)
      let rgrid := sumAll <| vs.filterMap fun v => (Axes.position e.scale v).map fun r =>
        ({ fill_opacity := some 0, stroke_color := some grey, stroke_opacity := some 0.5 } :
          Style) * (Prim.circle r : Mark)
      (raxis, rgrid)
  let (angleaxis, anglegrid) : 𝕋 Mark × 𝕋 Mark :=
    match enc "angle", (enc "r").bind (Axes.codomain_interval ·.scale) with
    | some e, some (rmin, rmax) =>
      let (vs, texts) := Axes.get_tickvalues e.scale 5
      let angleaxis := Axes.inferangleaxis e.scale (tickvalues := some vs)
        (ticktexts := some texts) (radius := rmax)
      let anglegrid := sumAll <| vs.filterMap fun v => (Axes.position e.scale v).map fun a =>
        ({ stroke_color := some grey, stroke_opacity := some 0.3 } : Style) *
          (Prim.polyline #[![rmin * Float.cos a, rmin * Float.sin a],
            ![rmax * Float.cos a, rmax * Float.sin a]] : Mark)
      (angleaxis, anglegrid)
    | _, _ => (NilD, NilD)
  let rgrid := c.rgrid.getD rgrid
  let raxis := c.raxis.mark.getD raxis
  let anglegrid := c.anglegrid.getD anglegrid
  let angleaxis := c.angleaxis.getD angleaxis
  (angleaxis + raxis, rgrid + anglegrid)

/-- The legends of a specification (`generatelegends`), in the order of the encodings: one
for `color` (colored circles) and one for `size` (scaled circles) unless their `flag` is
false, and one for any other channel with legend options. They are stacked in columns of two,
25 apart, left-aligned, and the columns are placed side by side, 25 apart. -/
def generatelegends (spec : Spec) : 𝕋 Mark :=
  let legends : Array Legend := spec.encodings.filterMap fun (k, e) =>
    let lc := e.legend
    let title := (lc.bind (·.title)).getD e.field
    let fmark (d : Value → 𝕋 Mark) := (lc.bind (·.fmark)).getD d
    if !(lc.map (·.flag)).getD true then none
    else if k == "color" then
      some { scale := e.scale, fmark := fmark Legend.color_circle, title }
    else if k == "size" then
      some { scale := e.scale, fmark := fmark Legend.size_circle, title }
    else lc.map fun l =>
      { scale := e.scale, fmark := fmark fun _ => (Prim.circle 1 : Mark), title, n := l.n,
        pad := l.pad }
  let column (ls : List Legend) : 𝕋 Mark :=
    ls.foldr (init := NilD) fun (l : Legend) acc =>
      let s : 𝕋 Mark := 𝕋.pure (Mark.mk l)
      s ↓[25] (aleft s acc * acc)
  let rec columns : List Legend → List (𝕋 Mark)
    | a :: b :: rest => column [a, b] :: columns rest
    | [a] => [column [a]]
    | [] => []
  (columns legends.toList).foldr (init := NilD) fun s acc => s →[25] acc

/-- The title of a plot (`title_config`): the `titlemark`, or the title in Helvetica 13. -/
def Spec.titleMark (c : Config) : 𝕋 Mark :=
  c.titlemark.getD
    ((Title.mk { text := c.title, fontfamily := "Helvetica", fontsize := 13, anchor := .e } :
      Mark) : 𝕋 Mark)

/-- The background of a plot (`frame_background_config`): the frame (a `Frame` of the figure
size for cartesian plots, a transparent rectangle otherwise) in `frame_style`, under
`S(:stroke => 0)`, which only shows where the frame has no stroke of its own. -/
def Spec.background (c : Config) : 𝕋 Mark :=
  let (w, h) := c.figsize
  let frame : 𝕋 Mark := c.frame.getD <|
    if c.coordinate == some .cartesian then ((({ size := (w, h), style := c.frame_style } :
      Frame) : Mark) : 𝕋 Mark)
    else ({ opacity := some 0 } : Style) * (Prim.rect (Float.ofNat h) (Float.ofNat w) : Mark)
  ({ stroke_color := some .transparent } : Style) * (c.frame_style * frame)

/-- `ζ(spec)`: the background, grids and axes, the title 10 above them, and the legends at
their right (`ζ(::Spec)`). As in Julia, the background, grids and axes are drawn twice: once
on their own and once under the title, by `↑`. -/
def Spec.ζ (spec : Spec) : 𝕋 Mark :=
  let c := spec.config
  match c.guide with
  | some g => g
  | none =>
    let (axes, grid) := match c.coordinate with
      | some .cartesian =>
        let (a, g) := cartesianAxesGrid c spec.encodings
        (c.axes.getD a, c.grid.getD g)
      | some .polar =>
        let (a, g) := polarAxesGrid c spec.encodings
        (c.axes.getD a, c.grid.getD g)
      | some .noAxes | none => (NilD, NilD)
    let (legends, transform) := match c.legends with
      | some l => (l, none)
      | none => (generatelegends spec, c.legends_transform)
    let background := c.background.getD (Spec.background c)
    let frame_axes := background + grid + axes
    let placed : 𝕋 Mark := match transform with
      | some t => t * legends
      | none => atop frame_axes legends * (bright frame_axes legends * (translate ![20, 0] *
          legends))
    frame_axes + (frame_axes ↑[10] Spec.titleMark c) + placed

instance : MarkZeta Spec := ⟨Spec.ζ⟩

instance : Coe Spec Mark := ⟨Mark.mk⟩

/-- The configuration with its coordinate system set: cartesian when there is an `x`
encoding, unless it is given. -/
private def withCoordinate (config : Config) (channels : Array (String × PartialEncoding)) :
    Config :=
  { config with coordinate := config.coordinate.orElse fun _ =>
      if channels.any (·.1 == "x") then some .cartesian else none }

/-- The specification of `data` with the given channels (`Spec(; data, config, …)`): the
encodings are inferred on the figure size. Fails if a field is not a column of the data. -/
def Spec.of (data : DataTable) (channels : Array (String × PartialEncoding))
    (config : Config := {}) : Except String Spec := do
  let config := withCoordinate config channels
  let (w, h) := config.figsize
  let encodings ← inferEncodings data channels (Float.ofNat w, Float.ofNat h) config.coordinate
  return { config, encodings }

/-- A plot (thesis Code 5.9): the data, its specification and the graphic expression that
draws the scaled data. -/
structure Plot where
  data : DataTable
  spec : Spec
  graphic : GraphicExpression DataTable
deriving TypeName

namespace Plot

/-- The configuration of the plot (`plt.config`). -/
def config (p : Plot) : Config := p.spec.config

/-- The encodings of the plot (`plt.encodings`). -/
def encodings (p : Plot) : Array (String × Encoding) := p.spec.encodings

/-- The scale of `channel` (`getscale(plt, channel)`), if the plot encodes it. -/
def getscale (p : Plot) (channel : String := "x") : Option Scale := p.spec.getscale channel

/-- The scaled data (`scaledata(plt)`, Fig. 4.12). In polar coordinates, the columns `x` and
`y` are added, the point at radius `r` and angle `angle` (`r cos angle`, `r sin angle`); they
are missing where `r` or `angle` is. -/
def scaledData (p : Plot) : Except String DataTable := do
  let d ← scaleData p.encodings p.data
  if p.config.coordinate == some .polar && d.hasColumn "r" && d.hasColumn "angle" then
    let pt (i : Nat) : Option (Float × Float) := do
      let r ← (d.get? i "r").bind number?
      let a ← (d.get? i "angle").bind number?
      return (r * Float.cos a, r * Float.sin a)
    let pts := (Array.range d.nrows).map pt
    let d ← d.addColumn "x" (.of (pts.map (·.map (·.1))))
    d.addColumn "y" (.of (pts.map (·.map (·.2))))
  else return d

/-- The drawing of the scaled data by the graphic (`graphic(plt)`); empty if the data cannot
be scaled. -/
def graphicTree (p : Plot) : 𝕋 Mark :=
  match p.scaledData with
  | .ok d => p.graphic d
  | .error _ => NilD

/-- The plot of `data` with the given channels (`Plot(; data, encodings, config, graphic)`):
the encodings are inferred, and the graphic is a scatter of circles of radius 3 by default.
A mark or a tree of marks is turned into a graphic by `GraphicExpression.ofTree` (a line
plot for a line, a scatter plot otherwise). Fails if a field is not a column of the data. -/
def of (data : DataTable) (channels : Array (String × PartialEncoding))
    (graphic : GraphicExpression DataTable := GraphicExpression.scatter)
    (config : Config := {}) : Except String Plot := do
  return { data, spec := ← Spec.of data channels config, graphic }

end Plot

/-- `ζ(plot) = spec + graphic(scaleData(data, encodings))` (thesis §4.7.3). -/
def Plot.ζ (p : Plot) : 𝕋 Mark := ((p.spec : Mark) : 𝕋 Mark) + p.graphicTree

instance : MarkZeta Plot := ⟨Plot.ζ⟩

instance : Coe Plot Mark := ⟨Mark.mk⟩

namespace Plot

/-- `plt1` with the graphic of `plt2` drawn over it (`replot(plt1, plt2)`, `plt1 ∘ plt2`). `plt2`
gets the encodings of `plt1` it does not have (its own win), and a configuration with no
guides (`config = (guide = NilD(),)`), so that only its graphic is drawn; its data is scaled
with its own scales, as in Julia. -/
def replot (plt1 plt2 : Plot) : 𝕋 Mark :=
  let encodings := plt1.encodings.filter (fun (k, _) => !plt2.encodings.any (·.1 == k)) ++
    plt2.encodings
  let plt2 : Plot := { plt2 with spec := { encodings, config := { guide := some NilD } } }
  ((plt1 : Mark) : 𝕋 Mark) + ((plt2 : Mark) : 𝕋 Mark)

/-- `plt1 ∘ plt2` is `replot plt1 plt2`. Scoped, so that function composition keeps its own
error messages elsewhere: write `open Marks.Plot` to use it. -/
scoped infixr:90 " ∘ " => replot

/-- The values of the column `var` of `data`, mapped by the scale of the channel `enc` of the
plot (`context(plt, data, var, enc)`, `plt(data, var, enc)`): where they are in the plot.
Missing where the column or the value is, or the plot does not encode `enc`. -/
def context (p : Plot) (data : DataTable) (var enc : String) : Array (Option Value) :=
  let col := ((data.column? var).map (·.values)).getD (Array.replicate data.nrows none)
  match p.getscale enc with
  | some s => col.map (·.bind s)
  | none => col.map fun _ => none

/-- The values of the column `var` of `data`, mapped by the scale of each channel whose field
is `var` (`context(plt, data, var)`, `plt(data, var)`), with the channel. Julia gives the
column itself when there is a single such channel. -/
def contextAll (p : Plot) (data : DataTable) (var : String) :
    Array (String × Array (Option Value)) :=
  (p.encodings.filter (·.2.field == var)).map fun (k, _) => (k, p.context data var k)

/-- `plt data var enc` is `plt.context data var enc` (`plt(data, var, enc)`). -/
instance : CoeFun Plot (fun _ => DataTable → String → String → Array (Option Value)) :=
  ⟨context⟩

end Plot

/-- Where the values of a channel come from (the value of `x = …` in Julia's
`plot(data; x = …)`): a column of the data (`x = :a`), a column of values (`x = [1, 2, 3]`,
or a range), or a column computed from the data (`x = row -> row.a ^ 2`). -/
inductive FieldSource where
  /-- The column of the data with this name. -/
  | name (field : String)
  /-- A column of values, added to the data. -/
  | column (c : DataTable.Column)
  /-- A column computed from the data as it is when the channel is read, added to it. -/
  | computed (f : DataTable → Except String DataTable.Column)

namespace FieldSource

/-- The column of the given values (`x = [1, 2, 3]`). -/
def of {α : Type} [DataTable.ToColumn α] (a : Array α) : FieldSource := .column (.of a)

/-- The column of `f` applied to each row of the data, given as a table of one row
(`x = row -> …`). -/
def row {α : Type} [DataTable.ToColumn α] (f : DataTable → α) : FieldSource :=
  .computed fun t => .ok (.of (t.rows.map f))

instance : Coe String FieldSource := ⟨.name⟩

end FieldSource

/-- A channel of `plot`: where its values come from, and the options of its encoding (Julia's
`x = :a`, `x = [...]`, `x = row -> …`, and `x = (field = :a, …)` or `x = (value = …, …)`
with options). -/
structure Channel where
  source : FieldSource
  datatype : Option Measure := none
  scale : Option Scale := none
  domain : Option Domain := none
  codomain : Option Codomain := none
  scaleType : Option ScaleType := none
  legend : Option LegendConfig := none

namespace Channel

/-- The channel of the given values (`x = [1, 2, 3]`). -/
def of {α : Type} [DataTable.ToColumn α] (a : Array α) : Channel := { source := .of a }

/-- The channel of `f` applied to each row of the data (`x = row -> …`). -/
def row {α : Type} [DataTable.ToColumn α] (f : DataTable → α) : Channel := { source := .row f }

instance : Coe FieldSource Channel := ⟨fun source => { source }⟩
instance : Coe String Channel := ⟨fun field => { source := .name field }⟩

end Channel

/-- The data with the columns of the channels that are not columns of it, and the encodings
of the channels (`infer_fields_data` of Julia). The channels are read in order, and each
column is added before the next channel is read. A new column is named after its channel,
with `_` in front when the data already has a column of that name (`hconcat(data, d, "_")`);
fails if it has that one too, or if a column has the wrong length. -/
def addChannels (data : DataTable) (channels : Array (String × Channel)) :
    Except String (DataTable × Array (String × PartialEncoding)) := do
  let mut t := data
  let mut encodings := #[]
  for (k, ch) in channels do
    let r ← addSource t k ch.source
    t := r.1
    let field := r.2
    let enc : PartialEncoding := { field }
    encodings := encodings.push (k, { enc with
      datatype := ch.datatype
      scale := ch.scale
      domain := ch.domain
      codomain := ch.codomain
      scaleType := ch.scaleType
      legend := ch.legend })
  return (t, encodings)
where
  /-- The data with the column of `source` for channel `k`, and the name of that column. -/
  addSource (t : DataTable) (k : String) :
      FieldSource → Except String (DataTable × String)
    | .name f => .ok (t, f)
    | .column c => addNew t k c
    | .computed f => do addNew t k (← f t)
  addNew (t : DataTable) (k : String) (c : DataTable.Column) :
      Except String (DataTable × String) := do
    let name := if t.hasColumn k then "_" ++ k else k
    if t.hasColumn name then
      throw s!"channel '{k}': the data has columns '{k}' and '{name}'"
    return (← t.addColumn name c, name)

/-- A plot of the channels given (`plot(data; x = …, y = …)` and `Plot(; x = …, …)` of
Julia): each is a column of `data`, or a column of values or a function of the rows, added
to the data (`addChannels`). Without data, the columns are those of the channels: `plot
#[("x", .of xs), ("y", .of ys)]` is `plot(x = xs, y = ys)`. The other arguments are those of
`Plot.of`. Fails as `addChannels` and `Plot.of` do. -/
def plot (channels : Array (String × Channel)) (data : DataTable := {})
    (graphic : GraphicExpression DataTable := GraphicExpression.scatter)
    (config : Config := {}) : Except String Plot := do
  let r ← addChannels data channels
  Plot.of r.1 r.2 graphic config

end Marks
