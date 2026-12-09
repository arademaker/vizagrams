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
| `Plot(data, spec, graphic)` | `{ data, spec, graphic : Plot }` |
| `Spec(; data, encodings, config, …)` | `Spec.of data channels config` |
| `config = (title, figsize, xaxis = (…), yaxis = (…), xgrid = (…), …)` | `Config` |
| `config = (xaxis = mark,)`, `(xgrid = mark,)`, `(legends = mark,)`, … | `{ xaxis := { mark := some m } }`, `{ legends := some m }`, … |
| `color = (field = :a, legend = (title, fmark, flag, n, pad))` | `config := { legend := #[("color", { title, fmark, flag, n, pad })] }` |
| `generatelegends(spec)` | `generatelegends spec` |
| `scaledata(plt)`, `graphic(plt)` | `plt.scaledData`, `plt.graphicTree` |

Only cartesian coordinates for now; polar plots belong to #24. See `DEVIATIONS.md`, "Plot
configuration".
-/

open GraphicalMark FreeMonad LinearAlgebra GraphicalPrimitive Encodings Envelope
open DataTable (Value)
open Sty (Style Color)

namespace Plots

/-- The coordinate system of a plot. Polar coordinates come with #24. -/
inductive Coordinate where
  | cartesian
deriving BEq, Repr, Inhabited

/-- The options of an axis (`config.xaxis`, `config.yaxis`). The defaults are those of a plot,
not of the axis marks: 5 ticks, a 1 × 4 tick for the x axis and 4 × 1 for the y axis, an axis
as long as the figure, the field as title, and a y title turned by π/2. -/
structure AxisConfig where
  title : Option String := none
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

/-- The options of a grid (`config.xgrid`, `config.ygrid`). -/
structure GridConfig where
  /-- The style of the lines (by default the `Grid`'s, dotted grey). -/
  style : Option Style := none
  /-- A mark that replaces the grid (`config.xgrid = mark`). -/
  mark : Option (𝕋 Mark) := none
deriving Inhabited

/-- The options of the legend of a channel (`legend = (…)` in a Julia encoding). The `color`
and `size` channels have a legend unless `flag` is false; any other channel has one only if it
has options. -/
structure LegendConfig where
  flag : Bool := true
  /-- The title (the field by default). -/
  title : Option String := none
  /-- The mark of an entry (`Legend.color_circle` for colors, `Legend.size_circle` for sizes
  and a unit circle otherwise by default). -/
  fmark : Option (Value → 𝕋 Mark) := none
  n : Nat := 5
  pad : Float := 5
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
  /-- Marks that replace both axes, or both grids. -/
  axes : Option (𝕋 Mark) := none
  grid : Option (𝕋 Mark) := none
  /-- The frame (a `Frame` of the figure size for cartesian plots), and its style. -/
  frame : Option (𝕋 Mark) := none
  frame_style : Style := {}
  /-- A mark that replaces the background (the frame, drawn below everything else). -/
  background : Option (𝕋 Mark) := none
  /-- The legend options of each channel. -/
  legend : Array (String × LegendConfig) := #[]
  /-- A mark that replaces the legends, placed as they are. -/
  legends : Option (𝕋 Mark) := none
  /-- Where the generated legends go (by default at the right of the plot, 20 apart, with
  their tops aligned). -/
  legends_transform : Option Mat2Vec2 := none
  /-- A mark that replaces all the guides (`config.guide`). -/
  guide : Option (𝕋 Mark) := none
deriving Inhabited

/-- The legend options of `channel`, if any. -/
def Config.legendOf? (c : Config) (channel : String) : Option LegendConfig :=
  (c.legend.find? (·.1 == channel)).map (·.2)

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
    { scale := e.scale, title := a.title.getD e.field, nticks := a.nticks,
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

/-- The legends of a specification (`generatelegends`), in the order of the encodings: one
for `color` (colored circles) and one for `size` (scaled circles) unless their `flag` is
false, and one for any other channel with legend options. They are stacked in columns of two,
25 apart, left-aligned, and the columns are placed side by side, 25 apart. -/
def generatelegends (spec : Spec) : 𝕋 Mark :=
  let legends : Array Legend := spec.encodings.filterMap fun (k, e) =>
    let lc := spec.config.legendOf? k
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
    let (axes, grid) := if c.coordinate == some .cartesian then
        let (a, g) := cartesianAxesGrid c spec.encodings
        (c.axes.getD a, c.grid.getD g)
      else (NilD, NilD)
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

instance : MarkInterface Spec := .ofζ Spec.ζ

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
  let encodings ← inferEncodings data channels (Float.ofNat w, Float.ofNat h)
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

/-- The scaled data (`scaledata(plt)`, Fig. 4.12). -/
def scaledData (p : Plot) : Except String DataTable := scaleData p.encodings p.data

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

instance : MarkInterface Plot := .ofζ Plot.ζ

instance : Coe Plot Mark := ⟨Mark.mk⟩

end Marks
