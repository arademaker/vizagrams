/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Encoding
import Vizagrams.Showoff
import Vizagrams.Marks.TextMark
import Vizagrams.Marks.Arrow
import Vizagrams.Align

/-!
# Axes

Port of `get_tickvalues`, `inferxaxis` and `inferyaxis` (`axes/inferaxis.jl` of
Vizagrams.jl), and of the axes of polar plots, `inferraxis` (`axes/raxis.jl`) and
`inferangleaxis` (`axes/angleaxis.jl`).

An axis shows how a scale maps data values to positions. It has:
- a line along the scale's codomain (from `codomain.1` to `codomain.2`);
- ticks: a small rectangle at the position of each tick value, with its label next to it;
- a title, centered along the axis, beyond the labels.

`get_tickvalues` picks the values to mark:
- for a linear scale, about `nticks` round numbers covering the domain (the Extended
  Wilkinson algorithm of `Vizagrams/Ticks.lean`), keeping only those whose position falls
  inside the codomain;
- for a categorical scale, every category of the domain.

The labels of numbers are written by `showoff` (`Vizagrams/Showoff.lean`), all with the same
number of decimals; categories are written as Julia's `string` writes them. Both can be given
instead.

`inferxaxis scale` draws the axis horizontally, with the labels below the ticks and the title
below the labels. `inferyaxis scale` draws it vertically, with the labels and the title on the
left. Both return a diagram, as in Julia.

The marks `XAxis` and `YAxis` hold the same arguments and are drawn by these functions, so
that a plot's tree has axis nodes, as in the thesis (Vizagrams.jl's `Plot` uses the
functions; see `DEVIATIONS.md`, "Axes are marks, as in the thesis"). The tick mark, the axis
line and the title can be replaced by any diagram.

| Vizagrams.jl | Lean |
|---|---|
| `get_tickvalues(scale; nticks = 10, tickvalues, ticktexts)` | `get_tickvalues scale nticks tickvalues ticktexts` |
| `inferxaxis(scale; title = "x", nticks = 10, tickvalues, ticktexts, axislength, ticktextangle = 0, ticktextsize = 7, titlefontsize = 7, axisarrow, titleangle = 0, tickmark = Rectangle(w = 1, h = 5))` | `inferxaxis scale (title := "x") …` with the same arguments |
| `inferyaxis(…; tickmark = Rectangle(w = 4, h = 1))` | `inferyaxis scale (title := "y") …` |
| `title` a mark | `titlemark := some d` |
| `ticktexts` a single string, repeated | an array of strings |
| `inferraxis(scale; nticks = 10, tickvalues, ticktexts, angle = π / 2)` | `inferraxis scale nticks tickvalues ticktexts angle` |
| `inferangleaxis(scale; nticks = 10, tickvalues, ticktexts, radius = 100)` | `inferangleaxis scale nticks tickvalues ticktexts radius` |
| `XAxis(axis)`, `YAxis(axis)` (around the general `Axis` mark) | `{ scale, … : XAxis }`, `{ scale, … : YAxis }` (around `inferxaxis`, `inferyaxis`) |

Differences forced by types:
- Julia fails on a scale without a numeric codomain (identity, generic, or a categorical scale
  onto arbitrary values) when `axislength` is not given; here the axis has no line. Such
  scales have no tick values unless they are given.
- A float category is written as Julia's `string` writes it only when it is a whole number
  below `10¹⁵` (`4.0`, `1.5e7`); other floats are written by `showoff` (see `DEVIATIONS.md`).
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty
open DataTable (Value)
open Encodings (Scale number?)

namespace Axes

/-- A value written as Julia's `string` writes it: integers and strings as they are, booleans
as `true`/`false`, whole floats below `10¹⁵` as Julia writes them (`4.0`, `-0.0`, and from
`10⁶` on with an exponent: `1.5e7`), other floats by `showoff`. -/
def julia_string : Value → String
  | .int i => toString i
  | .string s => s
  | .bool b => toString b
  | .float x =>
    if x.isFinite ∧ x == x.round ∧ x.abs < 1e15 then
      let sign := if x < 0 ∨ (x == 0 ∧ 1 / x < 0) then "-" else ""
      let ds := (toString x.abs.toUInt64).toList
      if x.abs < 1e6 then s!"{sign}{String.ofList ds}.0"
      else
        let rest := (ds.drop 1).reverse.dropWhile (· == '0') |>.reverse
        let frac := if rest.isEmpty then "0" else String.ofList rest
        s!"{sign}{String.ofList (ds.take 1)}.{frac}e{ds.length - 1}"
    else (Showoff.showoff #[x])[0]!

/-- The interval of positions of a scale (`codomain`), if it has one. -/
def codomain_interval : Scale → Option (Float × Float)
  | .linear s => some s.codomain
  | .categorical s => some s.codomain
  | _ => none

/-- The position of a value on the axis of a scale: the scale applied to it, as a number. -/
def position (scale : Scale) (v : Value) : Option Float := (scale v).bind number?

/-- The values to mark on the axis of `scale` and their labels (`get_tickvalues` followed by
the `showoff` of `inferxaxis`).
- Tick values: `tickvalues` if given; otherwise, for a linear scale, `generate_tick_labels`
  over its domain with about `nticks` ticks, and for a categorical scale its domain. For a
  linear scale, only the values whose position is inside the codomain are kept.
- Labels: `ticktexts` if given (Julia does not filter them: they are paired with the kept
  values in order); otherwise the tick values, numbers written together by `showoff` and
  other values by `julia_string`. -/
def get_tickvalues (scale : Scale) (nticks : Nat := 10) (tickvalues : Option (Array Value) := none)
    (ticktexts : Option (Array String) := none) : Array Value × Array String :=
  let generated (dom : Float × Float) : Array Value :=
    (Ticks.generate_tick_labels dom.1 dom.2 (Float.ofNat nticks)).map .float
  let vs : Array Value := match tickvalues, scale with
    | some vs, _ => vs
    | none, .linear s => generated s.domain
    | none, .linearColor s => generated s.domain
    | none, .categorical s => s.domain
    | none, .categoricalTo s => s.domain
    | none, .categoricalColor s => s.domain
    | none, _ => #[]
  let vs := match scale with
    | .linear s => vs.filter fun v => match position scale v with
      | some p => s.codomain.1 ≤ p ∧ p ≤ s.codomain.2
      | none => false
    | _ => vs
  let texts := match ticktexts with
    | some ts => ts
    | none =>
      match vs.mapM number?, scale with
      | some xs, .linear _ | some xs, .linearColor _ => Showoff.showoff xs
      | _, _ => vs.map julia_string
  (vs, texts)

/-- The sum of the diagrams, or the empty diagram. -/
private def sum_all (ds : Array (𝕋 Mark)) : 𝕋 Mark :=
  match ds.toList with
  | [] => NilD
  | d :: ds => ds.foldl (· + ·) d

/-- A text mark as a diagram. -/
private def text (t : Marks.TextMark) : 𝕋 Mark := 𝕋.pure (Mark.mk t)

/-- The axis line from `a` to `b`: an arrow with the default head size of 0.1. -/
private def axis_line (a b : Vec2) : 𝕋 Mark :=
  𝕋.pure (Mark.mk ({ pts := #[a, b] } : Marks.Arrow))

/-- The default tick mark of the x axis, `Rectangle(w = 1, h = 5)`. -/
def default_xtick : 𝕋 Mark := 𝕋.pure (Mark.mk (Prim.rect 5 1))
/-- The default tick mark of the y axis, `Rectangle(w = 4, h = 1)`. -/
def default_ytick : 𝕋 Mark := 𝕋.pure (Mark.mk (Prim.rect 1 4))

/-- The x axis of `scale` (`inferxaxis`): the axis line from `(0, 0)` to `(axislength, 0)`
(by default from `(codomain.1, 0)` to `(codomain.2, 0)`, an arrow with Julia's default head
size of 0.1) or `axisarrow`; for each tick value at position `x`, `tickmark` at `(x, -2)`
with the label (font size `ticktextsize`, rotated by `ticktextangle`) 2 below it; and the
title 10 below the rest, centered on it. The title is `titlemark`, or else the text `title`
with font size `titlefontsize` rotated by `titleangle`. -/
def inferxaxis (scale : Scale) (title : String := "x") (titlemark : Option (𝕋 Mark) := none)
    (nticks : Nat := 10) (tickvalues : Option (Array Value) := none)
    (ticktexts : Option (Array String) := none) (axislength : Option Float := none)
    (ticktextangle : Float := 0) (ticktextsize : Float := 7) (titlefontsize : Float := 7)
    (axisarrow : Option (𝕋 Mark) := none) (titleangle : Float := 0)
    (tickmark : 𝕋 Mark := default_xtick) : 𝕋 Mark :=
  let (vs, texts) := get_tickvalues scale nticks tickvalues ticktexts
  let axis : 𝕋 Mark := match axisarrow, axislength, codomain_interval scale with
    | some a, _, _ => a
    | none, some l, _ => axis_line ![0, 0] ![l, 0]
    | none, none, some (a, b) => axis_line ![a, 0] ![b, 0]
    | none, none, none => NilD
  let ticks := sum_all <| (vs.zip texts).filterMap fun (v, t) => (position scale v).map fun x =>
    let label := text { text := t, fontsize := ticktextsize, angle := ticktextangle }
    translate ![x, -2] * (tickmark ↓[2] label)
  let title : 𝕋 Mark :=
    titlemark.getD (text { text := title, fontsize := titlefontsize, angle := titleangle })
  let d := axis + ticks
  d ↓[10] (Envelope.acenter d title * title)

/-- The y axis of `scale` (`inferyaxis`): as `inferxaxis`, vertically. The axis line goes
from `(0, codomain.1)` to `(0, codomain.2)`, `tickmark` is at `(-2, y)` with the label 2 to
its left, and the title is 10 to the left of the rest, centered on it vertically. -/
def inferyaxis (scale : Scale) (title : String := "y") (titlemark : Option (𝕋 Mark) := none)
    (nticks : Nat := 10) (tickvalues : Option (Array Value) := none)
    (ticktexts : Option (Array String) := none) (axislength : Option Float := none)
    (ticktextangle : Float := 0) (ticktextsize : Float := 7) (titlefontsize : Float := 7)
    (axisarrow : Option (𝕋 Mark) := none) (titleangle : Float := 0)
    (tickmark : 𝕋 Mark := default_ytick) : 𝕋 Mark :=
  let (vs, texts) := get_tickvalues scale nticks tickvalues ticktexts
  let axis : 𝕋 Mark := match axisarrow, axislength, codomain_interval scale with
    | some a, _, _ => a
    | none, some l, _ => axis_line ![0, 0] ![0, l]
    | none, none, some (a, b) => axis_line ![0, a] ![0, b]
    | none, none, none => NilD
  let ticks := sum_all <| (vs.zip texts).filterMap fun (v, t) => (position scale v).map fun y =>
    let label := text { text := t, fontsize := ticktextsize, angle := ticktextangle }
    translate ![-2, y] * (tickmark ←[2] label)
  let title : 𝕋 Mark :=
    titlemark.getD (text { text := title, fontsize := titlefontsize, angle := titleangle })
  let d := axis + ticks
  d ←[10] (Envelope.amiddle d title * title)

/-- The width and the height of the bounding box of a diagram (`boundingwidth`,
`boundingheight`). -/
private def bounding_size (d : 𝕋 Mark) : Float × Float :=
  let b := Envelope.bounding_box_𝕋 d
  (b.upper 0 - b.lower 0, b.upper 1 - b.lower 1)

/-- The radius axis of a polar plot (`inferraxis`): two unfilled black circles, of the
radii of the ends of the codomain of `scale`, and for each tick value the label (font size 7)
at its radius in the direction `angle`, on a white box 1.4 times its size. -/
def inferraxis (scale : Scale) (nticks : Nat := 10) (tickvalues : Option (Array Value) := none)
    (ticktexts : Option (Array String) := none) (angle : Float := π / 2) : 𝕋 Mark :=
  let (vs, texts) := get_tickvalues scale nticks tickvalues ticktexts
  let circle (r : Float) : 𝕋 Mark :=
    ({ fill_opacity := some 0, stroke_color := some (.rgb 0 0 0) } : Style) *
      (Prim.circle r : Mark)
  let (out_circ, in_circ) := match codomain_interval scale with
    | some (a, b) => (circle b, circle a)
    | none => (NilD, NilD)
  let ticks := sum_all <| (vs.zip texts).filterMap fun (v, t) => (position scale v).map fun r =>
    let label := text { text := t, fontsize := 7 }
    let (w, h) := bounding_size label
    let box : 𝕋 Mark := ({ fill_color := some (.rgb 1 1 1) } : Style) *
      (LinearAlgebra.scale 1.4 * (Prim.rect h w : Mark))
    translate ![Float.cos angle * r, Float.sin angle * r] * (box + label)
  out_circ + in_circ + ticks

/-- The angle axis of a polar plot (`inferangleaxis`): for each tick value at angle `a`, a
4 × 1 tick on the circle of radius `radius`, across it, and the label (font size 7, centered)
beyond it, at `radius` plus 0.8 times the width of the widest label. -/
def inferangleaxis (scale : Scale) (nticks : Nat := 10) (tickvalues : Option (Array Value) := none)
    (ticktexts : Option (Array String) := none) (radius : Float := 100) : 𝕋 Mark :=
  let (vs, texts) := get_tickvalues scale nticks tickvalues ticktexts
  let labels := texts.map fun t => text { text := t, anchor := .c, fontsize := 7 }
  let maxw := (labels.map fun l => (bounding_size l).1).foldl max 0 * 0.8
  sum_all <| (vs.zip texts).filterMap fun (v, t) => (position scale v).map fun a =>
    let tickmark := translate ![Float.cos a * radius, Float.sin a * radius] *
      (rotate (a - π / 2) * (Prim.rect 4 1 : Mark))
    let r := radius + maxw
    tickmark + translate ![Float.cos a * r, Float.sin a * r] *
      text { text := t, anchor := .c, fontsize := 7 }

end Axes

namespace Marks

open Axes

/-- The x axis of a plot as a mark: the arguments of `inferxaxis`, which draws it. The tick
mark, the axis line and the title can be replaced by any diagram; `none` gives Julia's
default (a 1 × 5 rectangle, an arrow along the codomain, a text mark). -/
structure XAxis where
  scale : Scale
  title : String := "x"
  titlemark : Option (𝕋 Mark) := none
  nticks : Nat := 10
  tickvalues : Option (Array Value) := none
  ticktexts : Option (Array String) := none
  axislength : Option Float := none
  ticktextangle : Float := 0
  ticktextsize : Float := 7
  titlefontsize : Float := 7
  axisarrow : Option (𝕋 Mark) := none
  titleangle : Float := 0
  tickmark : Option (𝕋 Mark) := none
deriving TypeName

/-- The y axis of a plot as a mark: the arguments of `inferyaxis`, which draws it. The title
is `"y"` by default and the default tick mark is a 4 × 1 rectangle. -/
structure YAxis extends XAxis where
  title := "y"
deriving TypeName

instance : MarkZeta XAxis := .mk fun a =>
  inferxaxis a.scale a.title a.titlemark a.nticks a.tickvalues a.ticktexts a.axislength
    a.ticktextangle a.ticktextsize a.titlefontsize a.axisarrow a.titleangle
    (a.tickmark.getD default_xtick)

instance : MarkZeta YAxis := .mk fun a =>
  inferyaxis a.scale a.title a.titlemark a.nticks a.tickvalues a.ticktexts a.axislength
    a.ticktextangle a.ticktextsize a.titlefontsize a.axisarrow a.titleangle
    (a.tickmark.getD default_ytick)

instance : Coe XAxis Mark := ⟨Mark.mk⟩
instance : Coe YAxis Mark := ⟨Mark.mk⟩

end Marks
