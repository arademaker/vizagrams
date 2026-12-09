/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Axes

/-!
# Legends

Port of `marks/legend.jl` of Vizagrams.jl: the `Legend` mark, `inferlegendmark` and
`setcolorbar`. (`generatelegends`, which makes the legends of a plot from its encodings, comes
with `Spec` and `Plot`.)

A legend explains a scale that is not drawn as an axis, such as color or size. It has a bold
title and, 15 below it, one of three bodies, chosen by the kind of scale:

- **a categorical scale:** one entry per category, from top to bottom. An entry is the mark
  `fmark` draws for the category's value under the scale (a circle filled with the category's
  color, say) and, to its right, the category's name;
- **a linear scale onto numbers:** the same, for `n` values evenly spaced over the domain,
  labelled by `showoff` (a circle of each size, say);
- **a linear scale onto colors:** a color bar, 150 high and 20 wide, with three labels: the
  largest value at the top, the middle and the smallest at the bottom. `fmark` is not used.

The entries are `pad` apart. All the labels start at the same distance (3) to the right of the
widest entry mark.

`fmark` gives the mark of an entry from the scaled value, a `Value` as `Scale.apply` returns
it: a number for sizes, a `#RRGGBB` string for colors. Its result is a mark of its own type
`H`, as the head of `ArrowOf H`, so that the entries can be found by type in the diagram.
`Legend` is `LegendOf Prim`; `Legend.size_circle` and `Legend.color_circle` are the marks
Vizagrams.jl uses for size and color legends.

| Vizagrams.jl | Lean |
|---|---|
| `Legend(; title = "", titleplacement = :se, fmark = x -> U(x)Circle(), scale, extra = ())` | `{ title, titleplacement, fmark, scale, n, pad : LegendOf H }` |
| `fmark = x -> U(x)Circle()` (the default), `x -> U(x)Circle(r = 1)` (sizes) | `fmark := Legend.size_circle` |
| `fmark = x -> S(:fill => x)Circle(r = 3)` (colors) | `fmark := Legend.color_circle` |
| `extra = (n = 5, pad = 5)` | `n := 5`, `pad := 5` |

`fmark` has no default: a default could only be a mark of one type. An identity or generic
scale gives a legend with no body, as in Julia.
-/

universe u

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty Envelope
open DataTable (Value)
open Encodings (Scale number?)

namespace Legends

/-- `n` values evenly spaced from `a` to `b` (`range(a, b, n)`); `#[a]` for `n = 1`. -/
def linspace (a b : Float) (n : Nat) : Array Float :=
  if n ≤ 1 then (if n == 0 then #[] else #[a]) else
  (Array.range n).map fun i =>
    if i + 1 == n then b else a + Float.ofNat i * (b - a) / Float.ofNat (n - 1)

/-- A text mark as a diagram of any universe. -/
private def text (t : Marks.TextMark) : 𝕋 Mark.{u} := 𝕋.pure (Mark.mk t).ulift

/-- The empty diagram, in any universe. -/
private def nil : 𝕋 Mark.{u} := 𝕋.ulift NilD

/-- A color bar for a linear color scale (`setcolorbar(scale, h = 150, w = 20, n = 20,
nticks = 3)`): `n` rectangles 20 wide and `h / n` high, stacked from the color of the largest
value at the top to the smallest at the bottom; to their right, 5 away, `nticks` labels from
the largest value at the top (`0`) to the smallest at the bottom (`-h`). As in Julia, the
width is always 20 (`w` is not used). -/
def setcolorbar (s : Scales.LinearColor) (h : Float := 150) (_w : Float := 20) (n : Nat := 20)
    (nticks : Nat := 3) : 𝕋 Mark.{u} :=
  let colors := (linspace s.domain.1 s.domain.2 n).reverse.map s.apply
  let cbar := colors.foldr (init := nil) fun c acc =>
    let r : 𝕋 Mark.{u} := 𝕋.pure (Mark.mk
      (Prim.rect (h / Float.ofNat n) 20 ![10, -h / (2 * Float.ofNat n)]
        { fill_color := some c, stroke_color := some c })).ulift
    v_stack_down_marks r acc
  let labels := Showoff.showoff (linspace s.domain.1 s.domain.2 nticks).reverse
  let ticks := (labels.zip (linspace 0 (-h) nticks)).foldr (init := nil) fun (t, y) acc =>
    translate ![0, y] * text { text := t, anchor := .c, fontsize := 7 } + acc
  h_stack_right_marks cbar ticks 5

/-- The entries of a legend: each mark `fmark v` with its label `t` to the right, from top to
bottom, `pad` apart. The labels start 3 to the right of the widest mark and 0.5 up. As in
Julia, the widest mark is measured with the marks `bbox_pad` apart (5 for a categorical scale,
whatever `pad` is). -/
def entries (fmark : Value → 𝕋 Mark.{u}) (items : Array (String × Value)) (pad bbox_pad : Float) :
    𝕋 Mark.{u} :=
  let marks_bbox := rectboundingbox <|
    items.foldr (init := (nil : 𝕋 Mark.{u})) fun (_, v) acc => v_stack_down_marks (fmark v) acc bbox_pad
  items.foldr (init := nil) fun (t, v) acc =>
    let label : 𝕋 Mark.{u} := text { text := t, anchor := .e, fontsize := 7 }
    v_stack_down_marks (fmark v + bright marks_bbox label (translate ![3, 0.5]) * label) acc pad

/-- The body of the legend of `scale` (`inferlegendmark`): a color bar for a linear color
scale; for a linear scale onto numbers, the entries of `n` values evenly spaced over the
domain, labelled by `showoff`; for a categorical scale, the entries of its categories; nothing
for an identity or generic scale. -/
def inferlegendmark (fmark : Value → 𝕋 Mark.{u}) (scale : Scale) (pad : Float := 5) (n : Nat := 5) :
    𝕋 Mark.{u} :=
  let categories (dom : Array Value) : 𝕋 Mark.{u} :=
    entries fmark (dom.filterMap fun v => (scale v).map (Axes.julia_string v, ·)) pad 5
  match scale with
  | .linearColor s => setcolorbar s
  | .linear s =>
    let xs := linspace s.domain.1 s.domain.2 n
    entries fmark ((Showoff.showoff xs).zip (xs.map fun x => .float (s x))) pad pad
  | .categorical s => categories s.domain
  | .categoricalTo s => categories s.domain
  | .categoricalColor s => categories s.domain
  | .identity | .generic _ => nil

end Legends

namespace Marks

/-- The legend of a scale: a bold title and, below it, the entries of the scale drawn with
`fmark`, a mark of type `H` for each scaled value (or a color bar for a linear color scale).
-/
structure LegendOf (H : Type u) where
  title : String := ""
  /-- The anchor of the title; the title is then aligned with the left edge of the body. -/
  titleplacement : Anchor := .se
  scale : Scale
  fmark : Value → H
  /-- The number of entries of a linear scale onto numbers. -/
  n : Nat := 5
  /-- The space between entries. -/
  pad : Float := 5

/-- A legend whose entries are primitives. -/
abbrev Legend := LegendOf Prim

/-- A circle whose radius is the scaled value (`x -> U(x)Circle()`); radius 1 if the value is
not a number. -/
def Legend.size_circle (v : Value) : Prim := Prim.circle ((number? v).getD 1)

/-- A circle of radius 3 filled with the scaled value, a color (`x -> S(:fill => x)Circle(r =
3)`); black if the value is not a `#RRGGBB` string. -/
def Legend.color_circle (v : Value) : Prim :=
  let c := match v with
    | .string s => (Color.of_hex? s).getD (.rgb 0 0 0)
    | _ => .rgb 0 0 0
  Prim.circle 3 ![0, 0] { fill_color := some c }

/-- `ζ(legend)`: the title (bold Helvetica, size 8, placed by `titleplacement`) moved so that
its left edge is the left edge of the body, and the body 15 below the origin. -/
instance {H : Type u} [MarkInterface H] : MarkInterface (LegendOf H) := .ofζ fun l =>
  let body := Legends.inferlegendmark (fun v => 𝕋.pure (Mark.mk (l.fmark v))) l.scale l.pad l.n
  let t : TextMark :=
    { text := l.title, anchor := l.titleplacement, fontfamily := "Helvetica", fontsize := 8 }
  let title : 𝕋 Mark.{u} := ({ font_weight := some .bold } : Style) * 𝕋.pure (Mark.mk t).ulift
  aleft body title * title + translate ![0, -15] * body

instance {H : Type u} [MarkInterface H] : CoeOut (LegendOf H) Mark.{u} := ⟨Mark.mk⟩

end Marks
