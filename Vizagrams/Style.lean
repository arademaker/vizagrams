/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges
-/
/-!
# Styling Primitives for Vizagrams

This module defines the data structures used for styling geometric objects.
It includes:
- `Color`: an RGB color with an alpha (opacity) component, all in `[0, 1]`.
- `StyleSize`: A unit of length, which can be in pixels or absolute coordinates.
- `Style`: A container for optional styling attributes like stroke and fill color/width, a
  fill by a named gradient, and opacities (`opacity`, `fill_opacity`, `stroke_opacity`, the
  keys `:opacity`, `:fillOpacity` and `:strokeOpacity` of Vizagrams.jl), and the text
  attributes `text_anchor`, `font_weight` and `font_style` (`:textAnchor`, `:fontWeight`,
  `:fontStyle`), and the dashes and
  corners of strokes (`stroke_dash`, `stroke_linejoin`).
- An `Append` instance for `Style`, allowing composition with the `++` operator.

The module is backend-independent: conversion to a rendering backend (e.g. Illuminate)
happens in `Vizagrams.VizBackend`.
-/

namespace Sty

/-- An RGB color with an alpha component; each component ranges over `[0, 1]`. Alpha is the
opacity: `0` is transparent, `1` (the default) opaque. Write `⟨r, g, b, a⟩`, or
`{ r := …, g := …, b := … }` for an opaque color. -/
structure Color where
  /-- Red component. -/
  r : Float
  /-- Green component. -/
  g : Float
  /-- Blue component. -/
  b : Float
  /-- Alpha (opacity) component. -/
  a : Float := 1
deriving Repr, BEq, Inhabited

/-- The opaque color of the given components. -/
def Color.rgb (r g b : Float) : Color := { r, g, b }

/-- The transparent color (`"#00000000"` in Vizagrams.jl). -/
def Color.transparent : Color := ⟨0, 0, 0, 0⟩

/-- A component in `[0, 1]` as an 8-bit value, rounding half to even (as Julia's conversion
to `N0f8`). -/
private def to_byte (x : Float) : Nat :=
  let y := max 0 (min 1 x) * 255
  let f := Float.floor y
  let r := if y - f > 0.5 then f + 1 else if y - f < 0.5 then f
    else if (f.toUInt64.toNat % 2 == 0) then f else f + 1
  r.toUInt64.toNat

/-- The color as `#RRGGBB` (upper-case hex digits, as `hex` in Colors.jl), or `#RRGGBBAA`
when it is not opaque (as `hex(c, :RRGGBBAA)`). -/
def Color.to_hex (c : Color) : String :=
  let digit (n : Nat) : Char := "0123456789ABCDEF".toList[n]!
  let byte (x : Float) : String :=
    let b := to_byte x; String.ofList [digit (b / 16), digit (b % 16)]
  "#" ++ byte c.r ++ byte c.g ++ byte c.b ++ (if to_byte c.a < 255 then byte c.a else "")

/-- The color of `#RRGGBB` or `#RRGGBBAA` (the `#` is optional), if well formed. -/
def Color.of_hex? (s : String) : Option Color :=
  let s : String := if s.startsWith "#" then (s.drop 1).toString else s
  let hexval (ch : Char) : Option Nat :=
    if ch.isDigit then some (ch.toNat - '0'.toNat)
    else if 'a' ≤ ch.toLower && ch.toLower ≤ 'f' then some (ch.toLower.toNat - 'a'.toNat + 10)
    else none
  match s.toList.mapM hexval with
  | some [a, b, c, d, e, f] =>
    let byte (h l : Nat) : Float := Float.ofNat (16 * h + l) / 255
    some ⟨byte a b, byte c d, byte e f, 1⟩
  | some [a, b, c, d, e, f, g, h] =>
    let byte (h l : Nat) : Float := Float.ofNat (16 * h + l) / 255
    some ⟨byte a b, byte c d, byte e f, byte g h⟩
  | _ => none

/-- Represents a size unit, either in absolute coordinates or screen pixels. -/
inductive StyleSize where
  /-- Size in screen pixels (a fraction of a pixel is allowed: Vizagrams.jl's grid lines are
  0.8 px wide). -/
  | px (size : Float)
  /-- Size in abstract coordinate units defined by a `Frame`. -/
  | abs (size : Float)
deriving Repr, BEq

/-- The dash pattern of a stroke (`:strokeDasharray` of Vizagrams.jl). Vizagrams.jl takes any
SVG dash array; the backend (Illuminate) only draws these presets, whose dashes and gaps are
multiples of the stroke width: `dashed` is `4w 2w`, `dotted` is `w w`, `dashDot` is
`4w w w w` (see `DEVIATIONS.md`, "Dashed strokes"). -/
inductive StrokeDash where
  | solid
  | dashed
  | dotted
  | dashDot
deriving Repr, BEq, Inhabited

/-- How the segments of a stroke are joined at a corner (`:strokeLinejoin` of Vizagrams.jl,
SVG `stroke-linejoin`): sharp (`miter`, the SVG default), rounded or cut off (`bevel`). -/
inductive LineJoin where
  | miter
  | round
  | bevel
deriving Repr, BEq, Inhabited

/-- Where a text is placed relative to its position (`:textAnchor` of Vizagrams.jl, SVG
`text-anchor`): the position is the start, the middle or the end of the text. -/
inductive TextAnchor where
  | start
  | middle
  | «end»
deriving Repr, BEq, Inhabited

/-- The weight of a text's font (`:fontWeight` of Vizagrams.jl). -/
inductive FontWeight where
  | normal
  | bold
deriving Repr, BEq, Inhabited

/-- The style of a text's font (`:fontStyle` of Vizagrams.jl): upright or slanted. -/
inductive FontStyle where
  | normal
  | italic
deriving Repr, BEq, Inhabited

/--
Represents the styling attributes of a geometric object.
Each attribute is an `Option`, where `none` signifies that the attribute is unset
and should be inherited from a parent style.
-/
structure Style where
  stroke_color := (none : Option Color)
  stroke_width := (none : Option StyleSize)
  fill_color   := (none : Option Color)
  /-- Fill with the gradient primitive of this id (`fill = "url(#id)"` in Vizagrams.jl).
  When the diagram has no gradient with this id, `fill_color` is used instead. -/
  fill_gradient := (none : Option String)
  /-- The opacity of the whole primitive, in `[0, 1]` (`:opacity`): its fill and stroke are
  drawn, then faded together, so the fill does not show through the stroke. -/
  opacity := (none : Option Float)
  /-- The opacity of the fill, in `[0, 1]` (`:fillOpacity`); it multiplies the fill color's
  alpha. -/
  fill_opacity := (none : Option Float)
  /-- The opacity of the stroke, in `[0, 1]` (`:strokeOpacity`); it multiplies the stroke
  color's alpha. -/
  stroke_opacity := (none : Option Float)
  /-- Where a text is placed relative to its position (`:textAnchor`); `start` when unset. -/
  text_anchor := (none : Option TextAnchor)
  /-- The weight of a text's font (`:fontWeight`); `normal` when unset. -/
  font_weight := (none : Option FontWeight)
  /-- The style of a text's font (`:fontStyle`); `normal` when unset. -/
  font_style := (none : Option FontStyle)
  /-- The dash pattern of the stroke (`:strokeDasharray`); a solid line when unset. -/
  stroke_dash := (none : Option StrokeDash)
  /-- How the stroke is joined at corners (`:strokeLinejoin`); `miter` when unset. -/
  stroke_linejoin := (none : Option LineJoin)
deriving Repr, Inhabited

/--
Combines two styles. Attributes from the right-hand style (`s2`) override those
from the left-hand style (`s1`). This allows for chaining `style1 ++ style2 ++ ...`.

The fill is one attribute, as `:fill` in Vizagrams.jl: if `s2` sets a fill color or a fill
gradient, it replaces both of `s1`'s. The opacities are attributes of their own, as in
Vizagrams.jl, where `:fill` and `:fillOpacity` are separate keys: they override, they do not
multiply.
-/
instance : Append Style where
  append s1 s2 := {
    stroke_color := s2.stroke_color.orElse fun () => s1.stroke_color
    stroke_width := s2.stroke_width.orElse fun () => s1.stroke_width
    fill_color := if s2.fill_gradient.isSome then s2.fill_color
      else s2.fill_color.orElse fun () => s1.fill_color
    fill_gradient := if s2.fill_color.isSome then s2.fill_gradient
      else s2.fill_gradient.orElse fun () => s1.fill_gradient
    opacity := s2.opacity.orElse fun () => s1.opacity
    fill_opacity := s2.fill_opacity.orElse fun () => s1.fill_opacity
    stroke_opacity := s2.stroke_opacity.orElse fun () => s1.stroke_opacity
    text_anchor := s2.text_anchor.orElse fun () => s1.text_anchor
    font_weight := s2.font_weight.orElse fun () => s1.font_weight
    font_style := s2.font_style.orElse fun () => s1.font_style
    stroke_dash := s2.stroke_dash.orElse fun () => s1.stroke_dash
    stroke_linejoin := s2.stroke_linejoin.orElse fun () => s1.stroke_linejoin
  }

end Sty
