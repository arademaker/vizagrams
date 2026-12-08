/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges
-/
/-!
# Styling Primitives for Vizagrams

This module defines the data structures used for styling geometric objects.
It includes:
- `Color`: an RGB color with components in `[0, 1]`.
- `StyleSize`: A unit of length, which can be in pixels or absolute coordinates.
- `Style`: A container for optional styling attributes like stroke and fill color/width, or a
  fill by a named gradient.
- An `Append` instance for `Style`, allowing composition with the `++` operator.

The module is backend-independent: conversion to a rendering backend (e.g. Illuminate)
happens in `Vizagrams.VizBackend`.
-/

namespace Sty

/-- An RGB color; each component ranges over `[0, 1]`. -/
structure Color where
  /-- Red component. -/
  r : Float
  /-- Green component. -/
  g : Float
  /-- Blue component. -/
  b : Float
deriving Repr, BEq, Inhabited

/-- A component in `[0, 1]` as an 8-bit value, rounding half to even (as Julia's conversion
to `N0f8`). -/
private def to_byte (x : Float) : Nat :=
  let y := max 0 (min 1 x) * 255
  let f := Float.floor y
  let r := if y - f > 0.5 then f + 1 else if y - f < 0.5 then f
    else if (f.toUInt64.toNat % 2 == 0) then f else f + 1
  r.toUInt64.toNat

/-- The color as `#RRGGBB` (upper-case hex digits, as `hex` in Colors.jl). -/
def Color.to_hex (c : Color) : String :=
  let digit (n : Nat) : Char := "0123456789ABCDEF".toList[n]!
  let byte (x : Float) : String := let b := to_byte x; String.mk [digit (b / 16), digit (b % 16)]
  "#" ++ byte c.r ++ byte c.g ++ byte c.b

/-- The color of `#RRGGBB` (or `RRGGBB`), if well formed. -/
def Color.of_hex? (s : String) : Option Color :=
  let s : String := if s.startsWith "#" then (s.drop 1).toString else s
  let hexval (ch : Char) : Option Nat :=
    if ch.isDigit then some (ch.toNat - '0'.toNat)
    else if 'a' ≤ ch.toLower && ch.toLower ≤ 'f' then some (ch.toLower.toNat - 'a'.toNat + 10)
    else none
  match s.toList.mapM hexval with
  | some [a, b, c, d, e, f] =>
    let byte (h l : Nat) : Float := Float.ofNat (16 * h + l) / 255
    some ⟨byte a b, byte c d, byte e f⟩
  | _ => none

/-- Represents a size unit, either in absolute coordinates or screen pixels. -/
inductive StyleSize where
  /-- Size in screen pixels. -/
  | px (size : Nat)
  /-- Size in abstract coordinate units defined by a `Frame`. -/
  | abs (size : Float)
deriving Repr, BEq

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
deriving Repr, Inhabited

/--
Combines two styles. Attributes from the right-hand style (`s2`) override those
from the left-hand style (`s1`). This allows for chaining `style1 ++ style2 ++ ...`.

The fill is one attribute, as `:fill` in Vizagrams.jl: if `s2` sets a fill color or a fill
gradient, it replaces both of `s1`'s.
-/
instance : Append Style where
  append s1 s2 := {
    stroke_color := s2.stroke_color.orElse fun () => s1.stroke_color
    stroke_width := s2.stroke_width.orElse fun () => s1.stroke_width
    fill_color := if s2.fill_gradient.isSome then s2.fill_color
      else s2.fill_color.orElse fun () => s1.fill_color
    fill_gradient := if s2.fill_color.isSome then s2.fill_gradient
      else s2.fill_gradient.orElse fun () => s1.fill_gradient
  }

end Sty
