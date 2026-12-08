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
