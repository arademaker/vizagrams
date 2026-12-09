/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Envelope

/-!
# Alignment

Port of `trees/align.jl` and of `centralize_graphic` (`auxiliar/normalize.jl`) of
Vizagrams.jl.

Each function looks at two diagrams `d₁` and `d₂` through their envelopes (how far each one
reaches in a direction) and returns the translation that moves `d₂` into line with `d₁`.
The translation is returned, not applied, so that it can be composed: the title of an axis is
centered under the axis with `acenter axis title * title`.

| function | moves `d₂` so that |
|---|---|
| `aleft d₁ d₂` | its left edge is at the left edge of `d₁` |
| `aright d₁ d₂` | its right edge is at the right edge of `d₁` |
| `atop d₁ d₂` | its top is at the top of `d₁` |
| `abottom d₁ d₂` | its bottom is at the bottom of `d₁` |
| `acenter d₁ d₂` | its horizontal center is at the horizontal center of `d₁` |
| `amiddle d₁ d₂` | its vertical center is at the vertical center of `d₁` |

Only one coordinate changes: `aleft` moves `d₂` sideways and keeps its height. If either
diagram is empty, the translation is the identity (Julia gives `T(0, 0)`).

`align_transform d₁ d₂ v` is the general form: it moves `d₂` along the unit vector `v` until
it reaches as far in direction `v` as `d₁` does. `aright` is `align_transform d₁ d₂ (1, 0)`.

`centralize_graphic d` moves `d` so that the center of its bounding box is the origin.
-/

open GraphicalMark FreeMonad LinearAlgebra

namespace Envelope

/-- The translation along `v` that makes `d₂` reach as far in direction `v` as `d₁`:
`(e₁ - e₂) v` with `eᵢ` the envelope of `dᵢ` in direction `v`. The identity if either
diagram is empty. -/
def align_transform (d₁ d₂ : 𝕋 Mark) (v : Vec2) : Mat2Vec2 :=
  match envelope_array? (flat d₁) v, envelope_array? (flat d₂) v with
  | some e₁, some e₂ => translate ((e₁ - e₂) • v)
  | _, _ => identity

/-- The center of `d` along the unit vector `v` (half way between its envelopes in
directions `v` and `-v`), or `none` for an empty diagram. -/
private def center_along (d : 𝕋 Mark) (v : Vec2) : Option Float :=
  let ps := flat d
  match envelope_array? ps v, envelope_array? ps (-v) with
  | some e, some e' => some ((e - e') / 2)
  | _, _ => none

/-- Moves `d₂` horizontally so that its center is at the horizontal center of `d₁`. -/
def acenter (d₁ d₂ : 𝕋 Mark) : Mat2Vec2 :=
  match center_along d₁ ![1, 0], center_along d₂ ![1, 0] with
  | some m₁, some m₂ => translate ![m₁ - m₂, 0]
  | _, _ => identity

/-- Moves `d₂` vertically so that its center is at the vertical center of `d₁`. -/
def amiddle (d₁ d₂ : 𝕋 Mark) : Mat2Vec2 :=
  match center_along d₁ ![0, 1], center_along d₂ ![0, 1] with
  | some m₁, some m₂ => translate ![0, m₁ - m₂]
  | _, _ => identity

/-- Moves `d₂` horizontally so that its right edge is at the right edge of `d₁`. -/
def aright (d₁ d₂ : 𝕋 Mark) : Mat2Vec2 := align_transform d₁ d₂ ![1, 0]

/-- Moves `d₂` horizontally so that its left edge is at the left edge of `d₁`. -/
def aleft (d₁ d₂ : 𝕋 Mark) : Mat2Vec2 := align_transform d₁ d₂ ![-1, 0]

/-- Moves `d₂` vertically so that its top is at the top of `d₁`. -/
def atop (d₁ d₂ : 𝕋 Mark) : Mat2Vec2 := align_transform d₁ d₂ ![0, 1]

/-- Moves `d₂` vertically so that its bottom is at the bottom of `d₁`. -/
def abottom (d₁ d₂ : 𝕋 Mark) : Mat2Vec2 := align_transform d₁ d₂ ![0, -1]

/-- `d` moved so that the center of its bounding box is the origin. -/
def centralize_graphic (d : 𝕋 Mark) : 𝕋 Mark :=
  let bb := bounding_box_𝕋 d
  translate (-((1 / 2 : Float) • (bb.lower + bb.upper))) * d

end Envelope
