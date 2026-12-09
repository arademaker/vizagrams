/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.FontMetrics

/-!
# Text measurement

The ink box of a text, from the glyph metrics of `Vizagrams/FontMetrics.lean` (Adobe's AFM
metrics of Helvetica, Times and Courier, regular and bold).

Vizagrams.jl measures a text with `stringinkbox` (`primitives/envelopes.jl`): the box from
the left ink edge of the first character to the right ink edge of the last, after the
advance widths of the characters before it, and from the lowest to the highest ink of all
characters. There is no kerning. It reads the glyphs of the font family with FreeType, when
the family is installed, and of a bundled Helvetica otherwise.

Lean has no font files, so the family is matched by name: a family whose name contains
`times` uses Times, one with `courier` uses Courier, and any other uses Helvetica (Julia's
fallback). A character without metrics (outside ASCII, Latin-1 and a few punctuation
characters) is measured as `n`. See `DEVIATIONS.md`.
-/

namespace TextMetrics

/-- The metrics of one character, in thousandths of an em: advance width and glyph box. -/
structure Glyph where
  advance : Int
  llx : Int
  lly : Int
  urx : Int
  ury : Int
deriving Repr, BEq

/-- The metrics table of a font family (matched by name, see the module documentation) and
weight. -/
def table (family : String) (bold : Bool) : Array (Nat × Int × Int × Int × Int × Int) :=
  let f := family.toLower
  if (f.splitOn "times").length > 1 then
    if bold then FontMetrics.times_bold else FontMetrics.times
  else if (f.splitOn "courier").length > 1 then
    if bold then FontMetrics.courier_bold else FontMetrics.courier
  else if bold then FontMetrics.helvetica_bold else FontMetrics.helvetica

/-- The entry of code point `cp` in a table sorted by code point (binary search). -/
private def find? (t : Array (Nat × Int × Int × Int × Int × Int)) (cp : Nat) : Option Glyph :=
  let rec go (lo hi : Nat) (fuel : Nat) : Option Glyph :=
    match fuel with
    | 0 => none
    | fuel + 1 =>
      if lo ≥ hi then none
      else
        let mid := (lo + hi) / 2
        let (c, a, x0, y0, x1, y1) := t[mid]!
        if c == cp then some ⟨a, x0, y0, x1, y1⟩
        else if c < cp then go (mid + 1) hi fuel
        else go lo mid fuel
  go 0 t.size 32

/-- The metrics of character `c`, or of `n` when the font has none for it. -/
def glyph (family : String) (bold : Bool) (c : Char) : Glyph :=
  let t := table family bold
  (find? t c.toNat).getD ((find? t 'n'.toNat).getD ⟨556, 0, 0, 556, 718⟩)

/-- The ink box `(xmin, ymin, xmax, ymax)` of a text, in ems, with the text starting at the
origin on the baseline (`stringinkbox` of Vizagrams.jl); `none` for the empty text. -/
def ink_box (family : String) (bold : Bool) (s : String) : Option (Float × Float × Float × Float) :=
  match s.toList with
  | [] => none
  | c₀ :: _ =>
    let gs := s.toList.map (glyph family bold)
    let g₀ := glyph family bold c₀
    let gl := gs.getLast?.getD g₀
    -- the advances of all characters but the last
    let adv := (gs.dropLast.map (·.advance)).foldl (· + ·) 0
    let ymin := gs.foldl (fun m g => min m g.lly) g₀.lly
    let ymax := gs.foldl (fun m g => max m g.ury) g₀.ury
    let em (x : Int) : Float := Float.ofInt x / 1000
    some (em g₀.llx, em ymin, em (adv + gl.urx), em ymax)

end TextMetrics
