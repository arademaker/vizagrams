import Test.Helpers

/-! # Tests for `Vizagrams.Text`, the text envelope and `Marks.TextMark` -/

open LinearAlgebra GraphicalPrimitive GeometricPrimitive GraphicalMark FreeMonad Envelope Sty Test

/-- `approx` with a tolerance for computed lengths. -/
def approx' (a b : Float) (ε : Float := 1e-6) : Bool := approx a b ε

/-! ## Ink boxes from the AFM metrics -/

-- `i` in Helvetica: advance 222, box 67 0 155 718; so `iii` spans 67 … 2 · 222 + 155
#guard TextMetrics.ink_box "Helvetica" false "iii" == some (0.067, 0, 0.599, 0.718)
#guard TextMetrics.ink_box "Helvetica" false "" == none
-- the lowest and highest ink of all characters (`p` descends, `H` rises)
#guard (TextMetrics.ink_box "Helvetica" false "Hp").map (·.2.1) == some (-0.207)
-- families are matched by name; any other family is measured as Helvetica
#guard TextMetrics.ink_box "Times New Roman" false "iii" == TextMetrics.ink_box "Times" false "iii"
#guard TextMetrics.ink_box "Times" false "iii" != TextMetrics.ink_box "Helvetica" false "iii"
#guard TextMetrics.ink_box "Georgia" false "abc" == TextMetrics.ink_box "Helvetica" false "abc"
#guard TextMetrics.ink_box "courier" true "abc" == TextMetrics.ink_box "Courier" true "abc"
-- bold metrics differ from regular ones
#guard TextMetrics.ink_box "Helvetica" true "abc" != TextMetrics.ink_box "Helvetica" false "abc"
-- accented letters have metrics; a character without metrics is measured as `n`
#guard TextMetrics.glyph "Helvetica" false 'é' != TextMetrics.glyph "Helvetica" false 'n'
#guard TextMetrics.glyph "Helvetica" false '中' == TextMetrics.glyph "Helvetica" false 'n'

/-! ## Envelopes of text primitives -/

def hp (s : Style := {}) (θ : Float := 0) : Prim := Prim.text ![0, 0] "Horsepower" 10 s θ

-- the ink box scaled by 4/3 of the font size (points), starting at the position (`H`: 77 …)
#guard approx' (envelope_prim (hp) ![-1, 0]) (-(4 / 3 * 10 * 0.077))
-- `middle` centers the ink box on the position, `end` ends it there
#guard approx' (envelope_prim (hp { text_anchor := some .middle }) ![1, 0])
             (envelope_prim (hp { text_anchor := some .middle }) ![-1, 0])
#guard approx' (envelope_prim (hp { text_anchor := some .end }) ![1, 0]) 0
-- rotated by π/2 around the position, the text runs up
#guard approx' (envelope_prim (hp {} (π / 2)) ![0, -1]) (-(4 / 3 * 10 * 0.077))
-- the four corners are rotated (Julia rotates two): 30° gives xmin ≈ −3.90
#guard approx' ((bounding_box_prims #[hp {} (π / 6)]).lower 0) (-3.8975) 1e-3
-- the direction is normalized, as for the other primitives
#guard approx' (envelope_prim (hp) ![-3, 0]) (envelope_prim (hp) ![-1, 0])
#guard approx' (envelope_prim (hp) ![2, -1]) (envelope_prim (hp) (normalize ![2, -1]))
-- all four corners count, also without rotation (Julia only looks at the lower left and the
-- upper right one): towards (1, -1) the farthest point is the lower right corner
#guard
  let b := bounding_box_prims #[hp]
  approx' (envelope_prim (hp) ![1, -1]) ((b.upper 0 - b.lower 1) / Float.sqrt 2)
-- the empty text has no extent
#guard !(Geom.text ![0, 0] "" 10 0 "Helvetica").has_extent
#guard envelope_array? #[Prim.text ![0, 0] "" 10] ![1, 0] == none

-- the text attributes merge like the other attributes of a style
#guard (({ text_anchor := some .middle } : Style) ++ { font_weight := some .bold }).text_anchor
  == some .middle
#guard (({ text_anchor := some .middle } : Style) ++ { text_anchor := some .end }).text_anchor
  == some .end
#guard (({ font_style := some .italic } : Style) ++ { font_weight := some .bold }).font_style
  == some .italic
-- italic text has the widths of upright text (Helvetica-Oblique has Helvetica's metrics)
#guard
  let t (s : Style) : 𝕋 Mark := s * (({ text := "Subtitle" } : Marks.TextMark) : Mark)
  approx' (bounding_box_𝕋 (t { font_style := some .italic })).upper.x
    (bounding_box_𝕋 (t {})).upper.x

/-! ## Text marks -/

open Marks

def tm (a : Anchor) (text : String := "HOH") : 𝕋 Mark := (({ text, anchor := a } : TextMark) : Mark)

-- `c` is centered horizontally; `e` starts at the position, `w` ends there
#guard approx' (bounding_box_𝕋 (tm .c)).lower.x (-(bounding_box_𝕋 (tm .c)).upper.x)
#guard (bounding_box_𝕋 (tm .e)).lower.x ≥ 0
#guard approx' (bounding_box_𝕋 (tm .w)).upper.x 0 1
-- `s` puts the baseline at the position, `n` one font size below it (`H` sits on the
-- baseline, `O` dips 15/1000 below it)
#guard approx' (bounding_box_𝕋 (tm .s "H")).lower.y 0
#guard (bounding_box_𝕋 (tm .n)).upper.y < 0
-- a title is its text mark
#guard approx' (bounding_box_𝕋 ((Title.of "T" 13 : Title) : Mark)).upper.x
             (bounding_box_𝕋 ((({ text := "T", fontsize := 13 } : TextMark)) : Mark)).upper.x
