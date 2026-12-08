import Test.Helpers

/-! # Tests for `Vizagrams.Style` -/

open Sty

def fillRed : Style := {fill_color := Color.rgb 1 0 0}
def fillGreenStrokeBlue : Style := {stroke_color := Color.rgb 0 0 1, fill_color := Color.rgb 0 1 0}

-- the right-hand style wins on conflicting attributes
#guard (fillRed ++ fillGreenStrokeBlue).fill_color.map (·.g) == some 1
#guard (fillGreenStrokeBlue ++ fillRed).fill_color.map (·.r) == some 1
-- non-conflicting attributes are kept
#guard (fillGreenStrokeBlue ++ fillRed).stroke_color.map (·.b) == some 1
-- the empty style is neutral
#guard ((default : Style) ++ fillRed).fill_color.map (·.r) == some 1
#guard (fillRed ++ (default : Style)).fill_color.map (·.r) == some 1

-- sizes
#guard (StyleSize.px 15) == .px 15
#guard (StyleSize.abs 0.8) != .px 1

-- the fill is one attribute: a fill color on the right replaces a gradient on the left, and
-- the other way round
def fillGrad : Style := {fill_gradient := some "g"}
#guard (fillGrad ++ fillRed).fill_gradient.isNone
#guard (fillGrad ++ fillRed).fill_color.map (·.r) == some 1
#guard (fillRed ++ fillGrad).fill_color.isNone
#guard (fillRed ++ fillGrad).fill_gradient == some "g"
-- a style without fill keeps the left one
#guard (fillGrad ++ ({stroke_color := Color.rgb 0 0 1} : Style)).fill_gradient == some "g"

/-! ## Opacity -/

-- opacities override, as the other attributes (Julia merges the style dictionaries)
def faded : Style := {opacity := some 0.2, fill_opacity := some 0.5}
#guard (faded ++ ({opacity := some 0.8} : Style)).opacity == some 0.8
#guard (({opacity := some 0.8} : Style) ++ faded).opacity == some 0.2
#guard (faded ++ fillRed).fill_opacity == some 0.5
#guard (faded ++ fillRed).opacity == some 0.2
-- a fill opacity is not part of the fill: a new fill color keeps it
#guard (faded ++ fillRed).fill_color.map (·.r) == some 1
#guard (fillGrad ++ ({fill_opacity := some 0} : Style)).fill_gradient == some "g"
#guard (({stroke_opacity := some 0.3} : Style) ++ fillGreenStrokeBlue).stroke_opacity == some 0.3

/-! ## Colors with alpha -/

-- opaque by default; `#RRGGBB` when opaque, `#RRGGBBAA` otherwise
#guard (Color.rgb 1 0 0).a == 1
#guard (Color.rgb 1 0 0).to_hex == "#FF0000"
#guard (⟨1, 0, 0, 128 / 255⟩ : Color).to_hex == "#FF000080"
#guard Color.transparent.to_hex == "#00000000"
-- reading both forms
#guard (Color.of_hex? "#FF000080").map (·.to_hex) == some "#FF000080"
#guard (Color.of_hex? "#ff0000").map (·.a) == some 1
#guard (Color.of_hex? "00000000") == some Color.transparent
#guard (Color.of_hex? "#FF00008").isNone
