import Test.Helpers

/-! # Tests for `Vizagrams.Style` -/

open Sty

def fillRed : Style := {fill_color := Color.mk 1 0 0}
def fillGreenStrokeBlue : Style := {stroke_color := Color.mk 0 0 1, fill_color := Color.mk 0 1 0}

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
