import Test.Helpers

/-! # Tests for `Vizagrams.Style` -/

open Sty VizBackend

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

private def testFrame : ProofWidgets.Svg.Frame where
  xmin   := -100
  ymin   := -100
  xSize  := 200
  width  := 200
  height := 200

#guard match to_svg_size (.px 15) testFrame with | .px 15 => true | _ => false
#guard match to_svg_size (.abs 0.8) testFrame with | .abs x => x == 0.8 | _ => false
#guard (style_to_svg_size none testFrame).isNone
#guard (style_to_svg_size (some (.px 25)) testFrame).isSome
