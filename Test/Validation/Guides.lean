import Test.Helpers

/-! # Tests for the guides: `Marks.Frame`, `Marks.Grid` and the axes

The drawings are compared with Vizagrams.jl in the golden tests (`frame_*`, `grid_*`,
`xaxis_*`, `yaxis_*`, `axes_plot`). These check the tick values and labels (the expected
values come from Vizagrams.jl's `get_tickvalues` and `showoff`), the cases where the port
differs on purpose (`DEVIATIONS.md`), and the dash attribute of styles. -/

open LinearAlgebra GraphicalPrimitive GeometricPrimitive GraphicalMark FreeMonad Envelope Sty Test
open DataTable (Value)

def frameFlat (f : Marks.Frame) : Array Prim := flat ((f : Mark) : 𝕋 Mark)
def gridFlat (g : Marks.Grid) : Array Prim := flat ((g : Mark) : 𝕋 Mark)

/-! ## Frame -/

-- one rectangle from the origin to the size, light grey border 1 px wide, no fill
#guard
  let ps := frameFlat { size := (300, 200) }
  let b := bounding_box_prims ps
  ps.size == 1 && b.lower == ![0, 0] && b.upper == ![300, 200]
#guard
  let p := (frameFlat {})[0]!
  p.style.stroke_color.map Color.to_hex == some "#D3D3D3" && p.style.fill_opacity == some 0 &&
    p.style.stroke_width == some (.px 1)
-- the frame's own style overrides the default one
#guard
  let p := (frameFlat { style := { stroke_color := some (.rgb 0 0 1) } })[0]!
  p.style.stroke_color.map Color.to_hex == some "#0000FF" && p.style.fill_opacity == some 0

/-! ## Grid -/

-- one line per position, of length `l` in the direction `angle`
#guard (gridFlat { positions := #[![0, 0], ![10, 0], ![20, 0]], l := 5 }).size == 3
#guard
  let b := bounding_box_prims (gridFlat { positions := #[![0, 0], ![0, 10]], l := 30, angle := 0 })
  vapprox b.lower ![0, 0] && vapprox b.upper ![30, 10]
#guard
  let b := bounding_box_prims (gridFlat { positions := #[![2, 3]], l := 4 })
  vapprox b.lower ![2, 3] 1e-12 && vapprox b.upper ![2, 7] 1e-12
-- grey, dotted (the closest pattern to Julia's dash array `2`), 0.8 px, opacity 0.6
#guard
  let p := (gridFlat {})[0]!
  p.style.stroke_color.map Color.to_hex == some "#808080" && p.style.stroke_dash == some .dotted &&
    p.style.stroke_width == some (.px 0.8) && p.style.opacity == some 0.6
-- no positions: the empty diagram (Julia fails)
#guard (gridFlat { positions := #[] }).isEmpty

/-! ## Dashes in styles -/

-- the right-hand style wins, as for the other attributes
#guard (({ stroke_dash := some .dashed } : Style) ++ { stroke_dash := some .dotted }).stroke_dash ==
  some .dotted
#guard (({ stroke_dash := some .dashed } : Style) ++ {}).stroke_dash == some .dashed

/-! ## Tick values and labels -/

def sx : Encodings.Scale := .linear { domain := (0, 10), codomain := (0, 300) }
def sy : Encodings.Scale := .linear { domain := (10, 46), codomain := (0, 200) }

-- a linear scale: round numbers over the domain, written by `showoff`
#guard Axes.get_tickvalues sx ==
  ((#[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10] : Array Float).map Value.float,
    #["0", "1", "2", "3", "4", "5", "6", "7", "8", "9", "10"])
-- only the values inside the codomain: 50 is past the end of `sy`
#guard (Axes.get_tickvalues sy 5).2 == #["10", "20", "30", "40"]
-- given values: the labels share their number of decimals; 12 is outside the codomain
#guard (Axes.get_tickvalues sx (tickvalues := some #[.float 0, .float 2.5, .float 12])).2 ==
  #["0.0", "2.5"]
-- given labels are used as they are
#guard (Axes.get_tickvalues sy 5 (ticktexts := some #["a", "b"])).2 == #["a", "b"]
-- a categorical scale: its domain, written as Julia's `string` writes it
#guard (Axes.get_tickvalues (.categorical { domain := #[.string "USA", .string "Japan"] })).2 ==
  #["USA", "Japan"]
#guard (Axes.get_tickvalues (.categorical { domain := #[.int 4, .int 6, .int 8] })).2 ==
  #["4", "6", "8"]
#guard (Axes.get_tickvalues (.categorical { domain := #[.float 4, .float 6.5, .float 8] })).2 ==
  #["4.0", "6.5", "8.0"]
-- the identity scale has no tick values (Julia fails)
#guard (Axes.get_tickvalues .identity).1.isEmpty

-- whole floats, as Julia's `string.([-3.0, 100000.0, 1e6, 1.5e7, 123456789.0, 1e14, -0.0])`
#guard (#[-3, 100000, 1e6, 1.5e7, 123456789, 1e14, -0.0].map (Axes.julia_string ∘ .float)) ==
  #["-3.0", "100000.0", "1.0e6", "1.5e7", "1.23456789e8", "1.0e14", "-0.0"]
#guard Axes.julia_string (.bool true) == "true"

/-! ## Axes -/

-- the x axis: the line, the ticks and their labels below it, the title below them
#guard
  let b := bounding_box_𝕋 (Axes.inferxaxis sx (title := "Horsepower") : 𝕋 Mark.{0})
  approx b.upper.y 0.5 1e-9 && b.lower.y < -25 && approx b.lower.x (-2.25) 0.1
-- the y axis: everything is on the left of the line
#guard
  let b := bounding_box_𝕋 (Axes.inferyaxis sy (titleangle := π / 2) (nticks := 5) : 𝕋 Mark.{0})
  b.upper.x < 0.1 && b.lower.x < -25 && approx b.upper.y 200.15 1e-9
-- a scale without positions and no axis length: no line, no ticks, only the title
#guard
  let d : 𝕋 Mark.{0} := Axes.inferxaxis .identity (title := "t")
  (flat d).size == 1
