import Test.Helpers

/-! # Tests for the legends, the axis marks and `bright`

The drawings are compared with Vizagrams.jl in the golden tests (`legend_*`, and
`yaxis_linear` and `axes_plot`, drawn with the `XAxis` and `YAxis` marks). These check the
structure of legends and axis marks, marks of other types in them, and the layout helpers. -/

open LinearAlgebra GraphicalPrimitive GeometricPrimitive GraphicalMark FreeMonad Envelope Sty Test
open DataTable (Value)

def sx : Encodings.Scale := .linear { domain := (0, 10), codomain := (0, 300) }
def colors : Encodings.Scale := .categoricalColor
  (Scales.CategoricalColor.between #[.string "a", .string "b", .string "c"] (.rgb 1 0 0) (.rgb 0 0 1))

def legendFlat (l : Marks.Legend) : Array Prim := flat ((l : Mark) : 𝕋 Mark)

/-! ## Layout helpers -/

-- `bright`: the translation that puts a square of side 2 right of a square of side 2, then `g`
#guard
  let a : 𝕋 Mark := (Prim.square 2 : Mark)
  mapprox (bright a a (translate ![3, 0.5])) (translate ![5, 0.5])
-- with an empty diagram: just `g`
#guard mapprox (bright NilD (Prim.square 2 : Mark) (translate ![3, 0.5])) (translate ![3, 0.5])
-- the bounding box as a rectangle; nothing for an empty diagram
#guard
  let d : 𝕋 Mark := (Prim.circle 1 ![2, 3] : Mark)
  let b := bounding_box_𝕋 (rectboundingbox d)
  vapprox b.lower ![1, 2] && vapprox b.upper ![3, 4]
#guard (flat (rectboundingbox NilD)).isEmpty

#guard Legends.linspace 0 1 5 == #[0, 0.25, 0.5, 0.75, 1]
#guard Legends.linspace 2 7 1 == #[2]

/-! ## Legends -/

-- a categorical legend: the title, then a mark and a label per category
#guard (legendFlat { scale := colors, fmark := Marks.Legend.color_circle, title := "t" }).size ==
  1 + 3 * 2
-- each mark has the color of its category
#guard
  let ps := legendFlat { scale := colors, fmark := Marks.Legend.color_circle }
  (ps.filterMap fun p => match p.geom with
    | .circle .. => p.style.fill_color.map Color.to_hex
    | _ => none) == #["#FF0000", "#800080", "#0000FF"]
-- a linear legend has `n` entries
#guard (legendFlat { scale := sx, fmark := Marks.Legend.size_circle, n := 4 }).size == 1 + 4 * 2
-- a color bar: 20 rectangles and 3 labels
#guard
  let sc : Encodings.Scale := .linearColor (Scales.LinearColor.between (0, 1) (.rgb 1 1 1) (.rgb 0 0 0))
  (legendFlat { scale := sc, fmark := Marks.Legend.size_circle }).size == 1 + 20 + 3
-- an identity scale: only the title
#guard (legendFlat { scale := .identity, fmark := Marks.Legend.size_circle, title := "t" }).size == 1
-- the entries are below the title, which starts at the left edge of the entries
#guard
  let ps := legendFlat { scale := colors, fmark := Marks.Legend.color_circle, title := "Origin" }
  let title := bounding_box_prims #[ps[0]!]
  let body := bounding_box_prims (ps.extract 1 ps.size)
  approx title.lower.x body.lower.x 1e-9 && body.upper.y < title.lower.y

-- entries that are text marks: a `LegendOf TextMark`, added to other marks
def letters : Marks.LegendOf Marks.TextMark :=
  { scale := colors, fmark := fun v => { text := toString v, fontsize := 5 } }
#guard (flat (((letters : Mark) : 𝕋 Mark) + (Prim.circle 1 : Mark))).size == 1 + 3 * 2 + 1

/-! ## Axis marks -/

-- the `XAxis` mark draws what `inferxaxis` draws
#guard
  let m : 𝕋 Mark.{0} := (({ scale := sx, title := "Horsepower" } : Marks.XAxis) : Mark)
  let d : 𝕋 Mark.{0} := Axes.inferxaxis sx (title := "Horsepower")
  let (a, b) := (bounding_box_𝕋 m, bounding_box_𝕋 d)
  (flat m).size == (flat d).size && vapprox a.lower b.lower && vapprox a.upper b.upper
-- the `YAxis` mark: title `y` and a 4 × 1 tick mark by default
#guard
  let m : 𝕋 Mark.{0} := (({ scale := sx } : Marks.YAxis) : Mark)
  let d : 𝕋 Mark.{0} := Axes.inferyaxis sx
  let (a, b) := (bounding_box_𝕋 m, bounding_box_𝕋 d)
  (flat m).size == (flat d).size && vapprox a.lower b.lower && vapprox a.upper b.upper
#guard ({ scale := sx } : Marks.YAxis).title == "y"
-- another tick mark: a circle at each of the 5 ticks (0, 2.5, 5, 7.5, 10)
#guard
  let m : 𝕋 Mark.{0} := (({ scale := sx, nticks := 5, tickmark := some (Prim.circle 2) } :
    Marks.XAxis) : Mark)
  ((flat m).filter fun p => match p.geom with | .circle .. => true | _ => false).size == 5
-- a title of another type: a text mark replaced by an arrow
def arrowTitled : Marks.XAxisOf Prim Marks.Arrow Marks.Arrow :=
  { scale := sx, titlemark := some { pts := #[![0, 0], ![20, 0]], headsize := 0 } }
#guard (flat (((arrowTitled : Mark) : 𝕋 Mark))).all fun p => match p.geom with
  | .text _ c .. => c != "x"
  | _ => true

/-! ## Lifted pieces

The default pieces of arrows, axes and legends are lifted with `Mark.ulift`, which wraps
their type in `ULift` even in universe 0: a search by type must look through `ULift` (plan
5d). -/

example : ((Mark.mk (Prim.circle 1)).ulift : Mark.{0}).T = ULift Prim := rfl
