import Test.Helpers

/-! # Tests for `Vizagrams.VizBackend` (rendering through Illuminate) -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Sty
open VizBackend Test

/-- Illuminate's envelope of a diagram in direction `v` (`none` if empty). -/
def ienv (d : Illuminate.Diagram Illuminate.SVG) (v : Vec2) : Option Float :=
  match d.getEnvelope with
  | .nonempty f => some (f ⟨v.x, v.y⟩)
  | .empty => none

def dirs : List Vec2 := [![1, 0], ![-1, 0], ![0, 1], ![0, -1], normalize ![1, 1]]

/-- The *rendered* geometry (`geom_to_diagram`, before the envelope is overridden) has the same
extent as Vizagrams' envelope in the axis directions, where Illuminate's path envelopes are
exact. This catches orientation/corner mistakes in the translation. Shapes straddle the origin,
since Illuminate's path envelopes always include it. -/
def renders_like_envelope (g : Geom) (ε : Float := 1e-6) : Bool :=
  let d := geom_to_diagram g (.solid {}) { width := 0 } Illuminate.Color.black
  [![1, 0], ![-1, 0], ![0, 1], ![0, -1]].all fun v => match ienv d v with
    | some e => approx e (Envelope.envelope g v) ε
    | none => false

#guard renders_like_envelope (.circle 1 ![0.5, -0.3])
#guard renders_like_envelope (.ellipse 2 1 ![0.5, -0.5])
#guard renders_like_envelope (.rect 5 3 ![0.5, 0.5])
#guard renders_like_envelope (.rect 5 3 ![0.5, 0.5] 0.4)
-- (a rotated ellipse is not compared here: Illuminate's envelope of a rotated ellipse
-- path is approximate; `has_envelope` below checks that ours is used)
#guard renders_like_envelope (.polygon #[![-1, -1], ![3, 0], ![1, 2]])
#guard renders_like_envelope (.regular_polygon 5 ![0.2, 0.1] 2 0.3)
#guard renders_like_envelope (.square 2 ![0.2, 0.1] 0.3)
#guard renders_like_envelope (.line ![-1, -2] ![2, 5])
#guard renders_like_envelope (.polyline #[![-1, 0], ![1, 3], ![4, -1]])
-- Béziers are y-up like everything else (regression: qbezier was not y-flipped)
#guard renders_like_envelope (.qbezier #[![-1, -1], ![2, -1]] #[![1, 2]])
#guard renders_like_envelope (.cbezier #[![-1, -1], ![2, -1]] #[![0, 2], ![2, 2]])
#guard renders_like_envelope (.qbezier #[![-1, -1], ![1, 0], ![2, 2]] #[![0, 2], ![2, -2]])
#guard renders_like_envelope (.cbezier #[![-1, -1], ![1, 0], ![2, 2]]
  #[![0, 2], ![0, 1], ![2, -2], ![3, 0]])
#guard renders_like_envelope (.qbezier_polygon #[![-1, -1], ![1, -1], ![0, 1]]
  #[![0, -2], ![2, 1], ![-2, 1]])
#guard renders_like_envelope (.cbezier_polygon #[![-1, -1], ![1, -1]]
  #[![0, -2], ![0, -2], ![2, 3], ![-2, 3]])
#guard renders_like_envelope (.arc 2 1 ![0.5, 0.5] 0 0 (3 * π / 2)) 1e-2
-- slices around the origin (Illuminate's own envelope always includes the origin)
#guard renders_like_envelope (.slice 2 0 ![0, 0] 1.2 0.7) 1e-2
#guard renders_like_envelope (.slice 2 1 ![0.3, 0.2] 5 2) 1e-2
#guard renders_like_envelope (.slice 2 1 ![0.3, 0.2] (2 * π)) 1e-2

/-- The final diagram carries Vizagrams' exact envelope in every direction, also far from
the origin (Illuminate would include the origin, and approximate curves diagonally). -/
def has_envelope (g : Geom) : Bool :=
  let d := to_diagram #[{ geom := g, style := { fill_color := Color.rgb 1 0 0 } }]
  [![1, 0], ![-1, 0], ![0, 1], ![0, -1], normalize ![1, 1], normalize ![-1, 2]].all fun v =>
    match ienv d v with
    | some e => approx e (Envelope.envelope g v)
    | none => false

#guard has_envelope (.circle 1 ![20, 30])
#guard has_envelope (.rect 4 3 ![10, 20])
#guard has_envelope (.rect 4 3 ![10, 20] 1)
#guard has_envelope (.ellipse 4 3 ![10, 20] 1)
#guard has_envelope (.slice 4 3 ![10, 20] 2 1)
#guard has_envelope (.regular_polygon 7 ![10, 20] 3 1)
#guard has_envelope (.square 3 ![10, 20] 1)
#guard has_envelope (.cbezier_polygon #[![10, 10], ![12, 10]] #[![11, 8], ![11, 8], ![13, 13], ![9, 13]])
#guard has_envelope (.polygon #[![5, 5], ![8, 5], ![6, 9]])
-- stroked primitives are enlarged by half the stroke width
def stroked : Prim :=
  { geom := .circle 1 ![10, 0]
    style := { stroke_color := Color.rgb 0 0 0, stroke_width := StyleSize.abs 0.5 } }
#guard ((ienv (to_diagram #[stroked]) ![1, 0]).map (approx · 11.25)) == some true

-- SVG path data is parsed in diagram units, y up
#guard ((ienv (to_diagram #[{ geom := .path "M 0 0 L 2 0 l 0 3 Z", style := {} }]) ![0, 1]).map
  (approx · 3)) == some true

-- painting order: later primitives are drawn on top
def redThenBlue : 𝕋 Mark :=
  (new_circle 1 ![0, 0] { fill_color := Color.rgb 1 0 0 } : Mark) +
  (new_circle 1 ![1, 0] { fill_color := Color.rgb 0 0 1 } : Mark)
def svg := to_svg redThenBlue
#guard svg.startsWith "<svg"
#guard match (svg.splitOn "rgb(255,0,0)").head?.map (·.length),
             (svg.splitOn "rgb(0,0,255)").head?.map (·.length) with
  | some r, some b => r < b
  | _, _ => false

-- a frame sets the extent of the drawing
def framed := draw redThenBlue (some { xmin := -5, ymin := -2, width := 20, height := 8 })
def framedExtent : List (Option Float) := [![1, 0], ![-1, 0], ![0, 1], ![0, -1]].map (ienv framed)
#guard (framedExtent.zip [15, 5, 6, 2]).all fun (e, x) => (e.map (approx · x)) == some true

-- empty diagrams render without errors
#guard (to_svg (Mark.mk Nil.mk : 𝕋 Mark)).length > 0

-- text: rotation and font family reach the SVG; `to_svg` writes text on its alphabetic
-- baseline, unshifted
#guard ((to_svg (Mark.mk (Prim.text ![0, 0] "hi" 1 {} (π / 2)) : 𝕋 Mark)).splitOn
  "matrix(0,1,-1,0,0,0)").length > 1
#guard ((to_svg (Mark.mk (Prim.text ![0, 0] "hi" 1) : 𝕋 Mark)).splitOn
  "dominant-baseline=\"alphabetic\"").length == 2
#guard ((to_svg (Mark.mk (Prim.text ![0, 0] "hi" 1) : 𝕋 Mark)).splitOn "central").length == 1
#guard ((to_svg (Mark.mk (Prim.mk (.text ![0, 0] "hi" 1 0 "Courier") {}) : 𝕋 Mark)).splitOn
  "Courier").length > 1
-- `font_style` italic is drawn as SVG `font-style="italic"`
#guard ((to_svg (Mark.mk (Prim.mk (.text ![0, 0] "hi" 1 0 "Helvetica")
  { font_style := some .italic }) : 𝕋 Mark)).splitOn "font-style=\"italic\"").length == 2

-- gradients: shapes with `fill_gradient` are filled with the gradient of that id, in
-- diagram units; shapes drawn inside a transform (circle, ellipse) get it in their own frame
def grad : Prim :=
  { geom := .linear_gradient "g" ![5, 0] ![15, 0] #[0, 1] #[Color.rgb 1 0 0, Color.rgb 0 0 1]
    style := {} }
def gradFilled (g : Geom) : Prim := { geom := g, style := { fill_gradient := some "g" } }
#guard ((draw_svg #[grad, gradFilled (.circle 5 ![10, 0])]).renderDiagram 0).contains
  "x1=\"-5\" y1=\"0\" x2=\"5\" y2=\"0\""
#guard ((draw_svg #[grad, gradFilled (.rect 2 10 ![10, 0])]).renderDiagram 0).contains
  "x1=\"5\" y1=\"0\" x2=\"15\" y2=\"0\""
-- the rotated ellipse's frame maps (0, 5) and (0, -5) back to (5, 0) and (15, 0)
#guard ((draw_svg #[grad, gradFilled (.ellipse 5 2 ![10, 0] (π / 2))]).renderDiagram 0).contains
  "y1=\"5\" x2=\"0\" y2=\"-5\""
-- the gradient itself draws nothing and does not change the extent
#guard ((draw_svg #[grad]).renderDiagram 0).contains "<path" == false
#guard ((ienv (to_diagram #[grad, gradFilled (.circle 5 ![10, 0])]) ![-1, 0]).map
  (approx · (-5))) == some true
-- an unknown id falls back to the fill color
def unknownGrad : Prim :=
  { geom := .circle 1 ![0, 0], style := { fill_gradient := some "nope", fill_color := Color.rgb 1 0 0 } }
#guard ((draw_svg #[unknownGrad]).renderDiagram 0).contains "fill=\"rgb(255,0,0)\""

-- in a mark tree, the gradient moves with the shapes it fills, and an outer fill color does
-- not override the shape's own gradient
def gradTree : 𝕋 Mark :=
  scale 2 * (({fill_color := Color.rgb 0 1 0} : Style) *
    ((grad : Mark) + (gradFilled (.rect 2 10 ![10, 0]) : Mark)))
#guard (to_svg gradTree).contains "x1=\"10\" y1=\"0\" x2=\"30\" y2=\"0\""
#guard (to_svg gradTree).contains "url(#grad"

-- default style, as in Vizagrams.jl: closed shapes are filled black, open curves get a black
-- stroke; the primitive's own style wins
def svgOf (g : Geom) (st : Style := {}) : String := (draw_svg #[{ geom := g, style := st }]).renderDiagram 0
#guard (svgOf (.circle 1 ![0, 0])).contains "fill=\"rgb(0,0,0)\""
#guard (svgOf (.polyline #[![0, 0], ![1, 1]])).contains "stroke=\"rgb(0,0,0)\""
#guard (svgOf (.polyline #[![0, 0], ![1, 1]])).contains "fill=\"none\""
#guard (svgOf (.arc 1 1 ![0, 0] 0 0 1)).contains "fill=\"none\""
-- Slice and CBezierPolygon are closed shapes: filled black (Vizagrams.jl: blue / unfilled)
#guard (svgOf (.slice 1 0 ![0, 0] 1)).contains "fill=\"rgb(0,0,0)\""
#guard (svgOf (.cbezier_polygon #[![0, 0], ![1, 0]] #[![0, 1], ![1, 1], ![1, -1], ![0, -1]])).contains
  "fill=\"rgb(0,0,0)\""
#guard (svgOf (.circle 1 ![0, 0]) { fill_color := Color.rgb 1 0 0 }).contains "fill=\"rgb(255,0,0)\""
#guard !(svgOf (.circle 1 ![0, 0])).contains "stroke=\"rgb"

/-! ## Opacity in the Illuminate colors -/

-- the color's alpha times the fill or stroke opacity
#guard (VizBackend.to_icolor ⟨1, 0, 0, 0.5⟩ 0.5).a == 0.25
#guard (VizBackend.to_icolor (Sty.Color.rgb 0 0 1)).a == 1
#guard (VizBackend.to_icolor (Sty.Color.rgb 0 0 1) 2).a == 1

-- `opacity` puts the primitive in a group of that opacity; `fill_opacity` and
-- `stroke_opacity` go to the paint
def svgStyled (s : Style) : String := to_svg (Mark.mk (Prim.circle 1 ![0, 0] s) : 𝕋 Mark)
#guard ((svgStyled { opacity := some 0.5 }).splitOn "opacity=\"0.5\"").length == 2
#guard ((svgStyled { fill_color := some (.rgb 1 0 0), fill_opacity := some 0.3 }).splitOn
  "fill-opacity=\"0.3\"").length == 2
#guard ((svgStyled { stroke_color := some (.rgb 1 0 0), stroke_opacity := some 0.3 }).splitOn
  "stroke-opacity=\"0.3\"").length == 2
-- no opacity, no group
#guard ((svgStyled {}).splitOn "<g opacity").length == 1
