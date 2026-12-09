import Test.Helpers

/-! # Tests for `Vizagrams.Envelope` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Envelope Test

-- envelopes of single geometries
#guard approx (envelope (.circle 1 ![2, 0]) ![1, 0]) 3
#guard approx (envelope (.circle 1 ![2, 0]) ![-1, 0]) (-1)
#guard approx (envelope (.rect 1 2 ![1, 0.5]) ![0, 1]) 1
-- rotated rectangle and ellipse
#guard approx (envelope (.rect 2 2 ![0, 0] (π / 4)) ![1, 0]) (Float.sqrt 2)
#guard approx (envelope (.rect 1 2 ![3, 0] (π / 2)) ![0, 1]) 1
#guard approx (envelope (.ellipse 2 1 ![0, 0] (π / 2)) ![1, 0]) 1
#guard approx (envelope (.ellipse 2 1 ![0, 0] (π / 2)) ![0, -1]) 2
-- text: the ink box of the AFM metrics (`a`: advance 556; `b`: box 58 -15 517 718), scaled
-- by 4/3 of the size and rotated around its start
#guard approx (envelope (.text ![0, 0] "ab" 1) ![1, 0]) (4 / 3 * 1.073) 1e-9
#guard approx (envelope (.text ![0, 0] "ab" 1 (π / 2)) ![0, 1]) (4 / 3 * 1.073) 1e-9
#guard approx (envelope (.text ![0, 0] "ab" 1 (π / 2)) ![-1, 0]) (4 / 3 * 0.718) 1e-9
#guard approx (envelope (.polygon #[![0, 0], ![3, 0], ![0, 4]]) ![1, 0]) 3
-- the direction is normalized
#guard approx (envelope (.circle 1 ![0, 0]) ![5, 0]) 1

-- empty polygon/polyline: no panic, treated as sitting at the origin (regression)
#guard approx (envelope (.polygon #[]) ![1, 0]) 0
#guard approx (envelope (.polyline #[]) ![1, 0]) 0

-- envelope of an array is the max over the elements, even when all are negative (regression)
def farLeft : Prim := Prim.circle 1 ![-10, 0]
#guard approx (envelope_array #[farLeft] ![1, 0]) (-9)
#guard approx (envelope_array #[farLeft, Prim.circle 1 ![-20, 0]] ![1, 0]) (-9)
#guard approx (envelope_array #[] ![1, 0]) 0

-- bounding boxes
def bb := bounding_box_prims #[Prim.circle 1 ![0, 0], Prim.circle 1 ![4, 2]]
#guard vapprox bb.lower ![-1, -1] && vapprox bb.upper ![5, 3]

-- center_prims centers the group, preserving relative positions (regression)
def centered := center_prims #[Prim.circle 1 ![0, 0], Prim.circle 1 ![4, 2]]
#guard gapprox centered[0]!.geom (.circle 1 ![-2, -1])
#guard gapprox centered[1]!.geom (.circle 1 ![2, 1])

-- layout: `→` places the second diagram to the right, touching the first
def a : 𝕋 Mark := (Prim.circle 1 ![0, 0] : Mark)
def b : 𝕋 Mark := (Prim.circle 2 ![0, 0] : Mark)
#guard gapprox (flat (a → b))[1]!.geom (.circle 2 ![3, 0])
#guard gapprox (flat (a →[1] b))[1]!.geom (.circle 2 ![4, 0])
#guard gapprox (flat (a ↑ b))[1]!.geom (.circle 2 ![0, 3])
-- layout works for diagrams entirely left of the origin (regression)
def l : 𝕋 Mark := (farLeft : Mark)
#guard gapprox (flat (l → a))[1]!.geom (.circle 1 ![-8, 0])

-- arcs include their end point (regression: the last sample stopped short of `final`)
#guard approx (envelope (.arc 1 1 ![0, 0] 0 0 (π / 2)) ![0, 1]) 1 1e-9
#guard approx (envelope (.arc 2 1 ![0, 0] 0 0 (3 * π / 2)) ![0, -1]) 1 1e-3

-- slice: a quarter pie starting downwards, i.e. spanning the angles [-π/2, 0]
#guard approx (envelope (.slice 1 0 ![0, 0] (π / 2)) ![1, 0]) 1
#guard approx (envelope (.slice 1 0 ![0, 0] (π / 2)) ![0, -1]) 1
#guard approx (envelope (.slice 1 0 ![0, 0] (π / 2)) ![0, 1]) 0
#guard approx (envelope (.slice 1 0 ![0, 0] (π / 2)) ![-1, 0]) 0
#guard approx (envelope (.slice 1 0 ![0, 0] (π / 2)) ![1, -1]) 1
-- annular: the inner radius bounds it in the opposite direction
#guard approx (envelope (.slice 2 1 ![0, 0] (π / 2)) ![-1, 1]) (-(Float.sqrt 2) / 2)

-- regular polygons: an odd one has a vertex up, an even one a side at the bottom
#guard approx (envelope (.regular_polygon 3 ![0, 0] 1) ![0, 1]) 1
#guard approx (envelope (.regular_polygon 3 ![0, 0] 1) ![0, -1]) 0.5
#guard approx (envelope (.regular_polygon 4 ![0, 0] 1) ![0, -1]) (Float.sqrt 2 / 2)
#guard approx (envelope (.square 2 ![0, 0]) ![1, 0]) 1
#guard approx (envelope (.square 2 ![0, 0] (π / 4)) ![1, 0]) (Float.sqrt 2)

-- Bézier curves: exact envelopes (`quadbeziermax` / `cubicbeziermax` in Vizagrams.jl)
#guard approx (envelope (.qbezier #[![0, 0], ![2, 0]] #[![1, 2]]) ![0, 1]) 1
#guard approx (envelope (.cbezier #[![0, 0], ![1, 0]] #[![0, 1], ![1, 1]]) ![0, 1]) 0.75
#guard approx (envelope (.qbezier #[![0, 0], ![2, 0], ![4, 0]] #[![1, 2], ![3, -2]]) ![0, -1]) 1
-- a closed curve also has its last segment, back to the first base point
#guard approx (envelope (.qbezier_polygon #[![0, 0], ![2, 0]] #[![1, -2], ![1, 4]]) ![0, 1]) 2
#guard approx (envelope (.qbezier #[![0, 0], ![2, 0]] #[![1, -2], ![1, 4]]) ![0, 1]) 0
-- missing control points end the curve early instead of failing
#guard approx (envelope (.cbezier #[![0, 0], ![1, 0], ![5, 5]] #[![0, 1], ![1, 1]]) ![1, 0]) 1

-- gradients have no extent: they are skipped by envelopes and bounding boxes
def gradPrim : Prim := { geom := new_linear_gradient (pts := #[![-50, -50], ![50, 50]]), style := {} }
def circlePrim : Prim := Prim.circle 1 ![10, 0]
#guard approx (envelope_array #[gradPrim, circlePrim] ![-1, 0]) (-9)
#guard approx (envelope_array #[gradPrim] ![1, 0]) 0
#guard vapprox (bounding_box_prims #[gradPrim, circlePrim]).lower ![9, -1]
#guard vapprox (bounding_box_prims #[gradPrim]).upper ![0, 0]
-- a gradient has no extent: placing it next to something (or something next to it) does not
-- move it, as Julia's `beside` with an empty diagram
#guard gapprox (envelope_position (.circle 1 ![0, 0]) ![1, 0] gradPrim.geom) gradPrim.geom
#guard gapprox (envelope_position gradPrim.geom ![1, 0] (.circle 1 ![0, 0])) (.circle 1 ![0, 0])
#guard (envelope_array? #[gradPrim] ![1, 0]).isNone
