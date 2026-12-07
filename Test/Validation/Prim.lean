import Test.Helpers

/-! # Tests for `Vizagrams.Geom` and `Vizagrams.Prim` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive Sty Test

def g₁ : Geom := .circle 1 ![0, 0]
def s₁ : Style := {fill_color := Color.mk 0 1 0}
def p₁ : Prim := {geom := g₁, style := s₁}
def p₂ : Prim := Prim.line ![0, 0] ![1, 1]
def f : Mat2Vec2 := {A := !![2, 0; 0, 2], b := ![1, 0]}

-- ψ ∘ ϕ is the identity
#guard [Geom.line ![0, 0] ![1, 2], .circle 2 ![1, 1], .ellipse 2 1 ![0, 3], .rect 3 2 ![1, 1],
        .ellipse 2 1 ![0, 3] 0.7, .rect 3 2 ![1, 1] (-2.5),
        .polygon #[![0, 0], ![1, 0], ![0, 1]], .text ![1, 1] "a" 2,
        .arc 2 1 ![0, 0] 0.3 0.1 2.0].all fun g => gapprox (ψ (ϕ g)) g

-- transformations act on geometry, not style
#guard gapprox (f * p₁).geom (.circle 2 ![1, 0])
#guard (f * p₁).style.fill_color.map (·.g) == some 1
#guard gapprox (translate ![1, 1] * Geom.line ![0, 0] ![1, 1]) (.line ![1, 1] ![2, 2])
#guard gapprox (rotate (π / 2) * Geom.circle 1 ![1, 0]) (.circle 1 ![0, 1])

-- rectangles and ellipses keep their rotation (regression: rotating a rect gave an
-- axis-aligned one)
#guard gapprox (rotate (π / 4) * Geom.rect 1 2 ![0, 0]) (.rect 1 2 ![0, 0] (π / 4))
#guard gapprox (rotate (π / 2) * Geom.rect 1 2 ![1, 0]) (.rect 1 2 ![0, 1] (π / 2))
#guard gapprox (rotate (π / 2) * Geom.ellipse 2 1 ![1, 0]) (.ellipse 2 1 ![0, 1] (π / 2))
#guard gapprox (scale 2 * Geom.rect 1 2 ![1, 1] 0.3) (.rect 2 4 ![2, 2] 0.3)
-- a reflection keeps the same region
#guard gapprox (({A := !![1, 0; 0, -1], b := ![0, 0]} : Mat2Vec2) * Geom.rect 1 2 ![1, 1]) (.rect 1 2 ![1, -1])
#guard gapprox (rect_from_corner ![0, 0] 2 1) (.rect 1 2 ![1, 0.5])

-- text keeps its rotation and its size scales (regression: both were ignored)
#guard gapprox (ψ (ϕ (Geom.text ![1, 2] "ab" 3 0.4 "Courier"))) (.text ![1, 2] "ab" 3 0.4 "Courier")
#guard gapprox (rotate (π / 2) * Geom.text ![1, 0] "ab" 2) (.text ![0, 1] "ab" 2 (π / 2))
#guard gapprox (scale 2 * Geom.text ![1, 1] "ab" 2) (.text ![2, 2] "ab" 4)

-- style application: the primitive's own style wins
#guard (({fill_color := Color.mk 1 0 0} : Style) * p₁ : Prim).style.fill_color.map (·.g) == some 1
#guard (({stroke_color := Color.mk 1 0 0} : Style) * p₁ : Prim).style.stroke_color.isSome

-- composition with ⊕ concatenates in order
#guard (p₁ ⊕ p₂).size == 2
#guard ((p₁ ⊕ p₂) ⊕ (p₂ ⊕ p₁)).size == 4
#guard gapprox ((p₂ ⊕ p₁)[0]!).geom p₂.geom
#guard ((f * (p₁ ⊕ p₂) : Array Prim).map (·.geom)).size == 2

-- slices (`Slice(rmajor, rminor, c, ang, θ)` of Vizagrams.jl)
#guard gapprox (ψ (ϕ (Geom.slice 2 1 ![1, 1] 1.2 0.5))) (.slice 2 1 ![1, 1] 1.2 0.5)
#guard gapprox (ψ (ϕ (Geom.slice 2 0 ![0, 0] 4.5 3))) (.slice 2 0 ![0, 0] 4.5 3)
#guard gapprox (rotate (π / 2) * Geom.slice 2 1 ![1, 0] 1) (.slice 2 1 ![0, 1] 1 (π / 2))
#guard gapprox (scale 2 * Geom.slice 2 1 ![1, 0] 1 0.5) (.slice 4 2 ![2, 0] 1 0.5)
-- a reflection across the y axis maps the slice [θ, θ + ang] to [-θ - ang, -θ]
-- (regression check for the extra orientation point)
#guard gapprox ((reflect (π / 2)) * Geom.slice 1 0 ![0, 0] 1 0.5) (.slice 1 0 ![0, 0] 1 (2 * π - 1.5))

-- regular polygons and squares (`RegularPolygon(n, c, r, θ)`, `Square(l, c, θ)` of Vizagrams.jl)
#guard gapprox (ψ (ϕ (Geom.regular_polygon 5 ![1, 2] 2 0.3))) (.regular_polygon 5 ![1, 2] 2 0.3)
#guard gapprox (ψ (ϕ (Geom.regular_polygon 6 ![1, 2] 2 0.2))) (.regular_polygon 6 ![1, 2] 2 0.2)
#guard gapprox (rotate (π / 2) * Geom.regular_polygon 3 ![1, 0] 1) (.regular_polygon 3 ![0, 1] 1 (π / 2))
#guard gapprox (scale 2 * Geom.regular_polygon 4 ![1, 0] 1) (.regular_polygon 4 ![2, 0] 2)
#guard gapprox (ψ (ϕ (Geom.square 2 ![1, 2] 0.4))) (.square 2 ![1, 2] 0.4)
#guard gapprox (rotate (π / 2) * Geom.square 2 ![1, 0]) (.square 2 ![0, 1] (π / 2))

-- Bézier curves are covariant: transformations move all their points
#guard gapprox (translate ![1, 0] * Geom.qbezier #[![0, 0], ![2, 0]] #[![1, 1]])
  (.qbezier #[![1, 0], ![3, 0]] #[![2, 1]])
#guard gapprox (ψ (ϕ (Geom.cbezier_polygon #[![0, 0], ![1, 0]] #[![0, 1], ![1, 1], ![2, 2], ![3, 3]])))
  (.cbezier_polygon #[![0, 0], ![1, 0]] #[![0, 1], ![1, 1], ![2, 2], ![3, 3]])
