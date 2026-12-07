import Test.Helpers

/-! # Tests for `Vizagrams.Geom` and `Vizagrams.Prim` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive Sty ProofWidgets.Svg Test

def g₁ : Geom := .circle 1 ![0, 0]
def s₁ : Style := {fill_color := Color.mk 0 1 0}
def p₁ : Prim := {geom := g₁, style := s₁}
def p₂ : Prim := Prim.line ![0, 0] ![1, 1]
def f : Mat2Vec2 := {A := !![2, 0; 0, 2], b := ![1, 0]}

-- ψ ∘ ϕ is the identity on (unrotated) geometries
#guard [Geom.line ![0, 0] ![1, 2], .circle 2 ![1, 1], .ellipse 2 1 ![0, 3], .rect ![1, 1] 2 3,
        .polygon #[![0, 0], ![1, 0], ![0, 1]], .text ![1, 1] "a" 2,
        .arc 2 1 ![0, 0] 0.3 0.1 2.0].all fun g => gapprox (ψ (ϕ g)) g

-- transformations act on geometry, not style
#guard gapprox (f * p₁).geom (.circle 2 ![1, 0])
#guard (f * p₁).style.fill_color.map (·.g) == some 1
#guard gapprox (translate ![1, 1] * Geom.line ![0, 0] ![1, 1]) (.line ![1, 1] ![2, 2])
#guard gapprox (rotate (π / 2) * Geom.circle 1 ![1, 0]) (.circle 1 ![0, 1])

-- style application: the primitive's own style wins
#guard (({fill_color := Color.mk 1 0 0} : Style) * p₁ : Prim).style.fill_color.map (·.g) == some 1
#guard (({stroke_color := Color.mk 1 0 0} : Style) * p₁ : Prim).style.stroke_color.isSome

-- composition with ⊕ concatenates in order
#guard (p₁ ⊕ p₂).size == 2
#guard ((p₁ ⊕ p₂) ⊕ (p₂ ⊕ p₁)).size == 4
#guard gapprox ((p₂ ⊕ p₁)[0]!).geom p₂.geom
#guard ((f * (p₁ ⊕ p₂) : Array Prim).map (·.geom)).size == 2
