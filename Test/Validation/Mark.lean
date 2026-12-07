import Test.Helpers

/-! # Tests for `Vizagrams.Mark` -/

open GeometricPrimitive GraphicalPrimitive GraphicalMark Test

def circle₀ : Geom := .circle 1 ![0, 0]
def circle₁ : Prim := GraphicalPrimitive.mk circle₀
def markCircle : Mark := circle₁

#guard markCircle.θ.size == 1
#guard gapprox (markCircle.θ[0]!).geom circle₀
#guard (Mark.mk Nil.mk).θ.size == 0
#guard (Mark.mk ()).θ.size == 0
