import Test.Helpers

/-! # Tests for `Vizagrams.LinearAlgebra` -/

open LinearAlgebra Test

def v₁ : Vec2 := ![5.0, 3.0]
def v₂ : Vec2 := ![2.0, 6.0]

-- inner product, norms
#guard approx ⟪v₁, v₁⟫ 34
#guard approx ⟪v₁, v₂⟫ ⟪v₂, v₁⟫
#guard approx ⟪v₁, v₂⟫ 28
#guard approx ‖v₁‖² 34
#guard approx ‖v₁‖ (Float.sqrt 34)
#guard vapprox ((5 : Float) * v₁ + v₁) ![30, 18]
#guard vapprox ((2 : Float) • v₁ - v₁) v₁
#guard vapprox (e₁ + e₂) ![1, 1]

-- normalize
#guard approx ‖(normalize v₁)‖ 1
#guard vapprox (normalize null_vec2) null_vec2
#guard vapprox (normalize ![0.5, 0]) e₁

-- distance, projection, perpendicular
#guard approx d(![0, 0], ![3, 4]) 5
#guard vapprox (projection v₁ e₁) ![5, 0]
#guard vapprox (perpendicular e₁) e₂
#guard approx (angle_between e₁ e₂) (π / 2)

-- matrices
def A₁ : Mat2 := !![2.0, 6.0; 7.0, 3.0]
#guard (A₁ ∘ₘ 1) 0 1 == 6 && (A₁ ∘ₘ 1) 1 0 == 7
#guard vapprox (A₁ @ e₁) ![2, 7]

-- affine maps
#guard vapprox (rotate π ▷ v₁) ![-5, -3]
#guard vapprox (translate ![1, 2] ▷ v₁) ![6, 5]
#guard vapprox (scale 2 ▷ v₁) ![10, 6]
#guard vapprox (reflect 0 ▷ ![1, 1]) ![1, -1]
-- composition: (f ∘ₜ g) x = f (g x)
#guard vapprox ((translate ![1, 0] ∘ₜ scale 2) ▷ v₁) (translate ![1, 0] ▷ (scale 2 ▷ v₁))
#guard mapprox (identity ∘ₜ rotate 1) (rotate 1)
#guard mapprox (rotate 1 ∘ₜ identity) (rotate 1)
#guard mapprox ((rotate 1 ∘ₜ translate v₁) ∘ₜ scale 3) (rotate 1 ∘ₜ (translate v₁ ∘ₜ scale 3))

-- polar coordinates
#guard vapprox (from_polar 2 (π / 2)) ![0, 2]
#guard approx (to_polar ![0, 2]).1 2 && approx (to_polar ![0, 2]).2 (π / 2)

-- predicates
#guard preserves_orientation (rotate 0.3)
#guard !preserves_orientation (reflect 0.3)
#guard is_orthogonal e₁ e₂
