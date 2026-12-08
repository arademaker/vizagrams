import Test.Helpers

/-! # Tests for `Vizagrams.Mark` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Test

def circle₀ : Geom := .circle 1 ![0, 0]
def circle₁ : Prim := GraphicalPrimitive.mk circle₀
def markCircle : Mark := circle₁

#guard markCircle.flatten.size == 1
#guard gapprox (markCircle.flatten[0]!).geom circle₀
#guard (Mark.mk Nil.mk).flatten.size == 0
#guard (Mark.mk ()).flatten.size == 0

-- θ returns a tree: a primitive is a single leaf
#guard match markCircle.θ with | .pure _ => true | _ => false

-- trees of marks: `+` composes, `ℍ * ·` transforms, `flat` renders in order
def shifted : ℍ := (translate ![3, 0] : Mat2Vec2)
def twoCircles : 𝕋 Mark := markCircle + shifted * (markCircle : 𝕋 Mark)
#guard (flat twoCircles).size == 2
#guard gapprox ((flat twoCircles)[1]!).geom (.circle 1 ![3, 0])

/-! ## Marks built from other marks (`ofζ`, thesis §4.6) -/

/-- A pair of circles, defined through `ζ` from the `Prim` mark. -/
structure Pair where
  gap : Float

instance : MarkInterface Pair := .ofζ fun p =>
  (markCircle : 𝕋 Mark) + ((translate ![p.gap, 0] : Mat2Vec2) : ℍ) * (markCircle : 𝕋 Mark)

def pair : Mark := Mark.mk (Pair.mk 4)

-- θ keeps the tree structure (a composition), instead of a flat array
#guard match pair.θ with | .comp _ (.act _ _) => true | _ => false
#guard pair.flatten.size == 2
#guard gapprox (pair.flatten[1]!).geom (.circle 1 ![4, 0])

-- marks built from marks built from marks: transformations compose through the levels
structure Row where
  n : Nat

instance : MarkInterface Row := .ofζ fun r =>
  (List.range r.n).foldl
    (fun acc i => acc + ((translate ![0, 10 * i.toFloat] : Mat2Vec2) : ℍ) * (pair : 𝕋 Mark))
    (Mark.mk Nil.mk : 𝕋 Mark)

def row : Mark := Mark.mk (Row.mk 3)
#guard row.flatten.size == 6
#guard gapprox (row.flatten[5]!).geom (.circle 1 ![4, 20])

-- 𝕋 Mark is itself a mark
#guard (Mark.mk twoCircles).flatten.size == 2

-- geometric and style transformations act on marks and trees directly, as (g, id_S) and
-- (id_G, s) (thesis §4.1.4)
def tree₀ : 𝕋 Mark := markCircle
#guard gapprox ((flat (rotate (π / 2) * (translate ![1, 0] * tree₀)))[0]!).geom (.circle 1 ![0, 1])
#guard gapprox ((flat (translate ![2, 0] * markCircle))[0]!).geom (.circle 1 ![2, 0])
#guard ((flat (({fill_color := Sty.Color.rgb 0 1 0} : Sty.Style) * tree₀))[0]!).style.fill_color.map (·.g)
  == some 1
#guard ((flat (({fill_color := Sty.Color.rgb 0 1 0} : Sty.Style) * markCircle))[0]!).style.fill_color.map (·.g)
  == some 1
#guard gapprox ((flat ((translate ![0, 5] : ℍ) * markCircle))[0]!).geom (.circle 1 ![0, 5])
