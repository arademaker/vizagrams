import Test.Helpers

/-! # Tests for `Vizagrams.Mark` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Test

def circle₀ : Geom := .circle 1 ![0, 0]
def circle₁ : Prim := GraphicalPrimitive.mk circle₀
def markCircle : Mark := circle₁

#guard markCircle.flatten.size == 1
#guard gapprox (markCircle.flatten[0]!).geom circle₀
#guard (Mark.mk Nil.mk).flatten.size == 0

-- θ returns a tree: a primitive is a single leaf
#guard match markCircle.θ with | .pure _ => true | _ => false

-- trees of marks: `+` composes, `ℍ * ·` transforms, `flat` renders in order
def shifted : ℍ := (translate ![3, 0] : Mat2Vec2)
def twoCircles : 𝕋 Mark := markCircle + shifted * (markCircle : 𝕋 Mark)
#guard (flat twoCircles).size == 2
#guard gapprox ((flat twoCircles)[1]!).geom (.circle 1 ![3, 0])

/-! ## Marks built from other marks (`MarkZeta`, thesis §4.6) -/

/-- A pair of circles, defined through `ζ` from the `Prim` mark. -/
structure Pair where
  gap : Float

deriving instance TypeName for Pair

instance : MarkZeta Pair := .mk fun p =>
  (markCircle : 𝕋 Mark) + ((translate ![p.gap, 0] : Mat2Vec2) : ℍ) * (markCircle : 𝕋 Mark)

def pair : Mark := Mark.mk (Pair.mk 4)

-- θ keeps the tree structure (a composition), instead of a flat array
#guard match pair.θ with
  | .liftBind .comp k => (match k (1 : Fin 2) with | .liftBind (.act _) _ => true | _ => false)
  | _ => false
#guard pair.flatten.size == 2
#guard gapprox (pair.flatten[1]!).geom (.circle 1 ![4, 0])

-- marks built from marks built from marks: transformations compose through the levels
structure Row where
  n : Nat

deriving instance TypeName for Row

instance : MarkZeta Row := .mk fun r =>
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

/-! ## Leaves keep the types of their marks

A mark keeps its value as a `Dynamic`, which records the name of its type, so each leaf of a
tree can be found by type and read back with `Mark.get?` (`DEVIATIONS.md`, "Marks keep the
name of their type"). Every mark is in `Type`, whatever it holds: a tree, or other marks. -/

/-- The names of the types of the marks at the leaves of a tree, from left to right. -/
def leafTypes : 𝕋 Mark → List Lean.Name
  | .pure m => [m.typeName]
  | .liftBind .comp k => leafTypes (k (0 : Fin 2)) ++ leafTypes (k (1 : Fin 2))
  | .liftBind (.act _) k => leafTypes (k (0 : Fin 1))

def textmark : Marks.TextMark := { text := "a" }

#guard leafTypes ((Prim.circle 1 : Mark) + (Prim.square 1 : Mark)) == [``Prim, ``Prim]
#guard leafTypes (tree₀ + (textmark : Mark) + translate ![1, 0] * tree₀) ==
    [``Prim, ``Marks.TextMark, ``Prim]
#guard leafTypes ((Marks.Arrow.ofXY #[0, 1] #[0, 1] : Mark) + (textmark : Mark)) ==
    [``Marks.Arrow, ``Marks.TextMark]

-- a tree used as a mark is a mark like any other: a circle added to it keeps its type
#guard leafTypes ((Mark.mk twoCircles) + (Prim.circle 1 : Mark)) == [`FreeMonad.𝕋.GraphicalMark.Mark, ``Prim]
#guard ((Mark.mk twoCircles).get? (𝕋 Mark)).map (fun t => (flat t).size) == some 2

-- the value comes back with its type; another type gives `none`
#guard ((textmark : Mark).get? Marks.TextMark).map (·.text) == some "a"
#guard ((textmark : Mark).get? Prim).isNone

-- marks that hold marks: an arrow whose head is a text mark, inside a tree, is still found
def textArrow : Marks.Arrow := { headmark := some (textmark : Mark) }
#guard leafTypes ((circle₁ : Mark) + (textArrow : Mark)) == [``Prim, ``Marks.Arrow]
#guard (((textArrow : Mark).get? Marks.Arrow).bind (·.headmark)).map leafTypes ==
    some [``Marks.TextMark]
