import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Trail Study" =>
%%%
tag := "gallery-trail-study"
htmlSplit := .never
%%%

This page studies the implementation of the `Trail` mark, after the notebook
`tutorials/trailstudy.ipynb` of Vizagrams.jl. The idea of a trail is to construct a line with a
varying width.

```lean -show
namespace Docs.Gallery.TrailStudy
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks
```

Consider a collection of points `pts` and weights `ws`, which we will represent as the radii of
circles.

```lean
def pts : Array Vec2 :=
  #[![0, 0], ![1.7, 1], ![2, 0], ![2, 1], ![3, 1], ![3, 0]]
def ws : Array Float := #[1, 0.5, 0.4, 0.9, 0.5, 0.5].map (· / 10)

/-- The sum of a list of diagrams. -/
def sum (ds : List (𝕋 Mark)) : 𝕋 Mark := ds.foldr (· + ·) NilD

def circles : 𝕋 Mark :=
  sum ((pts.zip ws).toList.map fun (c, r) =>
    ({ opacity := some 0.2 } : Style) * ((Prim.circle r c : Mark) : 𝕋 Mark))

def d : 𝕋 Mark := circles + (Prim.polyline pts : Mark)
```

```viz
fig d
```

How do we now draw a trail? We start by computing the angle of each segment, and then the
points perpendicular to the lines that touch each circle: one for the first and the last
point, and two, one for each segment, for the points in between.

```lean
/-- The direction of each segment, `pts[i]` to `pts[i+1]`. -/
def angles : Array Float :=
  (Array.range (pts.size - 1)).map fun i =>
    let v := pts[i + 1]! - pts[i]!
    Float.atan2 v.y v.x

/-- The point `w` away from `p`, in the direction `a`. -/
def towards (p : Vec2) (a w : Float) : Vec2 :=
  p + ![w * Float.cos a, w * Float.sin a]

/-- The points `ws[i]` away from each point, at the angle `ang` from the
directions of its segments. -/
def perpendicularPoints (pts : Array Vec2) (ang : Float := π / 2) :
    Array Vec2 :=
  let n := pts.size
  (Array.range n).flatMap fun i =>
    if i == 0 then #[towards pts[0]! (angles[0]! + ang) ws[0]!]
    else if i + 1 == n then #[towards pts[i]! (angles[i - 1]! + ang) ws[i]!]
    else #[towards pts[i]! (angles[i - 1]! + ang) ws[i]!,
           towards pts[i]! (angles[i]! + ang) ws[i]!]

def ptsPos : Array Vec2 := perpendicularPoints pts
def ptsNeg : Array Vec2 := perpendicularPoints pts (-π / 2)

def green : Color := .rgb 0 (128 / 255) 0
def red : Color := .rgb 1 0 0

/-- Small dots of color `c` at the points `ps`. -/
def dots (c : Color) (ps : Array Vec2) : 𝕋 Mark :=
  sum (ps.toList.map fun p =>
    ({ fill_color := some c } : Style) * ((Prim.circle 0.01 p : Mark) : 𝕋 Mark))

def dpts : 𝕋 Mark := d + (dots green ptsPos + dots red ptsNeg)
```

```viz
fig dpts
```

We have the main points to construct our trail. Let us first draw a "sketch" by drawing the
possible line segments: each segment of the line, moved to its left (green) and to its right
(red).

```lean
/-- The segments through the points `ps`, two by two. -/
def segments (ps : Array Vec2) : List (𝕋 Mark) :=
  (List.range (ps.size / 2)).map fun i =>
    ((Prim.polyline #[ps[2 * i]!, ps[2 * i + 1]!] : Mark) : 𝕋 Mark)

def lsp : 𝕋 Mark :=
  ({ stroke_color := some green } : Style) * sum (segments ptsPos)
def lsn : 𝕋 Mark :=
  ({ stroke_color := some red } : Style) * sum (segments ptsNeg)

def sketch : 𝕋 Mark := dpts + lsn + lsp
```

```viz
fig sketch
```

We see that some segments cross each other, while others do not touch. Consider, for example,
the second circle in the drawing (from left to right). In this circle, the green lines do not
meet, while the red ones cross. We want to extend the green lines until they reach each other,
and we want to cut the red lines so they stop as soon as they touch.

Two helper functions do this. The first takes two segments `a₁a₂` and `b₁b₂` and the radius,
and extends them by 5 times the radius: the first segment beyond its final point, the second
before its first. If the two extended segments intersect, it returns the intersection point.
Otherwise, it returns the two points that were not extended. The second gives the point where
the segments meet: where they cross, which cuts them off, or else where their extensions cross.
`Trail.intersects` is the library's intersection of two segments.

```lean
/-- Extend `a₁a₂` past `a₂` and `b₁b₂` before `b₁` by `5 r`: where they
cross, or else `a₂` and `b₁`. -/
def pointLineExtension (r : Float) (a₁ a₂ b₁ b₂ : Vec2) : Array Vec2 :=
  let ae := a₂ + (5 * r) * normalize (a₂ - a₁)
  let be := b₁ - (5 * r) * normalize (b₂ - b₁)
  match Trail.intersects a₂ ae b₁ be with
  | some p => #[p]
  | none => #[a₂, b₁]

/-- Where the segments `a₁a₂` and `b₁b₂` meet, cut off or extended. -/
def extensionOrCutoff (r : Float) (a₁ a₂ b₁ b₂ : Vec2) : Array Vec2 :=
  match Trail.intersects a₁ a₂ b₁ b₂ with
  | some p => #[p]
  | none => pointLineExtension r a₁ a₂ b₁ b₂
```

At each point between the first and the last, the two moved segments that meet there are
joined:

```lean
/-- The points of one side of the trail, with the segments joined. -/
def joined (ps : Array Vec2) : Array Vec2 :=
  let inner := (Array.range (pts.size - 2)).flatMap fun i =>
    extensionOrCutoff ws[i + 1]! ps[2 * i]! ps[2 * i + 1]! ps[2 * i + 2]!
      ps[2 * i + 3]!
  #[ps[0]!] ++ inner ++ #[ps.back!]

def newPtsPos : Array Vec2 := joined ptsPos
def newPtsNeg : Array Vec2 := joined ptsNeg

def sides : 𝕋 Mark :=
  d + dots red newPtsNeg + dots green newPtsPos +
    ({ stroke_color := some green } : Style) *
      ((Prim.polyline newPtsPos : Mark) : 𝕋 Mark) +
    ({ stroke_color := some red } : Style) *
      ((Prim.polyline newPtsNeg : Mark) : 𝕋 Mark)
```

```viz
fig sides
```

At last, we use these points to draw our trail. Let us compare with the version implemented in
Vizagrams, the `Trail` mark, drawn faintly over the circles:

```lean
def trail : 𝕋 Mark :=
  ({ opacity := some 0.1 } : Style) *
    ((({ pts, ws } : Trail) : Mark) : 𝕋 Mark) + d
```

```viz
fig trail
```

Also, note how this matches the line when we use a fixed width.

```lean
def fixed : 𝕋 Mark :=
  ({ fill_opacity := some 1 } : Style) *
    ((({ pts := #[![0, 0], ![1, 3.8], ![2, 0], ![3, 0], ![4, 2]]
         ws := #[0.1] } : Trail) : Mark) : 𝕋 Mark)
```

```viz
fig fixed
```

```lean -show
end Docs.Gallery.TrailStudy
```
