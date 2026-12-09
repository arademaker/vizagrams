/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Trail

Port of `marks/trail.jl` of Vizagrams.jl.

A trail is a line of varying width: the polygon around the line through `pts`, `ws[i]` away
from it on each side at the point `pts[i]`. A single width `#[w]` is the width at every
point.

The polygon is built as in Julia: each segment of the line is moved `ws` to its left and to
its right, and the moved segments that meet at a point are joined where they cross, cut off
if they cross, extended by five times the width there if they cross only after that, and
left as they are otherwise.

| Vizagrams.jl | Lean |
|---|---|
| `Trail(; pts = [[0, 0], [1, 1]], ws = 1)`, `Trail(pts, ws)` | `{ pts, ws : Trail }` |
| `ws = w`, `ws = [w₁, …, wₙ]` | `ws := #[w]`, `ws := #[w₁, …, wₙ]` |
| `intersects(a::Line, b::Line)` | `Trail.intersects a₁ a₂ b₁ b₂` |

Differences from Vizagrams.jl (see `DEVIATIONS.md`, "Trails"):
- Julia asserts that there is one width or one per point; here a point without a width
  takes the last width, extra widths are not used, and a trail without widths draws nothing.
- Julia fails on a trail of fewer than two points; here it draws nothing.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra

namespace Marks

/-- A trail (`Trail` of Julia): the line through `pts`, `ws[i]` wide on each side at
`pts[i]`. -/
structure Trail where
  pts : Array Vec2 := #[![0, 0], ![1, 1]]
  ws : Array Float := #[1]
deriving TypeName

namespace Trail

/-- The point where the segments `a₁a₂` and `b₁b₂` cross, if they do and are not parallel
(`intersects(a::Line, b::Line)` of Julia). -/
def intersects (a₁ a₂ b₁ b₂ : Vec2) : Option Vec2 :=
  let den := (b₂.y - b₁.y) * (a₂.x - a₁.x) - (b₂.x - b₁.x) * (a₂.y - a₁.y)
  if den == 0 then none else
  let ua := ((b₂.x - b₁.x) * (a₁.y - b₁.y) - (b₂.y - b₁.y) * (a₁.x - b₁.x)) / den
  let ub := ((a₂.x - a₁.x) * (a₁.y - b₁.y) - (a₂.y - a₁.y) * (a₁.x - b₁.x)) / den
  if 0 ≤ ua && ua ≤ 1 && 0 ≤ ub && ub ≤ 1 then
    some ![a₁.x + ua * (a₂.x - a₁.x), a₁.y + ua * (a₂.y - a₁.y)]
  else none

/-- The points `w` away from each point of `pts`, at the angle `ang` from the directions of
its segments: one for the first and the last point, two (one per segment) for the others
(`compute_perpendicular_points` of Julia). `angles[i]` is the direction of the segment from
`pts[i]` to `pts[i+1]`. -/
def perpendicular (pts : Array Vec2) (angles ws : Array Float) (ang : Float) : Array Vec2 :=
  let n := pts.size
  let off (i : Nat) (a : Float) : Vec2 :=
    pts[i]! + ![ws[i]! * Float.cos (a + ang), ws[i]! * Float.sin (a + ang)]
  (List.range n).toArray.flatMap fun i =>
    if i == 0 then #[off 0 angles[0]!]
    else if i + 1 == n then #[off i angles[i - 1]!]
    else #[off i angles[i - 1]!, off i angles[i]!]

/-- Where the moved segments `a₁a₂` and `b₁b₂` meet: where they cross; else, where they
cross once `a₁a₂` is extended past `a₂` and `b₁b₂` before `b₁` by `5 r`; else, `a₂` and `b₁`
(`compute_extension_or_cutoff` and `compute_point_line_extension` of Julia). -/
def join (r : Float) (a₁ a₂ b₁ b₂ : Vec2) : Array Vec2 :=
  match intersects a₁ a₂ b₁ b₂ with
  | some p => #[p]
  | none =>
    let ae := a₂ + (5 * r) * normalize (a₂ - a₁)
    let be := b₁ - (5 * r) * normalize (b₂ - b₁)
    match intersects a₂ ae b₁ be with
    | some p => #[p]
    | none => #[a₂, b₁]

/-- One side of the trail: the points `perpendicular` gives, with the moved segments that
meet at each inner point joined (`join`). -/
def side (pts : Array Vec2) (angles ws : Array Float) (ang : Float) : Array Vec2 :=
  let ps := perpendicular pts angles ws ang
  let inner := (List.range (pts.size - 2)).toArray.flatMap fun i =>
    join ws[i + 1]! ps[2 * i]! ps[2 * i + 1]! ps[2 * i + 2]! ps[2 * i + 3]!
  #[ps[0]!] ++ inner ++ #[ps.back!]

/-- The widths at the points of `t`: `ws`, the last width for a point without one. -/
def widths (t : Trail) : Array Float :=
  let last := t.ws.back?.getD 0
  (List.range t.pts.size).toArray.map fun i => t.ws.getD i last

end Trail

instance : MarkZeta Trail := .mk fun t =>
  if t.pts.size < 2 || t.ws.isEmpty then NilD else
  let ws := t.widths
  let angles := (List.range (t.pts.size - 1)).toArray.map fun i =>
    let v := t.pts[i + 1]! - t.pts[i]!
    Float.atan2 v.y v.x
  let pos := Trail.side t.pts angles ws (π / 2)
  let neg := Trail.side t.pts angles ws (-π / 2)
  ((Prim.polygon (pos ++ neg.reverse) : Mark) : 𝕋 Mark)

instance : Coe Trail Mark := ⟨Mark.mk⟩

end Marks
