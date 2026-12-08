/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams

/-!
# Test helpers

Approximate comparisons for `Float`-based values, used by the `#guard` tests in
`Test/Validation`. A failing `#guard` is an elaboration error, so `lake build` fails.
-/

namespace Test

open LinearAlgebra GeometricPrimitive GraphicalPrimitive

/-- Approximate equality of floats (absolute tolerance `ε`). -/
def approx (a b : Float) (ε : Float := 1e-9) : Bool := Float.abs (a - b) < ε

/-- Approximate equality of 2D vectors, component-wise. -/
def vapprox (u v : Vec2) (ε : Float := 1e-9) : Bool :=
  approx (u 0) (v 0) ε && approx (u 1) (v 1) ε

/-- Approximate equality of affine maps. -/
def mapprox (f g : Mat2Vec2) (ε : Float := 1e-9) : Bool :=
  approx (f.A 0 0) (g.A 0 0) ε && approx (f.A 0 1) (g.A 0 1) ε &&
  approx (f.A 1 0) (g.A 1 0) ε && approx (f.A 1 1) (g.A 1 1) ε && vapprox f.b g.b ε

/-- Approximate equality of arrays of points. -/
def ptsapprox (ps qs : Array Vec2) (ε : Float := 1e-9) : Bool :=
  ps.size == qs.size && (ps.zip qs).all fun (p, q) => vapprox p q ε

/-- Approximate structural equality of geometries (same constructor, close parameters). -/
def gapprox (g h : Geom) (ε : Float := 1e-9) : Bool :=
  match g, h with
  | .line a b, .line c d => vapprox a c ε && vapprox b d ε
  | .circle r c, .circle r' c' => approx r r' ε && vapprox c c' ε
  | .ellipse rx ry c θ, .ellipse rx' ry' c' θ' =>
      approx rx rx' ε && approx ry ry' ε && vapprox c c' ε && approx θ θ' ε
  | .rect h w c θ, .rect h' w' c' θ' =>
      approx h h' ε && approx w w' ε && vapprox c c' ε && approx θ θ' ε
  | .polyline ps, .polyline qs => ptsapprox ps qs ε
  | .polygon ps, .polygon qs => ptsapprox ps qs ε
  | .path d, .path d' => d == d'
  | .text p s z θ f, .text p' s' z' θ' f' =>
      vapprox p p' ε && s == s' && approx z z' ε && approx θ θ' ε && f == f'
  | .arc rx ry c r i f, .arc rx' ry' c' r' i' f' =>
      approx rx rx' ε && approx ry ry' ε && vapprox c c' ε &&
      approx r r' ε && approx i i' ε && approx f f' ε
  | .qbezier b c, .qbezier b' c' => ptsapprox b b' ε && ptsapprox c c' ε
  | .cbezier b c, .cbezier b' c' => ptsapprox b b' ε && ptsapprox c c' ε
  | .qbezier_polygon b c, .qbezier_polygon b' c' => ptsapprox b b' ε && ptsapprox c c' ε
  | .cbezier_polygon b c, .cbezier_polygon b' c' => ptsapprox b b' ε && ptsapprox c c' ε
  | .regular_polygon n c r θ, .regular_polygon n' c' r' θ' =>
      n == n' && vapprox c c' ε && approx r r' ε && approx θ θ' ε
  | .square l c θ, .square l' c' θ' => approx l l' ε && vapprox c c' ε && approx θ θ' ε
  | .slice rM rm c a θ, .slice rM' rm' c' a' θ' =>
      approx rM rM' ε && approx rm rm' ε && vapprox c c' ε && approx a a' ε && approx θ θ' ε
  | .linear_gradient i p1 p2 os cs, .linear_gradient i' p1' p2' os' cs' =>
      i == i' && vapprox p1 p1' ε && vapprox p2 p2' ε && os == os' && cs == cs'
  | _, _ => false

end Test
