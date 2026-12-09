/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges
-/
import Vizagrams.LinearAlgebra
import Vizagrams.Style
/-!
# Geometric Primitives for Vizagrams

This module defines the geometric primitives used in the Vizagrams library.
It introduces two key representations for geometric shapes:
- `Geom`: A **semantic** representation, which is intuitive and easy for users to construct
  (e.g., a circle is defined by its center and radius).
- `CovGeom`: A **covariant** representation, where shapes are defined entirely by points (`Vec2`).
  This form is mathematically elegant and makes applying affine transformations trivial.

The module provides functions to convert between these two representations and defines the action
of affine transformations on both types.
-/

namespace GeometricPrimitive

open LinearAlgebra

/--
A semantic representation of a geometric primitive.
This form is easy for users to construct and reason about.
-/
inductive Geom where
  | line     (src trg : Vec2)
  | circle   (r : Float) (c : Vec2)
  /-- Ellipse with semi-axes `rx`, `ry`, center `c`, rotated by `θ` around the center. -/
  | ellipse  (rx ry : Float) (c : Vec2) (θ : Float := 0)
  /-- Rectangle of height `h` and width `w` centered at `c`, rotated by `θ` around the
  center (`Rectangle(h, w, c, θ)` in Vizagrams.jl). -/
  | rect     (h w : Float) (c : Vec2) (θ : Float := 0)
  | polyline (points : Array Vec2)
  | polygon  (points : Array Vec2)
  | path     (d : String)
  /-- Text starting at `pos` (baseline), with font size `size`, rotated by `θ` around `pos`
  (`TextGeom(text, pos, fontsize, θ, fontfamily)` in Vizagrams.jl). -/
  | text     (pos : Vec2) (content : String) (size : Float) (θ : Float := 0)
      (fontfamily : String := "Helvetica")
  | arc      (rx ry : Float) (c : Vec2) (rot init final : Float)
  /-- Quadratic Bézier curve through the base points `bpts`, with one control point per
  segment: segment `i` goes from `bpts[i]` to `bpts[i+1]` with control `cpts[i]`
  (`QBezier(bpts, cpts)` in Vizagrams.jl, `cpts.size = bpts.size - 1`). -/
  | qbezier  (bpts cpts : Array Vec2)
  /-- Cubic Bézier curve: segment `i` goes from `bpts[i]` to `bpts[i+1]` with controls
  `cpts[2i]`, `cpts[2i+1]` (`CBezier(bpts, cpts)`, `cpts.size = 2 (bpts.size - 1)`). -/
  | cbezier  (bpts cpts : Array Vec2)
  /-- Closed quadratic Bézier curve: as `qbezier`, plus a last segment back to `bpts[0]`
  (`QBezierPolygon(bpts, cpts)`, `cpts.size = bpts.size`). -/
  | qbezier_polygon (bpts cpts : Array Vec2)
  /-- Closed cubic Bézier curve: as `cbezier`, plus a last segment back to `bpts[0]`
  (`CBezierPolygon(bpts, cpts)`, `cpts.size = 2 bpts.size`). -/
  | cbezier_polygon (bpts cpts : Array Vec2)
  /-- Annular sector (`Slice(rmajor, rminor, c, ang, θ)` in Vizagrams.jl): radii `rmajor ≥
  rminor ≥ 0` around `c`, spanning the angle `ang` counter-clockwise from the direction
  `θ - π/2` (so `θ = 0` starts pointing down). `rminor = 0` gives a pie slice. -/
  | slice    (rmajor rminor : Float) (c : Vec2) (ang : Float) (θ : Float := 0)
  /-- Regular polygon with `n ≥ 3` vertices on the circle of radius `r` around `c`, rotated by
  `θ` (`RegularPolygon(n, c, r, θ)` in Vizagrams.jl). With `θ = 0` the first vertex is at
  the angle `π/2` (pointing up) when `n` is odd and `π/n` when `n` is even. -/
  | regular_polygon (n : Nat) (c : Vec2) (r : Float) (θ : Float := 0)
  /-- Square of side `l` centered at `c`, rotated by `θ` (`Square(l, c, θ)` in
  Vizagrams.jl). -/
  | square   (l : Float) (c : Vec2) (θ : Float := 0)
  /-- Linear color gradient named `id`, from `p1` to `p2` in diagram units, with color
  `colors[i]` at the fraction `offsets[i]` of the way (`LinearGradient(id, pts, offsets,
  colors)` in Vizagrams.jl). It draws nothing and has no envelope: shapes use it as their
  fill with `Style.fill_gradient := some id`. Extra offsets or colors are ignored. -/
  | linear_gradient (id : String) (p1 p2 : Vec2) (offsets : Array Float)
      (colors : Array Sty.Color)
deriving Repr, Inhabited

/--
A covariant representation of a geometric primitive.
All components are points (`Vec2`), which transform uniformly ("covariantly").
This form is ideal for applying transformations.
-/
inductive CovGeom where
  | line     (src trg : Vec2)
  | circle   (p1 p2 : Vec2)
  /-- Center and the ends of the two semi-axes. -/
  | ellipse (center pAxisX pAxisY : Vec2)
  /-- Two vertices of one side and the middle of the opposite side (`CovRectangle`). -/
  | rect     (p1 p2 p3 : Vec2)
  | polyline (points : Array Vec2)
  | polygon  (points : Array Vec2)
  | path     (d : String)
  /-- `CovText`: two points at distance `size` with `pos` as their midpoint, along the
  baseline direction. -/
  | text     (p1 p2 : Vec2) (content : String) (fontfamily : String)
  | arc      (p1 p2 c p4 p5 : Vec2)
  | qbezier  (bpts cpts : Array Vec2)
  | cbezier  (bpts cpts : Array Vec2)
  | qbezier_polygon (bpts cpts : Array Vec2)
  | cbezier_polygon (bpts cpts : Array Vec2)
  /-- `CovSlice` of Vizagrams.jl (center, outer start, outer end, inner start) plus the
  middle of the outer arc, which tells the orientation apart so that reflections give the
  right slice. -/
  | slice    (c pStart pEnd pInner pMid : Vec2)
  /-- `CovRegularPolygon`: the vertices. -/
  | regular_polygon (pts : Array Vec2)
  /-- `CovSquare`: the middles of the left and right sides. -/
  | square   (p1 p2 : Vec2)
  /-- `LinearGradient`: its two points transform, offsets and colors do not. -/
  | linear_gradient (id : String) (p1 p2 : Vec2) (offsets : Array Float)
      (colors : Array Sty.Color)
deriving Repr

/--
The four corners of the rectangle of height `h` and width `w` centered at `c` and rotated
by `θ` around its center, counter-clockwise from the bottom-left corner (in the
rectangle's own frame).
-/
def rect_corners (h w : Float) (c : Vec2) (θ : Float) : Array Vec2 :=
  #[![-w / 2, -h / 2], ![w / 2, -h / 2], ![w / 2, h / 2], ![-w / 2, h / 2]].map
    fun p => c + rotate_vec2 p θ

/-- The axis-aligned rectangle with bottom-left corner `corner`, width `w` and height `h`. -/
def rect_from_corner (corner : Vec2) (w h : Float) : Geom :=
  .rect h w (corner + ![w / 2, h / 2])

/-- The point at angle `α` (measured as in `Geom.slice`, from the downward direction) and
distance `r` from `c`. -/
def slice_point (c : Vec2) (r α : Float) : Vec2 :=
  c + rotate_vec2 ![r, 0] (α - π / 2)

/-- The angle of a slice, kept below 2π as in Vizagrams.jl (a full turn would make its
start and end coincide). -/
def slice_angle (ang : Float) : Float :=
  if ang ≥ 2 * π then 2 * π * 0.999999 else max ang 0

/-- The vertices of `Geom.regular_polygon n c r θ`, counter-clockwise (`coordinates` in
Vizagrams.jl). -/
def regular_polygon_vertices (n : Nat) (c : Vec2) (r θ : Float) : Array Vec2 :=
  let start := if n % 2 == 0 then π / Float.ofNat n else π / 2
  (Array.range n).map fun i =>
    let α := start + θ + 2 * π * Float.ofNat i / Float.ofNat n
    c + ![r * Float.cos α, r * Float.sin α]

/-- The segments `(start, control, end)` of a quadratic Bézier curve (closed: with a last
segment back to the first base point). Missing points end the curve early. -/
def qbezier_segments (bpts cpts : Array Vec2) (closed : Bool := false) :
    Array (Vec2 × Vec2 × Vec2) :=
  let ends := if closed then bpts ++ bpts[0:1].toArray else bpts
  (Array.range (ends.size - 1)).filterMap fun i =>
    match ends[i]?, cpts[i]?, ends[i + 1]? with
    | some a, some c, some b => some (a, c, b)
    | _, _, _ => none

/-- The segments `(start, control₁, control₂, end)` of a cubic Bézier curve (closed: with a
last segment back to the first base point). Missing points end the curve early. -/
def cbezier_segments (bpts cpts : Array Vec2) (closed : Bool := false) :
    Array (Vec2 × Vec2 × Vec2 × Vec2) :=
  let ends := if closed then bpts ++ bpts[0:1].toArray else bpts
  (Array.range (ends.size - 1)).filterMap fun i =>
    match ends[i]?, cpts[2 * i]?, cpts[2 * i + 1]?, ends[i + 1]? with
    | some a, some c₁, some c₂, some b => some (a, c₁, c₂, b)
    | _, _, _, _ => none

/-- Whether a primitive occupies space. Gradients do not: they are ignored by envelopes and
bounding boxes (Vizagrams.jl returns `nothing` as their envelope). -/
def Geom.has_extent : Geom → Bool
  | .linear_gradient .. => false
  | .text _ "" .. => false
  | _ => true

/-- The default gradient of Vizagrams.jl (`LinearGradient()`): dark blue, light grey, dark
red from `(0, 0)` to `(1, 0)`. Given a single point (`pts = #[p]`), the gradient goes from
`p` to `p`, as in Vizagrams.jl. -/
def new_linear_gradient (id : String := "lgrad_bluesreds") (pts : Array Vec2 := #[![0, 0], ![1, 0]])
    (offsets : Array Float := #[0, 0.5, 1])
    (colors : Array Sty.Color := #[.rgb 0 0 (139 / 255), .rgb (204 / 255) (217 / 255) (204 / 255),
      .rgb (139 / 255) 0 0]) : Geom :=
  let p1 := pts.getD 0 ![0, 0]
  .linear_gradient id p1 (pts.getD 1 p1) offsets colors

/-- Converts a semantic `Geom` to its covariant representation `CovGeom`. -/
def ϕ : Geom → CovGeom
  | .line src trg          => .line src trg
  | .circle r c            => .circle (c - ![r, 0]) (c + ![r, 0])
  | .ellipse rx ry c θ =>
    .ellipse c (c + rotate_vec2 ![rx, 0] θ) (c + rotate_vec2 ![0, ry] θ)
  | .rect h w c θ          =>
    -- As in Vizagrams.jl: two vertices of the bottom side and the middle of the top side.
    .rect (c + rotate_vec2 ![-w / 2, -h / 2] θ) (c + rotate_vec2 ![w / 2, -h / 2] θ)
          (c + rotate_vec2 ![0, h / 2] θ)
  | .polyline points       => .polyline points
  | .polygon points        => .polygon points
  | .path d                => .path d
  | .text pos content size θ ff =>
      .text (pos - rotate_vec2 ![size / 2, 0] θ) (pos + rotate_vec2 ![size / 2, 0] θ) content ff
  | .arc rx ry c rot i f     =>
      let p1 := rotate_vec2 (![rx, 0]) rot + c
      let p2 := rotate_vec2 (![0, ry]) rot + c
      let p4 := rotate_vec2 (point_on_ellipse i rx ry) rot + c
      let p5 := rotate_vec2 (point_on_ellipse f rx ry) rot + c
      .arc p1 p2 c p4 p5
  | .qbezier bpts cpts     => .qbezier bpts cpts
  | .cbezier bpts cpts     => .cbezier bpts cpts
  | .qbezier_polygon bpts cpts => .qbezier_polygon bpts cpts
  | .cbezier_polygon bpts cpts => .cbezier_polygon bpts cpts
  | .slice rM rm c ang θ   =>
      let ang := slice_angle ang
      .slice c (slice_point c rM θ) (slice_point c rM (θ + ang)) (slice_point c rm θ)
        (slice_point c rM (θ + ang / 2))
  | .regular_polygon n c r θ => .regular_polygon (regular_polygon_vertices n c r θ)
  | .square l c θ          => .square (c - rotate_vec2 ![l / 2, 0] θ) (c + rotate_vec2 ![l / 2, 0] θ)
  | .linear_gradient id p1 p2 os cs => .linear_gradient id p1 p2 os cs

/-- Converts a covariant `CovGeom` back to its semantic representation `Geom`. -/
def ψ : CovGeom → Geom
  | .line src trg          => .line src trg
  | .circle p1 p2          =>
      let r := ‖ (p1 - p2)‖ / 2
      let c := 0.5 • (p1 + p2)
      .circle r c
  | .ellipse center pAxisX pAxisY =>
      let rx := ‖(pAxisX - center)‖
      let ry := ‖(pAxisY - center)‖
      .ellipse rx ry center (atan2_pi (pAxisX - center))
  | .rect p1 p2 p3         =>
      -- As in Vizagrams.jl: `p1 p2` is a side, the height is the distance from `p3` to
      -- the line through it, and the center is the mean of the four vertices.
      let u := normalize (p2 - p1)
      let v := p3 - p2
      let v2 := v - ⟪v, u⟫ • u
      let c := (0.25 : Float) • (p1 + p2 + (p2 + v2) + (p1 + v2))
      .rect ‖v2‖ ‖(p2 - p1)‖ c (atan2_pi (p2 - p1))
  | .polyline points       => .polyline points
  | .polygon points        => .polygon points
  | .path d                => .path d
  | .text p1 p2 content ff  =>
      .text ((0.5 : Float) • (p1 + p2)) content ‖(p2 - p1)‖ (atan2_pi (p2 - p1)) ff
  | .arc p1 p2 c p4 p5       =>
      let rx := ‖ (p1 - c) ‖;
      let ry := ‖ (p2 - c) ‖;
      let rot := atan2_pi (p1 - c)
      let v1 := rotate_vec2 (p4 - c) (-rot)
      let i := atan2_pi ![v1 0 / rx, v1 1 / ry]
      let v2 := rotate_vec2 (p5 - c) (-rot)
      let f := atan2_pi ![v2 0 / rx, v2 1 / ry]
      .arc rx ry c rot i f
  | .qbezier bpts cpts     => .qbezier bpts cpts
  | .cbezier bpts cpts     => .cbezier bpts cpts
  | .qbezier_polygon bpts cpts => .qbezier_polygon bpts cpts
  | .cbezier_polygon bpts cpts => .cbezier_polygon bpts cpts
  | .slice c pS pE pI pM   =>
      -- The slice runs counter-clockwise from `pS` to `pE` through `pM`; after a reflection
      -- it runs clockwise, i.e. counter-clockwise from `pE` to `pS`.
      let (s, e) := if cross (pS - c) (pM - c) ≥ 0 then (pS, pE) else (pE, pS)
      .slice ‖(pS - c)‖ ‖(pI - c)‖ c (angle_ccw (s - c) (e - c))
        (angle_ccw ![0, -1] (s - c))
  | .regular_polygon pts   =>
      -- As in Vizagrams.jl: the center is the mean of the vertices, and the first vertex
      -- gives the radius and the rotation.
      let n := pts.size
      let c := if n == 0 then 0 else (1 / Float.ofNat n : Float) • pts.foldl (· + ·) 0
      let v := pts.getD 0 c - c
      let start := if n % 2 == 0 then π / Float.ofNat n else π / 2
      .regular_polygon n c ‖v‖ (atan2_pi v - start)
  | .square p1 p2          => .square ‖(p2 - p1)‖ ((0.5 : Float) • (p1 + p2)) (atan2_pi (p2 - p1))
  | .linear_gradient id p1 p2 os cs => .linear_gradient id p1 p2 os cs

/-- Defines the action of a `Mat2Vec2` transformation on a `CovGeom`. -/
instance : HMul Mat2Vec2 CovGeom CovGeom where
  hMul g p := match p with
    | .line src tgt      => .line (g ▷ src) (g ▷ tgt)
    | .circle p1 p2      => .circle (g ▷ p1) (g ▷ p2)
    | .ellipse center pAxisX pAxisY =>
      .ellipse (g ▷ center) (g ▷ pAxisX) (g ▷ pAxisY)
    | .rect p1 p2 p3     => .rect (g ▷ p1) (g ▷ p2) (g ▷ p3)
    | .polyline points   => .polyline (points.map (g ▷ ·))
    | .polygon points    => .polygon (points.map (g ▷ ·))
    | .path d            => .path d
    | .text p1 p2 txt ff => .text (g ▷ p1) (g ▷ p2) txt ff
    | .arc p1 p2 c p4 p5 => .arc (g ▷ p1) (g ▷ p2) (g ▷ c) (g ▷ p4) (g ▷ p5)
    | .qbezier bpts cpts => .qbezier (bpts.map (g ▷ ·)) (cpts.map (g ▷ ·))
    | .cbezier bpts cpts => .cbezier (bpts.map (g ▷ ·)) (cpts.map (g ▷ ·))
    | .qbezier_polygon bpts cpts => .qbezier_polygon (bpts.map (g ▷ ·)) (cpts.map (g ▷ ·))
    | .cbezier_polygon bpts cpts => .cbezier_polygon (bpts.map (g ▷ ·)) (cpts.map (g ▷ ·))
    | .slice c pS pE pI pM => .slice (g ▷ c) (g ▷ pS) (g ▷ pE) (g ▷ pI) (g ▷ pM)
    | .regular_polygon pts => .regular_polygon (pts.map (g ▷ ·))
    | .square p1 p2      => .square (g ▷ p1) (g ▷ p2)
    | .linear_gradient id p1 p2 os cs => .linear_gradient id (g ▷ p1) (g ▷ p2) os cs

/--
Defines the action of a `Mat2Vec2` transformation on a `Geom`.
This is done by converting to `CovGeom`, applying the transformation, and converting back.
-/
instance : HMul Mat2Vec2 Geom Geom where
  hMul g p := ψ (g * (ϕ p))

end GeometricPrimitive
