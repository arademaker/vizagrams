/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges
-/
import Vizagrams.Mark
import Vizagrams.Text

/-!
# Envelope Functions and Bounding Box Operations for Vizagrams

This module implements envelope functions and bounding box calculations for geometric primitives
and marks in the Vizagrams system. The envelope function is fundamental to the layout system,
enabling precise positioning and alignment of graphical elements.

## Core Concepts

### Envelope Function
The envelope function `envelope(g, v)` computes the maximum extent of a geometric shape `g`
in the direction of vector `v`. This is mathematically defined as:
```
envelope(g, v) = max{⟨p, v⟩ | p ∈ g}
```
where `⟨p, v⟩` is the dot product and the maximum is taken over all points `p` in the shape.

### Bounding Boxes
Bounding boxes provide axis-aligned rectangular bounds for shapes, computed using envelope
functions in the four cardinal directions. They enable efficient spatial reasoning and
layout operations.

### Layout Operations
The module provides high-level layout functions like `hStack`, `vStack`, and directional
positioning that use envelope calculations to arrange elements with precise spacing.

## Key Components

- **Envelope Functions**: Core `envelope` function for `Geom`, `Prim`, and `Mark` types
- **Bounding Box Types**: `BoundingBox` structure with union operations
- **Layout Operators**: Infix operators for intuitive spatial composition (`→`, `←`, `↑`, `↓`)
- **Positioning Functions**: Gap-aware positioning using envelope calculations
- **Centering Operations**: Functions to center geometric elements

## Mathematical Foundation

The envelope function provides the mathematical foundation for:
1. **Collision Detection**: Non-overlapping placement of elements
2. **Alignment**: Precise edge-to-edge alignment
3. **Distribution**: Even spacing of multiple elements
4. **Composition**: Building complex layouts from simple parts

## Layout Algebra

The layout operations form an algebraic structure where:
- Layout operators are associative: `(a → b) → c = a → (b → c)`
- Gap parameters provide fine control over spacing
- Direction vectors enable arbitrary positioning directions
- The system preserves geometric relationships under transformations

-/

namespace Envelope

open LinearAlgebra
open GeometricPrimitive
open GraphicalPrimitive
open GraphicalMark
open FreeMonad

/-!
### Utility Functions for Envelope Calculations

Fundamental operations for computing envelopes and sampling curves.
-/

/--
**Envelope of Point Array**: Calculate envelope of an array of points.

Given a direction vector `v` and an array of points `pts`, computes the maximum
dot product `⟨p, v⟩` over all points `p` in the array.

**Parameters:**
- `pts`: Array of 2D points
- `v`: Direction vector (should be normalized)

**Returns:** Maximum projection in direction `v`, or `0.0` for an empty array
(an empty shape is treated as sitting at the origin)
-/
def envelope_pts (pts : Array Vec2) (v : Vec2) : Float :=
  match pts[0]? with
  | some first => pts.foldl (fun acc p => max acc ⟪v, p⟫) ⟪v, first⟫
  | none => 0.0

/-- The point at parameter `t` of the quadratic Bézier segment `p0 → p1` with control `c`. -/
def qbezier_point (p0 c p1 : Vec2) (t : Float) : Vec2 :=
  ((1 - t) ^ 2) • p0 + (2 * (1 - t) * t) • c + (t ^ 2) • p1

/-- The point at parameter `t` of the cubic Bézier segment `p0 → p1` with controls `c1`, `c2`. -/
def cbezier_point (p0 c1 c2 p1 : Vec2) (t : Float) : Vec2 :=
  ((1 - t) ^ 3) • p0 + (3 * (1 - t) ^ 2 * t) • c1 + (3 * (1 - t) * t ^ 2) • c2 + (t ^ 3) • p1

/-- The parameters in `[0, 1]` among the roots of `a t² + b t + c`. -/
def unit_roots (a b c : Float) : Array Float :=
  let roots :=
    if a.abs < 1e-12 then (if b.abs < 1e-12 then #[] else #[-c / b])
    else
      let Δ := b ^ 2 - 4 * a * c
      if Δ < 0 then #[] else #[(-b + Δ.sqrt) / (2 * a), (-b - Δ.sqrt) / (2 * a)]
  roots.filter fun t => 0 ≤ t && t ≤ 1

/--
Exact envelope of a quadratic Bézier segment in the (unit) direction `v`: the maximum of
`⟪v, B(t)⟫` over the endpoints and the zero of its derivative (as `quadbeziermax` in
Vizagrams.jl).
-/
def envelope_qsegment (p0 c p1 v : Vec2) : Float :=
  let a := ⟪v, c - p0⟫
  let b := ⟪v, p1 - c⟫
  (unit_roots 0 (b - a) a).foldl (fun m t => max m ⟪v, qbezier_point p0 c p1 t⟫)
    (max ⟪v, p0⟫ ⟪v, p1⟫)

/-- Exact envelope of a cubic Bézier segment in the (unit) direction `v` (as
`cubicbeziermax` in Vizagrams.jl). -/
def envelope_csegment (p0 c1 c2 p1 v : Vec2) : Float :=
  let a := ⟪v, c1 - p0⟫
  let b := ⟪v, c2 - c1⟫
  let c := ⟪v, p1 - c2⟫
  (unit_roots (a - 2 * b + c) (2 * (b - a)) a).foldl
    (fun m t => max m ⟪v, cbezier_point p0 c1 c2 p1 t⟫) (max ⟪v, p0⟫ ⟪v, p1⟫)

/-- Envelope of a sequence of segments; with no segment, of the base points alone. -/
def envelope_segments {α : Type} (segs : Array α) (f : α → Float) (bpts : Array Vec2)
    (v : Vec2) : Float :=
  match segs[0]? with
  | some s => segs.foldl (fun m s => max m (f s)) (f s)
  | none => envelope_pts bpts v

/-!
### Core Envelope Function

The fundamental envelope function for geometric primitives.
-/

/-- The corners of the ink box of a text at `pos` with font size `size`, rotated by `θ`
around `pos` (`envelope(::TextGeom, s, v)` of Vizagrams.jl). The box is the ink box of
`TextMetrics.ink_box` scaled by `4/3 · size` (the font size is in points, as Julia writes it
to the SVG), moved so that `pos` is its start, middle or end (`anchor`). Empty for the empty
text. -/
def text_corners (pos : Vec2) (content : String) (size θ : Float) (ff : String)
    (anchor : Sty.TextAnchor := .start) (bold : Bool := false) : Array Vec2 :=
  match TextMetrics.ink_box ff bold content with
  | none => #[]
  | some (x0, y0, x1, y1) =>
    let k := 4 / 3 * size
    let (x0, y0, x1, y1) := (k * x0, k * y0, k * x1, k * y1)
    let len := x1 - x0
    let dx := match anchor with
      | .start => 0
      | .middle => -(len / 2 + x0)
      | .end => -(len + x0)
    #[![x0 + dx, y0], ![x1 + dx, y0], ![x1 + dx, y1], ![x0 + dx, y1]].map
      fun p => pos + rotate_vec2 p θ

/--
**Geometric Envelope Function**: Compute envelope of any geometric primitive.

This is the core function that computes the envelope (maximum extent) of a geometric
shape in a given direction. The direction vector is automatically normalized.

**Parameters:**
- `g`: Geometric primitive of any type
- `v'`: Direction vector (will be normalized internally)

**Returns:** Maximum projection of the shape in the given direction

**Implementation Notes:**
- For exact shapes (circle, rectangle), uses analytical formulas
- For complex curves (Bezier, arcs), uses sampling-based approximation
- Returns 0.0 for undefined or degenerate cases
-/
def envelope (g : Geom) (v' : Vec2) : Float :=
  let v := normalize v'
  match g with
  | .circle r c =>
      ⟪v, c + r • v⟫
  | .line p q =>
      max ⟪v, p⟫ ⟪v, q⟫
  | .polyline pts =>
      envelope_pts pts v
  | .polygon pts =>
      envelope_pts pts v
  | .ellipse rx ry c θ =>
      -- For an ellipse with semi-axes rx, ry rotated by θ, with `w` the direction in the
      -- ellipse's own frame: ⟪v, center⟫ + √((rx * w_x)² + (ry * w_y)²)
      let w := rotate_vec2 v (-θ)
      let radius := Float.sqrt ((rx * w.x) ^ 2 + (ry * w.y) ^ 2)
      ⟪v, c⟫ + radius
  | .rect h w c θ =>
      envelope_pts (rect_corners h w c θ) v
  | .path _ =>
      -- No semantics defined, conservatively treat as zero envelope
      0.0
  | .linear_gradient .. =>
      -- No extent (`nothing` in Vizagrams.jl): neutral for `max`. Callers that combine
      -- envelopes skip such primitives (`Geom.has_extent`).
      -1 / 0
  | .text pos content size θ ff =>
      -- The ink box from the font metrics, the text starting at `pos` (the anchor of the
      -- style is taken into account by `envelope_prim`); no extent for the empty text
      let corners := text_corners pos content size θ ff
      if corners.isEmpty then -1 / 0 else envelope_pts corners v
  | .arc rx ry c rot init final =>
      -- Sample points along the arc and compute maximum envelope
      -- `steps` samples from `init` to `final`, both endpoints included
      let steps := 64
      let angles := List.range steps |>.map (fun i =>
        let t := Float.ofNat i / Float.ofNat (steps - 1)
        init + t * (final - init))
      let pts := angles.map (fun θ =>
        let p := point_on_ellipse θ rx ry
        rotate_vec2 p rot + c)
      envelope_pts pts.toArray v
  | .qbezier bpts cpts =>
      envelope_segments (qbezier_segments bpts cpts) (fun (a, c, b) => envelope_qsegment a c b v) bpts v
  | .cbezier bpts cpts =>
      envelope_segments (cbezier_segments bpts cpts)
        (fun (a, c₁, c₂, b) => envelope_csegment a c₁ c₂ b v) bpts v
  | .qbezier_polygon bpts cpts =>
      envelope_segments (qbezier_segments bpts cpts true)
        (fun (a, c, b) => envelope_qsegment a c b v) bpts v
  | .cbezier_polygon bpts cpts =>
      envelope_segments (cbezier_segments bpts cpts true)
        (fun (a, c₁, c₂, b) => envelope_csegment a c₁ c₂ b v) bpts v
  | .regular_polygon n c r θ =>
      envelope_pts (regular_polygon_vertices n c r θ) v
  | .square l c θ =>
      envelope_pts (rect_corners l l c θ) v
  | .slice rM rm c ang θ =>
      -- In a direction inside the sector the outer arc is extremal; otherwise one of the
      -- four corners is.
      let ang := slice_angle ang
      if angle_ccw (slice_point 0 1 θ) v ≤ ang then ⟪v, c⟫ + rM
      else envelope_pts #[slice_point c rM θ, slice_point c rM (θ + ang),
        slice_point c rm θ, slice_point c rm (θ + ang)] v


/-!
### Bounding Box Operations

Axis-aligned bounding boxes for efficient spatial reasoning.
-/

/--
**Bounding Box Structure**: Axis-aligned rectangular bounds.

Represents the minimal axis-aligned rectangle that contains a geometric shape.
Defined by lower-left (`lower`) and upper-right (`upper`) corner points.

**Invariant:** `lower.x ≤ upper.x` and `lower.y ≤ upper.y`
-/
structure BoundingBox where
  /-- Lower-left corner of the bounding box -/
  lower : Vec2
  /-- Upper-right corner of the bounding box -/
  upper : Vec2
deriving Repr, Inhabited

/-- **Bounding Box of Geom**: Compute the axis-aligned bounding box of a geometric primitive. -/
def bounding_box (g : Geom) : BoundingBox :=
  let ex₁ := envelope g (![1.0, 0.0])
  let ex₂ := envelope g (![-1.0, 0.0])
  let ey₁ := envelope g (![0.0, 1.0])
  let ey₂ := envelope g (![0.0, -1.0])
  { lower := ![-ex₂, -ey₂]
  , upper := ![ ex₁,  ey₁] }

/--
**Bounding Box Union**: Compute union of two bounding boxes.

Returns the smallest bounding box that contains both input boxes.
This operation is associative and commutative.
-/
def BoundingBox.union (b₁ b₂ : BoundingBox) : BoundingBox :=
  let i0 : Fin 2 := Fin.mk 0 (by decide)
  let i1 : Fin 2 := Fin.mk 1 (by decide)
  let lx := min (b₁.lower i0) (b₂.lower i0)
  let ly := min (b₁.lower i1) (b₂.lower i1)
  let ux := max (b₁.upper i0) (b₂.upper i0)
  let uy := max (b₁.upper i1) (b₂.upper i1)
  { lower := ![lx, ly], upper := ![ux, uy] }


/-- **Bounding Box of Geom Array**: Union bounding box over an array of geometric primitives. -/
def bounding_box_group (gs' : Array Geom) : BoundingBox :=
  let gs := gs'.filter (·.has_extent)
  if h : gs.size > 0 then
    let firstBB := bounding_box gs[0]     -- bounding box of a single Geom
    gs.foldl (fun acc g => acc.union (bounding_box g)) firstBB
  else
    { lower := ![0.0, 0.0], upper := ![0.0, 0.0] }

/-- The envelope of `g` in direction `v`, or `0` when `g` has no extent (a gradient), as for
an empty diagram. -/
def envelope₀ (g : Geom) (v : Vec2) : Float :=
  if g.has_extent then envelope g v else 0

/--
**Envelope Position (Geom)**: Place `g₂` adjacent to `g₁` in direction `v`.

Translates `g₂` so that its envelope in direction `-v` touches `g₁`'s envelope in direction `v`,
with an optional `gap` between them. If either has no extent (a gradient), `g₂` is not moved,
as in Julia's `beside` for an empty diagram.
-/
def envelope_position (g₁ : Geom) ( v : Vec2 ) ( g₂ : Geom ) (gap : Float := 0): Geom :=
  -- as Julia's `beside`: if either side has no extent, nothing is moved
  if !g₁.has_extent || !g₂.has_extent then g₂ else
  let v₁ := normalize v
  let offset := (envelope₀ g₁ v₁) + (envelope₀ g₂ (-v₁)) + gap
  let position := offset • v₁
  (translate position) * g₂

/-!
### Layout and Positioning Functions

High-level layout operations using envelope calculations.
-/

/-- **Horizontal Stack Right**: Position `g₂` to the right of `g₁`. -/
def h_stack_right (g₁ g₂ : Geom) : Geom :=
  envelope_position g₁ ![1,0] g₂

/-- **Horizontal Stack Left**: Position `g₂` to the left of `g₁`. -/
def h_stack_left (g₁ g₂ : Geom) : Geom :=
  envelope_position g₁ ![-1,0] g₂

/-- **Vertical Stack Up**: Position `g₂` above `g₁`. -/
def v_stack_up (g₁ g₂ : Geom) : Geom :=
  envelope_position g₁ ![0,1] g₂

/-- **Vertical Stack Down**: Position `g₂` below `g₁`. -/
def v_stack_down (g₁ g₂ : Geom) : Geom :=
  envelope_position g₁ ![0,-1] g₂

/-- **Center Geom**: Translate a geometric primitive so its bounding box is centered at origin. -/
def center_geom (g : Geom) : Geom :=
  let dx := (envelope₀ g (![1,0]) - envelope₀ g (![-1,0])) / 2
  let dy := (envelope₀ g (![0,1]) - envelope₀ g (![0,-1])) / 2
  translate (![-dx, -dy]) * g


/-- The envelope of a primitive in direction `v`: the envelope of its geometry, except that a
text is measured with the anchor and weight of its style (Julia's envelope of a text reads
`:textAnchor` from the style). -/
def envelope_prim (p : Prim) (v : Vec2) : Float :=
  match p.geom with
  | .text pos content size θ ff =>
    let corners := text_corners pos content size θ ff (p.style.text_anchor.getD .start)
      (p.style.font_weight == some .bold)
    if corners.isEmpty then -1 / 0 else envelope_pts corners (normalize v)
  | g => envelope g v

/-- **Bounding Box of Prim**: Compute the axis-aligned bounding box of a graphical primitive. -/
def bounding_box_prim (p : Prim) : BoundingBox :=
  { lower := ![-envelope_prim p ![-1, 0], -envelope_prim p ![0, -1]]
    upper := ![envelope_prim p ![1, 0], envelope_prim p ![0, 1]] }

/-!
### Primitive-Level Bounding Box Operations

Bounding box calculations for graphical primitives.
-/

/-- **Primitive Bounding Box Union**: Union of bounding boxes from an array of primitives
(primitives without extent, i.e. gradients, are skipped). -/
def bounding_box_prims (ps' : Array Prim) : BoundingBox :=
  let ps := ps'.filter (·.geom.has_extent)
  if h : ps.size > 0 then
    let firstBB := bounding_box_prim ps[0]
    ps.foldl (fun acc p => acc.union (bounding_box_prim p)) firstBB
  else
    -- Empty array: degenerate bounding box at origin
    { lower := ![0.0,0.0], upper := ![0.0,0.0] }

/-- **Center Prim**: Translate a primitive so that its bounding box is centered at the origin. -/
def center_prim (p : Prim) : Prim :=
  { geom := center_geom p.geom, style := p.style }

/-- **Center Prims**: Translate an array of primitives so their collective bounding box is
centered at the origin (the relative positions of the primitives are preserved). -/
def center_prims (ps : Array Prim) : Array Prim :=
  let bb := bounding_box_prims ps
  let c := (0.5 : Float) • (bb.lower + bb.upper)
  (translate (-c)) * ps

/-- **Envelope Position (Prim)**: Place `p₂` adjacent to `p₁` in direction `v`,
with optional `gap`. -/
def envelope_position_prim (p₁ : Prim) (v : Vec2) (p₂ : Prim) (gap : Float := 0): Prim :=
  let g := envelope_position p₁.geom v p₂.geom gap
  { geom := g , style := p₂.style : Prim}

/-- **Envelope of Prim Array**: Maximum envelope of an array of primitives in direction `v`,
or `none` for an empty diagram (Julia's `envelope` gives `nothing`). Primitives without
extent (gradients) are skipped. -/
def envelope_array? (A' : Array Prim) (v : Vec2) : Option Float :=
  let A := A'.filter (·.geom.has_extent)
  A[0]?.map fun first => A.foldl (fun acc p => max acc (envelope_prim p v)) (envelope_prim first v)

/-- `envelope_array?`, with `0.0` for an empty diagram. -/
def envelope_array (A : Array Prim) (v : Vec2) : Float :=
  (envelope_array? A v).getD 0.0

/-- **Envelope Position (Array → Prim)**: Place `p₂` adjacent to array `A` in direction `v`,
with optional `gap`. If either side is empty, `p₂` is not moved (Julia's `beside`). -/
def envelope_position_prims (A : Array Prim) (v : Vec2) (p₂ : Prim) (gap : Float := 0) : Prim :=
  let v₁ := normalize v
  match envelope_array? A v₁, envelope_array? #[p₂] (-v₁) with
  | some e₁, some e₂ =>
  let position := (e₁ + e₂ + gap) • v₁
  let g := translate position * p₂.geom
  { geom := g , style := p₂.style : Prim }
  | _, _ => p₂

/-- **Envelope Position (Array → Array)**: Translate array `B` adjacent to `A` in direction `v`,
with optional `gap`. If either side is empty, `B` is not moved (Julia's `beside`). -/
def envelope_position_prims_array
    (A : Array Prim) (v : Vec2) (B : Array Prim) (gap : Float := 0) : Array Prim :=
  let v₁ := normalize v
  match envelope_array? A v₁, envelope_array? B (-v₁) with
  | some e₁, some e₂ =>
    let position := (e₁ + e₂ + gap) • v₁
    B.map (fun p =>
      { geom := translate position * p.geom
        style := p.style : Prim })
  | _, _ => B

/-!
### Array-Level Layout Operations

Layout operations for arrays of primitives with gap control.
-/

/-- **Horizontal Stack Right (Arrays)**: Position array `p₂` to the right of array `A`. -/
def h_stack_right_prims (A : Array Prim) (p₂ : Array Prim) (gap : Float := 0) : Array Prim :=
  A ⊕ (envelope_position_prims_array A ![1,0] p₂ gap)

/-- **Horizontal Stack Left (Arrays)**: Position array `p₂` to the left of array `A`. -/
def h_stack_left_prims (A : Array Prim) (p₂ : Array Prim) (gap : Float := 0) : Array Prim :=
  A ⊕ (envelope_position_prims_array A ![-1,0] p₂ gap)

/-- **Vertical Stack Up (Arrays)**: Position array `p₂` above array `A`. -/
def v_stack_up_prims (A : Array Prim) (p₂ : Array Prim) (gap : Float := 0) : Array Prim :=
  A ⊕ (envelope_position_prims_array A ![0,1] p₂ gap)

/-- **Vertical Stack Down (Arrays)**: Position array `p₂` below array `A`. -/
def v_stack_down_prims (A : Array Prim) (p₂ : Array Prim) (gap : Float := 0) : Array Prim :=
  A ⊕ (envelope_position_prims_array A ![0,-1] p₂ gap)

infixr:70 " → " => h_stack_right_prims
infixr:70 " ← " => h_stack_left_prims
infixr:70 " ↑ " => v_stack_up_prims
infixr:70 " ↓ " => v_stack_down_prims

-- Layout operators with explicit gap control: "A →[g] B" syntax
notation:70 A " →[" g "] " B => h_stack_right_prims A B g
notation:70 A " ←[" g "] " B => h_stack_left_prims  A B g
notation:70 A " ↑[" g "] " B => v_stack_up_prims    A B g
notation:70 A " ↓[" g "] " B => v_stack_down_prims  A B g

/-!
### Mark-Level Bounding Box Operations

Bounding box calculations for graphical marks using their rendering interface.
-/

/--
**Mark Bounding Box (Generic)**: Bounding box of a mark via its θ interface.

Computes bounding box by aggregating primitives returned by the mark's θ function.
Works for any type implementing `MarkInterface`.
-/
def bounding_box_mark {T : Type} [inst : MarkInterface T] (m : T) : BoundingBox :=
  bounding_box_prims (alg_θ (inst.θ m))

/-- **Bounding Box of Mark**: Compute the bounding box of an existentially-wrapped `Mark`. -/
def bounding_box_of_mark (m : Mark) : BoundingBox :=
  bounding_box_prims m.flatten


/-- **Bounding Box of Mark Tree**: Compute the bounding box of a composed mark tree `𝕋 Mark`. -/
def bounding_box_𝕋 (t : 𝕋 Mark) : BoundingBox :=
  bounding_box_prims (flat t)

/--
**Envelope Position (Marks)**: Place mark tree `𝕄₂` adjacent to `𝕄₁` in direction `v`.

Evaluates both trees to primitives, computes the required translation, and wraps `𝕄₂`
in a homomorphism that applies that translation. If either tree is empty, `𝕄₂` is not moved
and the gap is not added, as in Julia's `beside`.
-/
def envelope_position_marks
    (𝕄₁ : 𝕋 Mark) (v : Vec2) (𝕄₂ : 𝕋 Mark) (gap : Float := 0) : 𝕋 Mark :=
  let v₁ := normalize v
  match envelope_array? (flat 𝕄₁) v₁, envelope_array? (flat 𝕄₂) (-v₁) with
  | some e₁, some e₂ =>
    let h : ℍ := { s := {} , g := translate ((e₁ + e₂ + gap) • v₁) }
    h * 𝕄₂
  | _, _ => 𝕄₂

/-!
### Mark-Level Layout Operations

High-level layout operations for the free monad mark system.
-/

/-- `𝕄₂` beside `𝕄₁` in direction `v`, `gap` apart (`beside(d1, d2, v)` of Vizagrams.jl):
`ℍ.id * 𝕄₁ + translate t * 𝕄₂`, with `t` from the envelopes of the trees. As in Julia,
`𝕄₁` is wrapped in an identity action, which does not change the drawing but does change the
tree: `h ▷` overrides the style of that action, not the styles inside `𝕄₁`. If either tree
is empty, the result is `𝕄₁ + 𝕄₂`, with no action and no gap. -/
def beside_marks (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (v : Vec2) (gap : Float := 0) : 𝕋 Mark :=
  let v₁ := normalize v
  match envelope_array? (flat 𝕄₁) v₁, envelope_array? (flat 𝕄₂) (-v₁) with
  | some e₁, some e₂ =>
    ℍ.id * 𝕄₁ + ({ s := {}, g := translate ((e₁ + e₂ + gap) • v₁) } : ℍ) * 𝕄₂
  | _, _ => 𝕄₁ + 𝕄₂

/-- **Horizontal Stack Right (Marks)**: Position mark tree `𝕄₂` to the right of `𝕄₁`. -/
def h_stack_right_marks
    (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (gap : Float := 0) : 𝕋 Mark :=
  beside_marks 𝕄₁ 𝕄₂ ![1, 0] gap

/-- **Horizontal Stack Left (Marks)**: Position mark tree `𝕄₂` to the left of `𝕄₁`. -/
def h_stack_left_marks (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (gap : Float := 0) : 𝕋 Mark :=
  beside_marks 𝕄₁ 𝕄₂ ![-1, 0] gap

/-- **Vertical Stack Up (Marks)**: Position mark tree `𝕄₂` above `𝕄₁`. -/
def v_stack_up_marks (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (gap : Float := 0) : 𝕋 Mark :=
  beside_marks 𝕄₁ 𝕄₂ ![0, 1] gap

/-- **Vertical Stack Down (Marks)**: Position mark tree `𝕄₂` below `𝕄₁`. -/
def v_stack_down_marks (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (gap : Float := 0) : 𝕋 Mark :=
  beside_marks 𝕄₁ 𝕄₂ ![0, -1] gap

infixr:70 " → " => h_stack_right_marks
infixr:70 " ← " => h_stack_left_marks
infixr:70 " ↑ " => v_stack_up_marks
infixr:70 " ↓ " => v_stack_down_marks

notation:70 A " →[" g "] " B => h_stack_right_marks A B g
notation:70 A " ←[" g "] " B => h_stack_left_marks  A B g
notation:70 A " ↑[" g "] " B => v_stack_up_marks    A B g
notation:70 A " ↓[" g "] " B => v_stack_down_marks  A B g
notation:70 A " ↗[" v ", " g "]" B => A + envelope_position_marks A v B g

/-- The transformation that `beside` applies to `𝕄₂` to put it against `𝕄₁` in direction
`v`, followed by `g` (`beside_transform(d1, d2, v; g)` of Vizagrams.jl): `g * translate ((e₁ +
e₂) • v)`, with `e₁` the envelope of `𝕄₁` in direction `v` and `e₂` that of `𝕄₂` in direction
`-v`. Just `g` if either tree is empty. Unlike `→[gap]`, `g` can be any transformation: the
legends move each label right of the entries and a little up, with `g = translate ![3, 0.5]`.
-/
def beside_transform (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (v : Vec2) (g : Mat2Vec2 := identity) :
    Mat2Vec2 :=
  match envelope_array? (flat 𝕄₁) v, envelope_array? (flat 𝕄₂) (-v) with
  | some e₁, some e₂ => g * translate ((e₁ + e₂) • v)
  | _, _ => g

/-- The transformation that puts `𝕄₂` to the right of `𝕄₁`, then `g` (`bright`). -/
def bright (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (g : Mat2Vec2 := identity) : Mat2Vec2 :=
  beside_transform 𝕄₁ 𝕄₂ ![1, 0] g
/-- The transformation that puts `𝕄₂` to the left of `𝕄₁`, then `g` (`bleft`). -/
def bleft (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (g : Mat2Vec2 := identity) : Mat2Vec2 :=
  beside_transform 𝕄₁ 𝕄₂ ![-1, 0] g
/-- The transformation that puts `𝕄₂` above `𝕄₁`, then `g` (`btop`). -/
def btop (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (g : Mat2Vec2 := identity) : Mat2Vec2 :=
  beside_transform 𝕄₁ 𝕄₂ ![0, 1] g
/-- The transformation that puts `𝕄₂` below `𝕄₁`, then `g` (`bbottom`). -/
def bbottom (𝕄₁ : 𝕋 Mark) (𝕄₂ : 𝕋 Mark) (g : Mat2Vec2 := identity) : Mat2Vec2 :=
  beside_transform 𝕄₁ 𝕄₂ ![0, -1] g

/-- The bounding box of `𝕄` drawn as a rectangle, by default with a blue stroke and no fill
(`rectboundingbox(d, s)` of Vizagrams.jl); the empty diagram if `𝕄` is empty. -/
def rectboundingbox (𝕄 : 𝕋 Mark)
    (s : Sty.Style := { fill_opacity := some 0, stroke_color := some (.rgb 0 0 1) }) :
    𝕋 Mark :=
  let ps := flat 𝕄
  if ps.isEmpty then NilD else
  let b := bounding_box_prims ps
  let w := b.upper.x - b.lower.x
  let h := b.upper.y - b.lower.y
  s * 𝕋.pure (Mark.mk (Prim.rect h w ((1 / 2 : Float) • (b.lower + b.upper))))

end Envelope
