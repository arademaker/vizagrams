/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Henrique Borges
-/
/-!
# Linear Algebra Foundations for Vizagrams

This module establishes the mathematical foundation for 2D geometric operations in Vizagrams.
It provides vector spaces, affine transformations, and geometric operations that form the
basis for the categorical framework described in "Data Visualization from a Category Theory Perspective".

## Geometric Framework

Following Felix Klein's Erlanger Program, a geometry is determined by its symmetry group.
For Vizagrams, we work in the 2D Euclidean plane with the group of affine transformations,
which includes:
- Translations
- Rotations
- Uniform scaling
- Reflections

## Key Components

- **Vec2**: 2D vectors over Float (the geometric space), written `![x, y]`
- **Mat2**: 2×2 matrices for linear transformations, written `!![a, b; c, d]`
- **Mat2Vec2**: Affine transformations (linear + translation)
- **apply/compose**: Operations for categorical transformation structure

## Categorical Perspective

In the categorical framework:
- Vec2 forms the object space for our geometry
- Mat2Vec2 provides the morphisms (transformations)
- `apply` implements morphism evaluation
- `compose` follows categorical laws (associativity, identity)
- This enables the geometric primitive system to be mathematically rigorous

-/

namespace LinearAlgebra

/-!
### Constants and Vectors
-/

/-- Mathematical constant π with sufficient precision for geometric operations. -/
def π : Float := 3.141592653589793

/-- 2D vector over `Float`. Write `![x, y]`; access components as `v.x`/`v.y` or `v 0`/`v 1`. -/
structure Vec2 where
  /-- First component. -/
  x : Float
  /-- Second component. -/
  y : Float
deriving BEq, Inhabited

/-- Vector literal `![x, y]`. -/
syntax "![" term ", " term "]" : term
macro_rules
  | `(![$x, $y]) => `(Vec2.mk $x $y)

namespace Vec2

/-- Component access by index: `v 0 = v.x`, `v 1 = v.y`. -/
def get (v : Vec2) (i : Fin 2) : Float := if i.val = 0 then v.x else v.y

instance : CoeFun Vec2 (fun _ => Fin 2 → Float) := ⟨get⟩

/-- Build a vector from its components given as a function of the index. -/
def ofFn (f : Fin 2 → Float) : Vec2 := ⟨f 0, f 1⟩

instance : Repr Vec2 where
  reprPrec v _ := s!"![{v.x}, {v.y}]"

instance : ToString Vec2 where
  toString v := s!"![{v.x}, {v.y}]"

instance : Add Vec2 := ⟨fun u v => ⟨u.x + v.x, u.y + v.y⟩⟩
instance : Sub Vec2 := ⟨fun u v => ⟨u.x - v.x, u.y - v.y⟩⟩
instance : Neg Vec2 := ⟨fun v => ⟨-v.x, -v.y⟩⟩
instance : OfNat Vec2 0 := ⟨⟨0, 0⟩⟩

/-- Scalar multiplication. -/
def smul (s : Float) (v : Vec2) : Vec2 := ⟨s * v.x, s * v.y⟩

/-- Scalar multiplication `s • v`. -/
instance : HSMul Float Vec2 Vec2 := ⟨smul⟩

/-- Scalar multiplication `s * v` (same as `s • v`). -/
instance : HMul Float Vec2 Vec2 := ⟨smul⟩

/-- Dot (inner) product. -/
def dot (u v : Vec2) : Float := u.x * v.x + u.y * v.y

end Vec2

/-- Standard basis vector e₁ = (1, 0). -/
def e₁ : Vec2 := ![1, 0]

/-- Standard basis vector e₂ = (0, 1). -/
def e₂ : Vec2 := ![0, 1]

/-- Zero vector (0, 0). -/
def null_vec2 : Vec2 := ![0.0, 0.0]

/-!
### Inner Product and Norms
-/

/-- Inner product notation `⟪u, v⟫` (the Euclidean dot product). -/
notation "⟪" x "," y "⟫" => Vec2.dot x y

/-- Squared Euclidean norm (avoids square root for efficiency). -/
def norm_square (v : Vec2) : Float := ⟪v, v⟫

/-- Notation for squared norm. -/
notation:max "‖" v:max "‖²" => norm_square v

/-- Euclidean norm (length of vector). -/
def vec_norm (v : Vec2) : Float := Float.sqrt ⟪v, v⟫

/-- Standard notation for norm. -/
notation:max "‖" v:max "‖" => vec_norm v

/-!
### Vector Operations
-/

/--
Normalize a vector to unit length.
Returns the original vector if it's the zero vector to avoid division by zero.
-/
def normalize (v : Vec2) : Vec2 :=
  let n := vec_norm v
  if n == 0 then v else ⟨v.x / n, v.y / n⟩

/-- Euclidean distance between two points. -/
def distance (v₁ v₂ : Vec2) : Float := vec_norm (v₁ - v₂)

/-- Convenient notation for distance. -/
notation "d(" x "," y ")" => distance x y

/-- Angle between two vectors (in radians). -/
def angle_between (v₁ v₂ : Vec2) : Float :=
  Float.acos (⟪v₁, v₂⟫ / (vec_norm v₁ * vec_norm v₂))

/-- Orthogonal projection of v₁ onto v₂. -/
def projection (v₁ v₂ : Vec2) : Vec2 :=
  (⟪v₁, v₂⟫ / norm_square v₂) • v₂

/-- 90-degree counterclockwise rotation: (x, y) ↦ (-y, x). -/
def perpendicular (v : Vec2) : Vec2 := ![-v.y, v.x]

/-!
### Matrices
-/

/-- 2×2 matrix `!![a, b; c, d]` (row-major) for linear transformations.
Entries can be accessed by index: `A 0 1 = b`. -/
structure Mat2 where
  /-- Entry (0, 0). -/
  a : Float
  /-- Entry (0, 1). -/
  b : Float
  /-- Entry (1, 0). -/
  c : Float
  /-- Entry (1, 1). -/
  d : Float
deriving BEq, Inhabited

/-- Matrix literal `!![a, b; c, d]`. -/
syntax "!![" term ", " term "; " term ", " term "]" : term
macro_rules
  | `(!![$a, $b; $c, $d]) => `(Mat2.mk $a $b $c $d)

namespace Mat2

/-- Entry access by indices. -/
def get (A : Mat2) (i j : Fin 2) : Float :=
  if i.val = 0 then (if j.val = 0 then A.a else A.b) else (if j.val = 0 then A.c else A.d)

instance : CoeFun Mat2 (fun _ => Fin 2 → Fin 2 → Float) := ⟨get⟩

instance : Repr Mat2 where
  reprPrec A _ := s!"!![{A.a}, {A.b}; {A.c}, {A.d}]"

/-- Determinant. -/
def det (A : Mat2) : Float := A.a * A.d - A.b * A.c

end Mat2

/-- Identity matrix. -/
instance : One Mat2 where
  one := !![1, 0; 0, 1]

/-- Matrix multiplication. -/
def mat_mul (A B : Mat2) : Mat2 :=
  !![A.a * B.a + A.b * B.c, A.a * B.b + A.b * B.d;
     A.c * B.a + A.d * B.c, A.c * B.b + A.d * B.d]

/-- Custom infix notation for matrix multiplication. -/
infixl:70 "∘ₘ" => mat_mul

/-- Matrix-vector multiplication. -/
def mul_vec (A : Mat2) (v : Vec2) : Vec2 :=
  ![A.a * v.x + A.b * v.y, A.c * v.x + A.d * v.y]

/-- Infix notation for matrix-vector multiplication. -/
infixl:65 "@" => mul_vec

/-!
### Affine Transformations

Affine transformations combine linear transformations with translations.
They form the core geometric transformation system for Vizagrams.
-/

/--
Affine transformation represented as matrix A and translation vector b.
Transforms point x to Ax + b.
-/
structure Mat2Vec2 where
  /-- Linear transformation component -/
  A : Mat2
  /-- Translation component -/
  b : Vec2
deriving Repr, BEq, Inhabited

/-- Treat translation vector as affine transformation. -/
instance : Coe Vec2 Mat2Vec2 where
  coe v := { A := 1, b := v }

/-- Treat linear transformation as affine transformation (no translation). -/
instance : Coe Mat2 Mat2Vec2 where
  coe M := { A := M, b := null_vec2 }

/-- Identity transformation (categorical identity morphism). -/
def identity : Mat2Vec2 := { A := 1, b := null_vec2 }

/-- Apply affine transformation to a point. -/
def apply (f : Mat2Vec2) (x : Vec2) : Vec2 := mul_vec f.A x + f.b

/-- Compose two affine transformations following categorical law: (f ∘ g)(x) = f(g(x)).
    This satisfies:
    - Associativity: (f ∘ₜ g) ∘ₜ h = f ∘ₜ (g ∘ₜ h)
    - Identity: identity ∘ₜ f = f and f ∘ₜ identity = f
-/
def compose (f g : Mat2Vec2) : Mat2Vec2 :=
  { A := f.A ∘ₘ g.A, b := (f.A @ g.b) + f.b }

/-- Infix notation for transformation application. -/
infixr:75 " ▷ " => apply

/-- Infix notation for transformation composition. -/
infixl:80 " ∘ₜ " => compose

/-- Alternative composition via multiplication operator. -/
instance : HMul Mat2Vec2 Mat2Vec2 Mat2Vec2 where
  hMul f g := compose f g

/-!
### Standard Geometric Transformations
-/

/-- Translation by vector t. -/
def translate (t : Vec2) : Mat2Vec2 :=
  { A := 1, b := t }

/-- Uniform scaling by factor s. -/
def scale (s : Float) : Mat2Vec2 :=
  { A := !![s, 0.0; 0.0, s], b := null_vec2 }

/-- Rotation by angle θ (in radians, counterclockwise). -/
def rotate (θ : Float) : Mat2Vec2 :=
  let c := Float.cos θ
  let s := Float.sin θ
  { A := !![c, -s; s, c], b := null_vec2 }

/-- Reflection across line making angle θ with x-axis. -/
def reflect (θ : Float) : Mat2Vec2 :=
  let c := Float.cos (2 * θ)
  let s := Float.sin (2 * θ)
  { A := !![c, s; s, -c], b := null_vec2 }

/-!
### Convenience Functions
-/

/-- Apply rotation transformation to a vector. -/
def rotate_vec2 (v : Vec2) (θ : Float) : Vec2 :=
  apply (rotate θ) v

/-- Point on ellipse with given angle and radii. -/
def point_on_ellipse (θ rx ry : Float) : Vec2 :=
  ![rx * Float.cos θ, ry * Float.sin θ]

/-- Angle of vector from positive x-axis (atan2 function). -/
def atan2_pi (v : Vec2) : Float :=
  Float.atan2 v.y v.x

/-- Normalize an angle to the range [0, 2π) (`adjust_angle` in Vizagrams.jl). -/
def mod_2π (θ : Float) : Float :=
  let twoPi := 2.0 * π
  let r := θ - twoPi * Float.floor (θ / twoPi)
  if r < 0 then r + twoPi else r

/-- The counter-clockwise angle in [0, 2π) from `v1` to `v2` (`angle_between_vectors` in
Vizagrams.jl). -/
def angle_ccw (v1 v2 : Vec2) : Float :=
  mod_2π (atan2_pi v2 - atan2_pi v1)

/-- The z component of the cross product: positive when `v2` is counter-clockwise from `v1`. -/
def cross (v1 v2 : Vec2) : Float :=
  v1.x * v2.y - v1.y * v2.x

/-- Create transformation matrix for general 2D rotation around origin. -/
def rotation_matrix (θ : Float) : Mat2 :=
  let c := Float.cos θ
  let s := Float.sin θ
  !![c, -s; s, c]

/-- Create transformation matrix for scaling. -/
def scaling_matrix (sx sy : Float) : Mat2 :=
  !![sx, 0; 0, sy]

/-!
### Coordinate System Utilities
-/

/-- Convert from polar coordinates (r, θ) to Cartesian. -/
def from_polar (r θ : Float) : Vec2 :=
  ![r * Float.cos θ, r * Float.sin θ]

/-- Convert from Cartesian to polar coordinates. -/
def to_polar (v : Vec2) : Float × Float :=
  (vec_norm v, atan2_pi v)

/-- Transform that maps unit square [0,1]² to given rectangle. -/
def rect_transform (corner : Vec2) (width height : Float) : Mat2Vec2 :=
  let scaling : Mat2Vec2 := { A := !![width, 0; 0, height], b := null_vec2 }
  let translation := translate corner
  translation ∘ₜ scaling

/-!
### Geometric Predicates and Tests
-/

/-- Check if two vectors are approximately equal (within floating point tolerance). -/
def approx_equal (v₁ v₂ : Vec2) (ε : Float := 1e-10) : Bool :=
  vec_norm (v₁ - v₂) < ε

/-- Check if vector is approximately zero. -/
def is_zero (v : Vec2) (ε : Float := 1e-10) : Bool :=
  vec_norm v < ε

/-- Check if two vectors are approximately orthogonal. -/
def is_orthogonal (v₁ v₂ : Vec2) (ε : Float := 1e-10) : Bool :=
  Float.abs ⟪v₁, v₂⟫ < ε

/-- Check if transformation preserves orientation (determinant > 0). -/
def preserves_orientation (t : Mat2Vec2) : Bool :=
  t.A.det > 0

end LinearAlgebra
