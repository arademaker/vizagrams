/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Face

Port of `marks/face.jl` of Vizagrams.jl.

A face is a head, two eyes and a smile, `size` wide around `center`:

- the head, a white circle with a black stroke, at opacity 0.5, styled further by
  `headstyle`;
- the eyes, two blue circles, styled further by `eyestyle`;
- the smile, a quadratic Bézier curve that bends up for `smile = 1` and down for
  `smile = -1` (`0` is a straight mouth), unfilled, styled further by `smilestyle`.

The styles given are applied over the defaults, so `headstyle := { fill_color := c }` makes
a face of color `c`.

| Vizagrams.jl | Lean |
|---|---|
| `Face(; center = [0, 0], size = 1, eyestyle = S(), headstyle = S(), smile = 0, smilestyle = S())` | `{ center, size, eyestyle, headstyle, smile, smilestyle : Face }` |

Julia's `S(:fill => "none")` of the smile is a transparent fill here (`Color.transparent`):
it keeps the fill of the styles above the face off the smile, as in Julia.

Differences from Vizagrams.jl (see `DEVIATIONS.md`, "Faces"):
- Julia asserts that `smile` is in `[-1, 1]`; here it is clamped to it.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- A face (`Face` of Julia): a head, two eyes and a smile, `size` wide around `center`. -/
structure Face where
  center : Vec2 := ![0, 0]
  size : Float := 1
  eyestyle : Style := {}
  headstyle : Style := {}
  /-- How much the face smiles, from `-1` (a frown) to `1`. -/
  smile : Float := 0
  smilestyle : Style := {}
deriving TypeName

instance : MarkZeta Face := .mk fun f =>
  let smile := max (-1) (min 1 f.smile)
  let eyestyle := ({ fill_color := some (.rgb 0 0 1) } : Style) ++ f.eyestyle
  let head₀ : Style :=
    { fill_color := some (.rgb 1 1 1)
      stroke_color := some (.rgb 0 0 0)
      opacity := some 0.5 }
  let headstyle := head₀ ++ f.headstyle
  let smilestyle := ({ fill_color := some Color.transparent } : Style) ++ f.smilestyle
  let circle : 𝕋 Mark := (Prim.circle 1 : Mark)
  let head := scale 5 * circle
  let eyes := translate ![2, 2] * circle + translate ![-2, 2] * circle
  let mouth : 𝕋 Mark := translate ![0, smile] * (translate ![0, -1.5] * (scale 2 *
    ((Prim.mk (.qbezier #[![-1.3, 0], ![1.3, 0]] #[![0, -smile]]) {} : Mark) : 𝕋 Mark)))
  translate f.center * (scale (f.size / 5) *
    (headstyle * head + eyestyle * eyes + smilestyle * mouth))

instance : Coe Face Mark := ⟨Mark.mk⟩

end Marks
