/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark

/-!
# Frame

Port of `marks/frame.jl` of Vizagrams.jl.

A frame is the rectangle that a plot is drawn in: its lower left corner is the origin and its
upper right corner is `size`. It is drawn with a light grey border, 1 px wide, and no fill.
The frame's `style` is applied inside the default one, so it overrides it: `{ size := (300,
200), style := { stroke_color := some (.rgb 0 0 0) } }` has a black border.

| Vizagrams.jl | Lean |
|---|---|
| `Frame(; size = (300, 200), s = S())` | `{ size, style : Frame }` |

Julia asserts that both sides are nonnegative; here they are natural numbers.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- CSS `lightgray`, `rgb(211, 211, 211)`. -/
def lightgray : Color := .rgb (211 / 255) (211 / 255) (211 / 255)

/-- A rectangle from the origin to `size`. -/
structure Frame where
  size : Nat × Nat := (300, 200)
  style : Style := {}
deriving TypeName

/-- The style of a frame (`S(:fill => :white, :stroke => :lightgray, :strokeWidth => 1.0,
:fillOpacity => 0)`). -/
def Frame.default_style : Style :=
  { fill_color := some (.rgb 1 1 1), stroke_color := some lightgray, stroke_width := some (.px 1),
    fill_opacity := some 0 }

instance : MarkInterface Frame := .ofζ fun f =>
  let w := Float.ofNat f.size.1
  let h := Float.ofNat f.size.2
  Frame.default_style * (f.style * 𝕋.pure (Mark.mk (Prim.rect h w ![w / 2, h / 2])))

instance : Coe Frame Mark := ⟨Mark.mk⟩

end Marks
