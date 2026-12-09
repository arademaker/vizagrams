/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Marks.Hist

/-!
# Pizza

Port of `marks/pizza.jl` of Vizagrams.jl.

A pizza (a pie chart, or a donut chart when `rminor > 0`) is a slice per angle of `angles`,
one after the other counter-clockwise, starting at `angleinit` (an angle of `0` starts
pointing down, as for `Geom.slice`). Slice `i` spans `angles[i]`, between the radii
`rminor[i]` and `rmajor[i]`, is filled with `colors[i]`, and has a white stroke 2 px wide
with round corners. `style` is applied to each slice, over these defaults. A slice of angle
`0` is not drawn.

| Vizagrams.jl | Lean |
|---|---|
| `Pizza(; angles = [1, 1], colors = map(x -> :steelblue, angles), rmajor = 1, rminor = 0, center = [0, 0], angleinit = 0, style = S())` | `{ angles, colors, rmajor, rminor, center, angleinit, style : Pizza }` |
| `rmajor = r`, `rmajor = [r₁, …, rₙ]` (the same for `rminor`) | `rmajor := #[r]`, `rmajor := #[r₁, …, rₙ]` |

Differences from Vizagrams.jl (see `DEVIATIONS.md`, "Pizzas"):
- Julia fails when `colors`, or `rmajor` and `rminor` given as vectors, do not have one value
  per angle. Here a slice without a color is steelblue, and a slice without a radius takes the
  last radius.
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- A pizza (`Pizza` of Julia): a slice per angle of `angles`, one after the other. -/
structure Pizza where
  angles : Array Float := #[1, 1]
  colors : Array Color := angles.map fun _ => steelblue
  rmajor : Array Float := #[1]
  rminor : Array Float := #[0]
  center : Vec2 := ![0, 0]
  angleinit : Float := 0
  style : Style := {}
deriving TypeName

/-- The `i`-th value of `xs`, or its last value (`0` if it has none). -/
private def nthOrLast (xs : Array Float) (i : Nat) : Float := xs.getD i (xs.back?.getD 0)

instance : MarkZeta Pizza := .mk fun p =>
  let n := p.angles.size
  -- the angle at which each slice starts: the sum of the angles before it
  let acc := (List.range n).toArray.map fun i => (p.angles.extract 0 i).foldl (· + ·) 0
  let slice (i : Nat) : 𝕋 Mark :=
    let ang := p.angles[i]!
    if ang == 0 then NilD else
    let base : Style :=
      { fill_color := some (p.colors.getD i steelblue)
        stroke_color := some (.rgb 1 1 1)
        stroke_width := some (.px 2)
        stroke_linejoin := some .round }
    base * (translate p.center * (p.style *
      ((Prim.slice (nthOrLast p.rmajor i) (nthOrLast p.rminor i) ![0, 0] ang acc[i]! : Mark) :
        𝕋 Mark)))
  match (List.range n).map slice with
  | [] => NilD
  | s :: ss => rotate p.angleinit * ss.foldl (· + ·) s

instance : Coe Pizza Mark := ⟨Mark.mk⟩

end Marks
