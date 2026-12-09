/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark
import Vizagrams.Envelope

/-!
# Text marks

Port of `marks/textmark.jl` and `marks/title.jl` of Vizagrams.jl.

A `TextMark` is a text placed at a position by one of nine anchors, rotated by an angle
around that position. A `Title` is a text mark (used by plots for their title).

| Vizagrams.jl | Lean |
|---|---|
| `TextMark(; text, pos, fontsize = 10, angle = 0, anchor = :c, fontfamily = "Helvetica", style)` | `{ text, pos, fontsize, angle, anchor, fontfamily, style : TextMark }` |
| `anchor = :c`, `:n`, `:s`, `:e`, `:w`, `:ne`, `:nw`, `:se`, `:sw` | `.c`, `.n`, `.s`, `.e`, `.w`, `.ne`, `.nw`, `.se`, `.sw` |
| `Title(; text, fontsize = 10, pos)` | `Title.of text fontsize pos` |

Julia's text mark also accepts numbers, symbols and dates as its text; in Lean the text is a
`String` (convert numbers with `toString`).
-/

open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad LinearAlgebra Sty

namespace Marks

/-- Where a text mark is placed relative to its position, as in Vizagrams.jl:

```
ne ______n______ nw
  |             |
e |      c      | w
  |_____________|
se       s       sw
```

The position is on the side of the box marked by the letter (note that east and west are
mirrored in this diagram): with `e` the text starts at the position and runs to its right,
with `w` it ends there, with `c`, `n`, `s` it is centered. Vertically, `c`, `e`, `w` put the
baseline half a font size below the position, `s`, `se`, `sw` put it at the position, and
`n`, `ne`, `nw` one font size below it. -/
inductive Anchor where
  | c | n | s | e | w | ne | nw | se | sw
deriving Repr, BEq, Inhabited

/-- The SVG text anchor and the vertical shift (in font sizes) of an anchor. -/
def Anchor.layout : Anchor → TextAnchor × Float
  | .c => (.middle, -1 / 2)
  | .e => (.start, -1 / 2)
  | .w => (.end, -1 / 2)
  | .s => (.middle, 0)
  | .se => (.start, 0)
  | .sw => (.end, 0)
  | .n => (.middle, -1)
  | .ne => (.start, -1)
  | .nw => (.end, -1)

/-- A text at `pos`, placed by `anchor` and rotated by `angle` around `pos`. -/
structure TextMark where
  text : String := ""
  pos : Vec2 := ![0, 0]
  fontsize : Float := 10
  angle : Float := 0
  anchor : Anchor := .c
  fontfamily : String := "Helvetica"
  style : Style := {}
deriving TypeName

/-- `ζ` of Vizagrams.jl: the text at the origin, shifted down by the anchor's vertical shift,
rotated by `angle`, with the anchor's SVG text anchor, then moved to `pos`; the mark's style
is applied outside. -/
instance : MarkInterface TextMark := .ofζ fun t =>
  let (ta, dy) := t.anchor.layout
  let g : 𝕋 Mark := (Prim.mk (.text ![0, 0] t.text t.fontsize 0 t.fontfamily) {} : Mark)
  t.style * (translate t.pos * (({ text_anchor := some ta } : Style) *
    (rotate t.angle * (translate ![0, dy * t.fontsize] * g))))

instance : Coe TextMark Mark := ⟨Mark.mk⟩

/-- A title: a text mark. -/
structure Title where
  textmark : TextMark
deriving TypeName

/-- The title with the given text, font size and position (`Title(; text, fontsize, pos)`). -/
def Title.of (text : String) (fontsize : Float := 10) (pos : Vec2 := ![0, 0]) : Title :=
  ⟨{ text, fontsize, pos }⟩

instance : MarkInterface Title := .ofζ fun t => 𝕋.pure (Mark.mk t.textmark)

instance : Coe Title Mark := ⟨Mark.mk⟩

end Marks
