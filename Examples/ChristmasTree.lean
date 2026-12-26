/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams

/-!
# A Christmas tree

A drawing made by composition: small marks make a tier, tiers make a tree (by recursion), and
the ornaments of a finished tree are replaced by other marks, even by whole trees.

- `poster` shows the composition step by step, and one tree with four kinds of ornaments;
- `scene` is a snowy forest made from the same parts.

The marks `Face`, `Pizza` and `Trail`, `∑` and `applytomark`, and the idea of diagrams as a
free monad, come from Vizagrams.jl and the thesis of Davi Barreira. Drawing pictures by
composition and recursion is an older tradition: Henderson's *Functional Geometry*, the picture
language of SICP, and Yorgey's `diagrams` library for Haskell.

To write both as SVG files to a directory:

```
lake env lean --run Examples/ChristmasTree.lean <dir>
```
-/

open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty Marks

namespace ChristmasTree

def fill (c : String) : Style := { fill_color := Color.of_hex? c }
def prim (p : Prim) : 𝕋 Mark := (p : Mark)
def sum (ds : List (𝕋 Mark)) : 𝕋 Mark := ds.foldl (· + ·) NilD

/-! ### 1. Small marks -/

/-- A bauble of radius 1. -/
structure Bauble where
  kind : Nat := 0
deriving TypeName

def palette : Array String := #["#E63946", "#FFC43D", "#4CC9F0", "#F78FB3", "#FFFFFF"]
def color (k : Nat) : String := palette[k % palette.size]!

instance : MarkZeta Bauble := ⟨fun b =>
  fill "#C9A227" * prim (.rect 0.4 0.5 ![0, 1.1]) +
  fill (color b.kind) * prim (.circle 1) +
  fill "#FFFFFF99" * prim (.circle 0.25 ![-0.35, 0.35])⟩

/-- A star: five kites, one rotated five times. -/
def star : 𝕋 Mark :=
  let kite := fill "#FFD60A" * prim (.polygon #[![0, 0], ![-0.24, 0.32], ![0, 1]]) +
    fill "#FFB703" * prim (.polygon #[![0, 0], ![0.24, 0.32], ![0, 1]])
  sum ((List.range 5).map fun i => rotate (2 * π * i.toFloat / 5) * kite)

/-! ### 2. A tier: branches, a garland, and one bauble per row of a table -/

def branches : 𝕋 Mark :=
  prim (.mk (.qbezier_polygon
    #[![0, 1.15], ![-1, 0], ![-0.6, 0.02], ![-0.2, -0.03], ![0.2, -0.03], ![0.6, 0.02], ![1, 0]]
    #[![-0.3, 0.35], ![-0.8, -0.13], ![-0.4, -0.17], ![0, -0.19], ![0.4, -0.17], ![0.8, -0.13],
      ![0.3, 0.35]]) {})

def ornaments : DataTable := .ofColumns! #[
  ("x", .of #[-0.46, -0.235, 0.0, 0.235, 0.46]),
  ("kind", .of #[0.0, 1.0, 2.0, 3.0, 4.0])]

def garlandY (x : Float) : Float := 0.13 + 0.5 * x * x

def garland : 𝕋 Mark :=
  let pts := (Array.range 25).map fun i =>
    let x := -0.53 + 1.06 * i.toFloat / 24
    ![x, garlandY x + 0.1]
  fill "#FFE8A3" * ((Mark.mk { pts, ws := #[0.009] : Trail }) : 𝕋 Mark)

def hang (row : DataTable) : 𝕋 Mark :=
  let x := row.getFloatD 0 "x"
  translate ![x, garlandY x] * (scale 0.08 *
    ((Mark.mk { kind := (row.getFloatD 0 "kind").toUInt64.toNat : Bauble }) : 𝕋 Mark))

def tier (leaves : Style) : 𝕋 Mark := leaves * branches + garland + (∑ hang) ornaments

/-! ### 3. The tree, by recursion: a tier with a smaller tree on top -/

def greens (n : Nat) : Style :=
  fill (#["#5CC394", "#46AE80", "#319470", "#217A5B", "#146349"][n]?.getD "#146349")

def tree (leaves : Nat → Style := greens) : Nat → 𝕋 Mark
  | 0 => tier (leaves 0) ↑[-0.2] (scale 0.28 * star)
  | n + 1 => tier (leaves (n + 1)) ↑[-0.62] (scale 0.8 * tree leaves n)

def trunk : 𝕋 Mark := fill "#7F5539" * prim (.rect 0.3 0.24)
def pine (n : Nat := 3) (leaves : Nat → Style := greens) : 𝕋 Mark := trunk ↑[-0.12] tree leaves n

/-! ### 4. The same tree, other ornaments -/

/-- `d` centered at the origin, `2 r` tall. -/
def fit (r : Float) (d : 𝕋 Mark) : 𝕋 Mark :=
  let b := bounding_box_𝕋 d
  scale (2 * r / (b.upper.y - b.lower.y)) *
    (translate ((-0.5 : Float) • (b.lower + b.upper)) * d)

/-- The tree `t` with each bauble `b` replaced by `f b`. -/
def decorate (t : 𝕋 Mark) (f : Bauble → 𝕋 Mark) : 𝕋 Mark := applytomark Bauble f t

def faces (b : Bauble) : 𝕋 Mark :=
  let f : Face :=
    { size := 1.35, smile := 1
      headstyle := fill (color b.kind) ++
        { opacity := some 1, stroke_width := some (.px 0.3) }
      eyestyle := fill "#1B263B" }
  (f : Mark)

def donuts (b : Bauble) : 𝕋 Mark :=
  let c (i : Nat) := (Color.of_hex? (color (b.kind + i))).getD (.rgb 1 1 1)
  let p : Pizza := { angles := #[2.6, 2.1, 1.58], colors := #[c 0, c 1, c 2],
                     rmajor := #[1.3], rminor := #[0.5],
                     style := { stroke_width := some (.px 0.3) } }
  (p : Mark)

/-- A whole tree, with its own baubles, as an ornament. -/
def trees (b : Bauble) : 𝕋 Mark := fit 1.75 (pine 3 fun _ => fill (color b.kind))

/-! ### 5. Figures -/

/-- `d` with its base on the line `y = 0`, centered at `x = 0`. -/
def stand (d : 𝕋 Mark) : 𝕋 Mark :=
  let b := bounding_box_𝕋 d
  translate ![-(b.lower.x + b.upper.x) / 2, -b.lower.y] * d

def label (y size : Float) (t : String) (c := "#CAD8EE") : 𝕋 Mark :=
  ({ text_anchor := some .middle } ++ fill c : Style) * prim (.text ![0, y] t size)

def captioned (d : 𝕋 Mark) (name code : String) : 𝕋 Mark :=
  stand d + label (-0.32) 0.17 name "#FFE8A3" + label (-0.56) 0.12 code

/-- Diagrams side by side, `gap` apart. -/
def beside (gap : Float) : List (𝕋 Mark) → 𝕋 Mark
  | [] => NilD
  | [d] => d
  | d :: ds => d →[gap] beside gap ds

/-- The composition, step by step. -/
def steps : 𝕋 Mark := beside 0.3 [
  captioned (fit 0.4 (Mark.mk ({} : Bauble))) "bauble" "cap + ball + shine",
  captioned (tier (greens 2)) "tier" "branches + garland + (∑ hang) ornaments",
  captioned (pine 0) "tree 0" "tier ↑ star",
  captioned (scale 0.85 * pine 1) "tree 1" "tier ↑ (scale 0.8 * tree 0)",
  captioned (scale 0.8 * pine 3) "tree 3" "tier ↑ (scale 0.8 * tree 2)"]

/-- One tree, four ornaments. -/
def variants : 𝕋 Mark :=
  let t := pine
  beside 0.35 [
    captioned t "baubles" "tree",
    captioned (decorate t faces) "faces" "applytomark Bauble faces tree",
    captioned (decorate t donuts) "donuts" "applytomark Bauble donuts tree",
    captioned (decorate t trees) "trees" "applytomark Bauble trees tree"]

def center (d : 𝕋 Mark) : 𝕋 Mark :=
  let b := bounding_box_𝕋 d
  translate ((-0.5 : Float) • (b.lower + b.upper)) * d

def poster : 𝕋 Mark := center variants ↑[0.45] center steps

/-! ### 6. A scene, from the same parts -/

/-- The arm of a snowflake: a stick, and smaller arms on both sides. -/
def arm : Nat → 𝕋 Mark
  | 0 => prim (.rect 1 0.07 ![0, 0.5])
  | n + 1 =>
    let twig := scale 0.4 * arm n
    arm 0 + sum ([0.4, 0.7].map fun y =>
      translate ![0, y] * (rotate (π / 3) * twig + rotate (-π / 3) * twig))

def flake : 𝕋 Mark := sum ((List.range 6).map fun i => rotate (π / 3 * i.toFloat) * arm 1)

/-- A number in `[0, 1)` that looks random: a well-known trick of GLSL shaders, whose constants
(also in `snow`) are of uncertain origin. -/
def noise (i : Nat) (k : Float) : Float :=
  let x := Float.sin (i.toFloat * k + 1) * 43758.5453
  x - x.floor

def snow : 𝕋 Mark := sum ((List.range 70).map fun i =>
  let s := 0.03 + 0.08 * noise i 3.7
  fill (if s > 0.07 then "#FFFFFFCC" else "#FFFFFF80") *
    (translate ![8 * noise i 12.9898 - 4, 5 * noise i 78.233 - 0.6] *
      (rotate (noise i 5.1) * (scale s * flake))))

/-- The dark trees in the background, without baubles. -/
def forest : 𝕋 Mark :=
  let at_ (x y s : Float) (d : 𝕋 Mark) := translate ![x, y] * (scale s * stand d)
  let far (n : Nat) : Style := fill (#["#2C5D68", "#265462", "#204B5A", "#1B4252"][n]?.getD "#1B4252")
  let bare := decorate (pine 3 far) fun _ => NilD
  sum [at_ (-3.6) 0.3 0.4 bare, at_ (-1.95) 0.42 0.36 bare,
       at_ 2.0 0.42 0.38 bare, at_ 3.65 0.3 0.42 bare]

/-- The decorated trees in the foreground: a large one, between two small ones. -/
def near : 𝕋 Mark :=
  let at_ (x y s : Float) (d : 𝕋 Mark) := translate ![x, y] * (scale s * stand d)
  sum [at_ (-2.8) 0.1 0.55 (decorate pine faces), at_ 2.85 0.1 0.55 (decorate pine donuts),
       at_ 0 (-0.4) 1.75 (decorate pine trees)]

def scene : 𝕋 Mark :=
  fill "#0B1D3A" * prim (.rect 5.2 8 ![0, 1.9]) + snow + forest +
  fill "#DCE9F5" * prim (.ellipse 6.5 1.6 ![0, -1.1]) + near +
  fill "#DCE9F5" * prim (.rect 0.1 8 ![0, -0.65])

/-- `d` on a dark blue background, with a margin `m`. -/
def onNight (d : 𝕋 Mark) (m : Float := 0.3) : 𝕋 Mark :=
  let b := bounding_box_𝕋 d
  let s := b.upper - b.lower
  fill "#0B1D3A" * prim (.rect (s.y + 2 * m) (s.x + 2 * m) ((0.5 : Float) • (b.lower + b.upper))) + d

/-- The part of `scene` that is shown. -/
def sceneFrame : VizBackend.Frame := { xmin := -4, ymin := -0.7, width := 8, height := 5 }

-- `#diagram` adds a margin of 5 units on each side: at 100 times the size, it is not noticed.
#diagram (VizBackend.draw (onNight poster)).scale 100
#diagram (VizBackend.draw scene (some sceneFrame)).scale 100

end ChristmasTree

open ChristmasTree in
/-- Writes `poster.svg` and `scene.svg` to the given directory (the current one by default). -/
def main (args : List String) : IO Unit := do
  let dir : System.FilePath := args.headD "."
  VizBackend.save_svg (dir / "poster.svg") (onNight poster)
  VizBackend.save_svg (dir / "scene.svg") scene (some sceneFrame)
