import Test.Helpers

/-! # Tests for bars and bar charts

The drawings are compared with Vizagrams.jl in the golden tests (`bar_default`,
`bar_horizontal`, `plot_bar`, `plot_bar_stacked`). These check the placement of a bar, the
heights and stacking of the bars of a chart, and the rows that are not drawn. -/

open LinearAlgebra GraphicalPrimitive GeometricPrimitive GraphicalMark FreeMonad Envelope Sty Test
open Marks Plots

namespace Test.Bar

def barTree (b : Marks.Bar) : 𝕋 Mark := ((b : Mark) : 𝕋 Mark)

/-! ## The mark -/

-- a vertical bar stands on `c`; a horizontal one starts from it
#guard
  let bb := bounding_box_𝕋 (barTree {})
  bb.lower == ![-1, 0] && bb.upper == ![1, 1]
#guard
  let bb := bounding_box_𝕋 (barTree { h := 3, w := 1, c := ![1, 2] })
  bb.lower == ![0.5, 2] && bb.upper == ![1.5, 5]
#guard
  let bb := bounding_box_𝕋 (barTree { h := 1, w := 3, orientation := .h })
  bb.lower == ![0, -0.5] && bb.upper == ![3, 0.5]
-- one rectangle, which `getmark` finds as the bar's value
#guard (flat (barTree {})).size == 1
#guard (getmark Marks.Bar (barTree { h := 2 })).map (·.h) == #[2]

/-! ## Bar charts -/

def sales : DataTable := .ofColumns! #[
  ("k", .of #["a", "a", "b", "b", "b", "c", "d", "d"]),
  ("s", .of #["p", "q", "p", "q", "r", "q", "p", "r"]),
  ("v", .of #[3.0, 5.0, 2.0, 4.0, 6.0, 7.0, 1.0, 8.0])]

def plot! (p : Except String Plot) : Plot :=
  match p with
  | .ok p => p
  | .error _ => { data := {}, spec := {}, graphic := GraphicExpression.ofFn fun _ => NilD }

/-- The stacked bar chart of the golden case `plot_bar_stacked`: a frame 200 high and a
domain from 0 to 20, so a value `v` gives a bar `10 v` high. -/
def stacked : Plot := plot! <| Plot.of sales
  #[("x", { field := "k" }), ("y", { field := "v", domain := some (.interval 0 20) }),
    ("color", { field := "s" })]
  (graphic := barTree { w := 30 })

def approx (a b : Float) : Bool := Float.abs (a - b) < 1e-9

-- a bar per row, of width 30 and height `10 v`
#guard (getmark Marks.Bar stacked).size == 8
#guard (getmark Marks.Bar stacked).all (·.w == 30)
#guard
  let hs := ((getmark Marks.Bar stacked).map (·.h)).qsort (· < ·)
  (hs.zip #[10, 20, 30, 40, 50, 60, 70, 80]).all fun (a, b) => approx a b
-- the bars of the same product are stacked: the stack of `b` (2 + 4 + 6) is 120 high
#guard
  let tops := (getmarkpath Marks.Bar stacked).map fun p => (bounding_box_𝕋 p).upper.y
  tops.any (approx · 120) && tops.any (approx · 90) &&
    tops.all (· ≤ 120 + 1e-9)
-- as in Julia, the first color is on top: in the stack of `a`, `p` (3) is above `q` (5)
#guard
  let placed := (getmarkpath Marks.Bar stacked).filterMap fun p =>
    match getmark Marks.Bar p with
    | #[b] => some (b.h, (bounding_box_𝕋 p).lower.y)
    | _ => none
  placed.any (fun (h, y) => approx h 30 && approx y 50) &&
    placed.any (fun (h, y) => approx h 50 && approx y 0)

-- a style outside the bar (`S(:fill => :blue) * Bar()`) overrides the colors of the bars that
-- are not stacked on others. A stack is `ℍ.id * lower + translate t * upper`, as Julia's
-- `beside`, and `▷` only overrides the outer action of each part: the colors inside stay.
-- Vizagrams.jl gives these fills, in another order (its `∑` goes through the rows in reverse).
#guard
  let blue : Style := { fill_color := some (.rgb 0 0 1) }
  let p := plot! <| Plot.of sales
    #[("x", { field := "k" }), ("y", { field := "v" }), ("color", { field := "s" })]
    (graphic := blue * barTree {})
  let fills := (flat p.graphicTree).filterMap (·.style.fill_color.map Color.to_hex)
  fills.qsort (· < ·) ==
    #["#0000FF", "#6388B4", "#6388B4", "#6388B4", "#EF6F6A", "#EF6F6A", "#FFAE34", "#FFAE34"]

-- a row whose color is outside the domain is not drawn
#guard
  let p := plot! <| Plot.of sales
    #[("x", { field := "k" }), ("y", { field := "v" }),
      ("color", { field := "s", domain := some (.values #[.string "p", .string "q"]) })]
    (graphic := barTree {})
  (getmark Marks.Bar p).size == 6

end Test.Bar
