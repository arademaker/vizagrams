/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams
import Test.Tutorials.Polar
import Test.Gallery.FloatingBar
import Test.Gallery.GroupedBar
import Test.Gallery.Nightingale
import Test.Gallery.Histogram
import Test.Gallery.BoxPlot
import Test.Gallery.Penguins
import Test.Gallery.Minard
import Test.Gallery.Moritz
import Test.Gallery.Pca
import Docs.Tutorials.CustomMarks
import Docs.Tutorials.DataVisualization
import Docs.Tutorials.Composite

/-!
# Golden test cases

The diagrams of `docs/Golden/reference.jl`, written in Lean as literally as possible: the
same primitives with the same defaults (`Circle()` is a circle of radius 1, `Square()` a
square of side 1, `RegularPolygon(n=3)` a triangle of radius 1) and the same styles (Julia's
CSS color names: `:green` is `rgb(0, 128, 0)`; `strokeWidth` is in pixels). Unstyled
primitives are left unstyled, as in Julia.

`lake exe golden <dir>` writes the SVG and bounding box of each case, and
`scripts/golden.sh` compares them with the Vizagrams.jl references in `docs/Golden/ref/`.
-/

namespace Golden

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Sty Envelope

/-- `Circle()`. -/
def circle : 𝕋 Mark := (Prim.circle 1 : Mark)
/-- `Square()`. -/
def square : 𝕋 Mark := (Prim.square 1 : Mark)
/-- `RegularPolygon(n=3)`. -/
def triangle : 𝕋 Mark := (Prim.regular_polygon 3 : Mark)

def red : Color := .rgb 1 0 0
def green : Color := .rgb 0 (128 / 255) 0
def blue : Color := .rgb 0 0 1
def white : Color := .rgb 1 1 1
def black : Color := .rgb 0 0 0

/-- `S(:fill => c)`. -/
def fill (c : Color) : Style := { fill_color := some c }

/-- `S(:fill => :red, :stroke => :blue, :strokeWidth => 2)`. -/
def redBlue2 : Style :=
  { fill_color := some red, stroke_color := some blue, stroke_width := some (.px 2) }

def d1 : 𝕋 Mark := circle + translate ![2, 0] * square

/-- `Rectangle(h=h, w=w)`. -/
def rectangle (h w : Float) : 𝕋 Mark := (Prim.rect h w : Mark)

/-- An arrow as a diagram. -/
def arrow (a : Marks.Arrow) : 𝕋 Mark := (a : Mark)

/-- The nine anchors of a text mark on a 3 × 3 grid, each with a dot at its position. -/
def textmarkAnchors : 𝕋 Mark :=
  let anchors : List (Marks.Anchor × String × Float × Float) :=
    [(.nw, "nw", 0, 0), (.n, "n", 1, 0), (.ne, "ne", 2, 0),
     (.w, "w", 0, 1), (.c, "c", 1, 1), (.e, "e", 2, 1),
     (.sw, "sw", 0, 2), (.s, "s", 1, 2), (.se, "se", 2, 2)]
  anchors.foldl (fun acc (a, name, i, j) =>
    acc + translate ![60 * i, -40 * j] *
      ((({ text := s!"anchor {name}", anchor := a, fontsize := 10 } : Marks.TextMark) : Mark) +
        scale 1.5 * circle)) NilD

/-- Code 5.5 of the thesis, without its text mark:
`d3 + T(-1,0)∗d1` with `d1 = S(:fill=>:red,:strokeWidth=>10,:stroke=>:black)Circle(r=1.5) +
T(1.5,0)R(π/4)∗Square(l=2)` and `d3 = U(4)S(:opacity=>0.1)Rectangle(h=1,w=2)`. -/
def thesis55 : 𝕋 Mark :=
  let d1 : 𝕋 Mark :=
    ({ fill_color := some red, stroke_width := some (.px 10), stroke_color := some black } :
      Style) * (Prim.circle 1.5 : Mark) +
    translate ![1.5, 0] * (rotate (π / 4) * (Prim.square 2 : Mark))
  let d3 : 𝕋 Mark := scale 4 * (({ opacity := some 0.1 } : Style) * rectangle 1 2)
  d3 + translate ![-1, 0] * d1

def d8 : 𝕋 Mark :=
  translate ![3, 0] * circle + translate ![0, 2] * triangle + rotate (π / 10) * (scale 2 * square)

/-- `sierpinski(n)` of the tutorial. -/
def sierpinski : Nat → 𝕋 Mark
  | 0 => (Prim.polygon #[![1, 0], ![0, 0], ![1 / 2, 1]] : Mark)
  | n + 1 =>
    let t := sierpinski n
    scale 0.5 * (translate ![-1 / 2, 0] * t + translate ![0, 1] * t + translate ![1 / 2, 0] * t)

/-- `Line([[0, 0], [3, 0], [3, 3]])` with `S(:stroke => :red, :strokeWidth => 5)`. -/
def redLine : 𝕋 Mark :=
  ({ stroke_color := some red, stroke_width := some (.px 5) } : Style) *
    (Prim.mk (.polyline #[![0, 0], ![3, 0], ![3, 3]]) {} : Mark)

/-- The data of the graphic expression cases. `reference.jl` gives Julia the rows in reverse
order, since its `op_alg` combines them in reverse (DEVIATIONS.md, "Graphic expressions"). -/
def gexprData : DataTable := .ofColumns! #[
  ("r", .of #[0.5, 1.0, 0.75, 0.25]),
  ("c", .of #["a", "a", "b", "b"])]

/-- `row -> Circle(r = row.r)`. -/
def bubble (row : DataTable) : 𝕋 Mark := (Prim.circle (row.getFloatD 0 "r") : Mark)

/-- The scales of the axis cases. -/
def sx : Encodings.Scale := .linear { domain := (0, 10), codomain := (0, 300) }
def sy : Encodings.Scale := .linear { domain := (10, 46), codomain := (0, 200) }
def sc : Encodings.Scale :=
  .categorical { domain := #[.string "USA", .string "Europe", .string "Japan"], codomain := (0, 300) }
def lsx : Scales.Linear := { domain := (0, 10), codomain := (0, 300) }
def lsy : Scales.Linear := { domain := (10, 46), codomain := (0, 200) }

/-- `∑(op = (x, y) -> x → (T(0.5, 0), y))`: the circles of a group side by side. -/
def sideBySide : GraphicExpression DataTable := ∑ (op := (· →[0.5] ·)) bubble

/-- A small dataset with the columns of the cars dataset of the thesis's Figs. 5.8 and 5.9. -/
def cars : DataTable := .ofColumns! #[
  ("Horsepower", .of #[(130 : Int), 165, 95, 97, 88, 90, 113, 46, 150, 65, 75, 200]),
  ("Miles_per_Gallon", .of #[18.0, 15.0, 24.0, 27.0, 27.0, 26.0, 24.0, 26.0, 16.0, 35.0, 31.0, 10.0]),
  ("Origin", .of #["USA", "USA", "Japan", "Japan", "Japan", "Europe", "Europe", "Europe", "USA",
    "Japan", "Japan", "USA"]),
  ("Acceleration", .of #[12.0, 11.5, 15.0, 14.5, 14.5, 14.5, 13.5, 20.5, 12.5, 19.0, 16.5, 15.0]),
  ("Cylinders", .of #[(8 : Int), 8, 4, 4, 4, 4, 4, 4, 8, 4, 4, 6])]

/-- A dataset of two series, for line plots. -/
def series : DataTable := .ofColumns! #[
  ("t", .of #[(1 : Int), 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]),
  ("v", .of #[1.0, 3.0, 2.0, 5.0, 4.0, 6.0, 2.0, 2.5, 3.5, 3.0, 4.5, 5.5]),
  ("s", .of #["a", "a", "a", "a", "a", "a", "b", "b", "b", "b", "b", "b"])]

/-- Sales of products `k`, by store `s`, for bar charts. -/
def sales : DataTable := .ofColumns! #[
  ("k", .of #["a", "a", "b", "b", "b", "c", "d", "d"]),
  ("s", .of #["p", "q", "p", "q", "r", "q", "p", "r"]),
  ("v", .of #[3.0, 5.0, 2.0, 4.0, 6.0, 7.0, 1.0, 8.0])]

/-- Scores of three groups `g`, for box plots. -/
def scores : DataTable := .ofColumns! #[
  ("g", .of ((#["a", "b", "c"].flatMap fun g => Array.replicate 8 g))),
  ("v", .of #[3.0, 5.0, 4.0, 6.0, 5.5, 4.5, 9.0, 5.0, 7.0, 8.0, 6.5, 7.5, 9.5, 8.5, 7.0, 2.0,
    4.0, 4.5, 3.0, 5.0, 4.0, 3.5, 4.5, 6.0])]

/-- The data of the pie chart of tutorial 6. -/
def slices : DataTable := .ofColumns! #[
  ("x", .of #[(1 : Int), 2, 3, 5, 1, 2]),
  ("y", .of #[(10 : Int), 10, 20, 10, 20, 30]),
  ("k", .of #["key1", "key2", "key3", "key4", "key5", "key6"])]

/-- The data of the radar plots of tutorial 6 (with the columns `d` and `e` of Julia's
`Random.seed!(4)`). -/
def radar : DataTable := .ofColumns! #[
  ("y", .of #[(10 : Int), 10, 20, 10, 20, 30]),
  ("k", .of #["key1", "key2", "key3", "key4", "key5", "key6"]),
  ("d", .of #[(1 : Int), 1, 1, 1, 0, 0]),
  ("e", .of #[(1 : Int), 3, 2, 3, 2, 3])]

/-- The angles of the six keys of `radar`, `range(0, 2π, length = 7)` without the last. -/
def radarAngles : Encodings.Codomain :=
  .values ((Encodings.linspace 0 (2 * π) 7).pop.map .float)

/-- `0:0.5:10`, for `replot`. -/
def rx : Array Float := (Array.range 21).map (·.toFloat * 0.5)

/-- The two plots of `replot` in Vizagrams.jl's `test_quickplot.jl` (with fewer points). -/
def replot1 : Except String Marks.Plot :=
  Marks.plot #[("x", .of rx), ("y", .of (rx.map Float.sin))]
      (graphic := GraphicExpression.lineplot (detail := none))
def replot2 : Except String Marks.Plot :=
  Marks.plot #[("x", .of rx),
      ("y", .of (rx.map fun x => Float.cos (Float.sqrt x))),
      ("color", .of (rx.map fun x => Float.cos (Float.sqrt x)))]
      (graphic := GraphicExpression.scatter (Prim.circle 1 : Mark))

/-- Measures for a histogram. -/
def measures : Array Float := #[12.65, 12.98, 10.8, 8.23, 7.75, 9.91, 12.85, 13.97, 12.36, 9.62, 8.38, 9.89, 12.89, 14.72, 13.83, 11.14, 9.24, 10.0, 12.82, 15.24, 15.13, 12.72, 10.34, 10.28, 12.73, 15.54, 16.24, 14.31, 11.63, 10.79, 12.66, 15.65, 17.12, 15.84, 13.09, 11.52, 12.69, 15.64, 17.77, 17.24]

/-- A histogram as a tree of marks. -/
def hist (h : Marks.Hist) : 𝕋 Mark := ((h : Mark) : 𝕋 Mark)

/-- An area as a tree of marks. -/
def area (a : Marks.Area) : 𝕋 Mark := ((a : Mark) : 𝕋 Mark)

/-- A trail as a tree of marks. -/
def trail (t : Marks.Trail) : 𝕋 Mark := ((t : Mark) : 𝕋 Mark)

/-- A box plot as a tree of marks. -/
def boxplot (b : Marks.BoxPlot) : 𝕋 Mark := ((b : Mark) : 𝕋 Mark)

/-- A face as a tree of marks. -/
def face (f : Marks.Face) : 𝕋 Mark := ((f : Mark) : 𝕋 Mark)

/-- A pizza as a tree of marks. -/
def pizza (p : Marks.Pizza) : 𝕋 Mark := ((p : Mark) : 𝕋 Mark)

/-- A bar as a tree of marks. -/
def bar (b : Marks.Bar) : 𝕋 Mark := ((b : Mark) : 𝕋 Mark)

/-- CSS `steelblue`, `rgb(70, 130, 180)`. -/
def steelblue : Color := .rgb (70 / 255) (130 / 255) (180 / 255)

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Marks.Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- Code 5.10 (Fig. 5.8), with circles of radius 5. -/
def plt : 𝕋 Mark := plotD <| Marks.Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Origin" })]
  (graphic := ((Prim.circle 5 : Mark) : 𝕋 Mark))

/-- The diagram of Code 5.11. -/
def plotMark : 𝕋 Mark :=
  ({ fill_color := some white, stroke_color := some black } : Style) * (Prim.circle 2 : Mark) +
    circle + translate ![2, 0] * square

/-- Code 5.11 (Fig. 5.9): the diagram as the mark of a scatter plot (`Mark(d)`). -/
def newPlt : 𝕋 Mark := plotD <| Marks.Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Origin" }), ("size", { field := "Acceleration" })]
  (graphic := Mark.mk plotMark)

/-- The cases, named as in `docs/Golden/reference.jl`. -/
def cases : List (String × 𝕋 Mark) := [
  ("readme_diag1", d1),
  ("readme_diag2", ({ fill_color := some white, stroke_color := some black } : Style) *
    (Prim.circle 2 : Mark) + d1),
  ("basics_01", circle),
  ("basics_03", square),
  ("basics_04", rotate (π / 4) * square),
  ("basics_05", redBlue2 * square),
  ("basics_06", redBlue2 * (rotate (π / 4) * square)),
  ("basics_07", fill blue * circle + fill red * triangle + fill green * square),
  ("basics_08", d8),
  ("basics_09", fill blue * d8 + translate ![2, -2] * redLine),
  ("basics_10", (circle + translate ![2, 0] * circle) +
    translate ![5, 0] * (rotate (π / 5) * (fill blue * d8))),
  ("basics_11", circle → circle ↑ square),
  ("basics_12", circle →[0.5] circle →[0.5] circle),
  ("basics_13", circle →[0.5] circle →[0.5] circle →[0.5] circle →[0.5] circle),
  ("basics_17", sierpinski 5),
  ("default_line", (Prim.mk (.polyline #[![0, 0], ![2, 0], ![2, 1]]) {} : Mark) +
    translate ![0, -1] * square),
  -- stacking next to the empty diagram moves nothing (Julia's `beside`)
  ("beside_empty_left", NilD →[0.5] circle),
  ("beside_empty_middle", circle →[0.5] NilD →[0.5] square),
  -- graphic expressions: group by `c`, the groups one above the other, the circles of each
  -- group side by side
  ("gexpr_nested", (∑ (i := "c") (op := (· ↑[0.5] ·)) sideBySide) gexprData),
  ("gexpr_style", (fill red * sideBySide) gexprData),
  -- opacity
  ("opacity_thesis", thesis55),
  -- the stroke covers the fill: with `opacity` the fill does not show through the stroke
  ("opacity_stroke_fill",
    ({ fill_color := some red, stroke_color := some blue, stroke_width := some (.px 60),
       opacity := some 0.5 } : Style) * circle),
  ("fill_stroke_opacity",
    ({ fill_color := some red, fill_opacity := some 0.3, stroke_color := some blue,
       stroke_opacity := some 0.6, stroke_width := some (.px 20) } : Style) * square),
  -- a frame as in the thesis: no fill, a black stroke, over a red circle
  ("frame_fill_opacity_0",
    fill red * circle +
      ({ fill_opacity := some 0, stroke_color := some black } : Style) * rectangle 1 3),
  -- a color with alpha (`"#FF000080"`) over a blue square
  ("fill_rgba", translate ![0.5, 0] * (fill blue * square) + fill ⟨1, 0, 0, 128 / 255⟩ * circle),
  -- the inner opacity overrides the outer one, they do not multiply
  ("opacity_nested",
    ({ opacity := some 0.2 } : Style) *
      (({ fill_color := some blue, opacity := some 0.8 } : Style) * circle +
        translate ![2.5, 0] * (fill blue * circle))),
  -- text, measured with the font metrics, next to a square
  ("text_plain", (Prim.text ![0, 0] "Horsepower 0.25" 20 : Mark) + translate ![0, -10] * scale 10 * square),
  ("text_anchor_middle", (Prim.text ![0, 0] "Miles_per_Gallon" 20 { text_anchor := some .middle } : Mark) +
    translate ![0, -10] * scale 10 * square),
  ("text_anchor_end", (Prim.text ![0, 0] "Origin" 20 { text_anchor := some .end } : Mark) +
    translate ![0, -10] * scale 10 * square),
  ("text_rotated", (Prim.text ![0, 0] "Acceleration" 20 {} (π / 2) : Mark) + scale 10 * square),
  -- the nine anchors of a text mark, each with a dot at its position
  ("textmark_anchors", textmarkAnchors),
  ("textmark_rotated",
    (({ text := "Miles_per_Gallon", fontsize := 12, angle := π / 2, anchor := .s } :
      Marks.TextMark) : Mark) + scale 4 * circle),
  ("textmark_title", ((Marks.Title.of "My title" 13 : Marks.Title) : Mark) +
    translate ![0, -20] * scale 10 * square),
  -- an axis title centered below an axis (as `xaxis` does)
  ("textmark_align_title",
    let a := arrow { pts := #[![0, 0], ![100, 0]], headsize := 4 }
    let t : 𝕋 Mark :=
      (({ text := "Horsepower", pos := ![0, -15], anchor := .n } : Marks.TextMark) : Mark)
    a + acenter a t * t),
  -- arrows: the default (scaled), a polyline with a red head, from coordinates, no head,
  -- and a circle as the head
  ("arrow_default", scale 50 * arrow {}),
  ("arrow_polyline", scale 30 * arrow
    { pts := #[![0, 0], ![2, 1], ![3, -1]], headsize := 0.5, headstyle := fill red }),
  ("arrow_xy", scale 20 * arrow (Marks.Arrow.ofXY #[0, 1, 2, 4] #[0, 2, 1, 1])),
  ("arrow_nohead", arrow { pts := #[![0, 0], ![60, 0]], headsize := 0 } + scale 5 * circle),
  ("arrow_circle_head", scale 30 * arrow
    { pts := #[![0, 0], ![2, 2]], headsize := 0.4, headmark := some (Prim.circle 0.2) }),
  -- circles aligned with the corners and the center of a rectangle
  ("align_corners",
    let b : 𝕋 Mark := scale 20 * rectangle 2 4
    let c : 𝕋 Mark := fill red * (Prim.circle 5 : Mark)
    b + (aleft b c * atop b c) * c + (aright b c * atop b c) * c +
      (aleft b c * abottom b c) * c + (aright b c * abottom b c) * c +
      let sq : 𝕋 Mark := translate ![30, 15] * (Prim.square 8 : Mark)
      (acenter b sq * amiddle b sq) * sq),
  -- guides: frames, grids and axes
  -- (with a filled shape, so that a shifted copy fails the comparison)
  ("frame_default", (({} : Marks.Frame) : Mark) + translate ![150, 100] * (Prim.circle 40 : Mark)),
  ("frame_styled",
    let st : Style := { stroke_color := some blue, stroke_width := some (.px 3) }
    (({ size := (120, 80), style := st } : Marks.Frame) : Mark) +
    translate ![60, 40] * (Prim.circle 20 : Mark)),
  ("grid_lines",
    (({ positions := #[![0, 0], ![30, 0], ![60, 0], ![90, 0]], l := 60 } : Marks.Grid) : Mark) +
    (({ positions := #[![0, 0], ![0, 20], ![0, 40], ![0, 60]], l := 90, angle := 0 } :
      Marks.Grid) : Mark) +
    (({ size := (90, 60) } : Marks.Frame) : Mark) + translate ![45, 30] * (Prim.circle 12 : Mark)),
  ("xaxis_linear", Axes.inferxaxis sx (title := "Horsepower")),
  -- (drawn with the `YAxis` mark, whose `ζ` is `inferyaxis`)
  ("yaxis_linear",
    let a : Marks.YAxis :=
      { scale := sy, title := "Miles_per_Gallon", titleangle := π / 2, nticks := 5 }
    ((a : Mark) : 𝕋 Mark)),
  ("xaxis_categorical", Axes.inferxaxis sc (title := "Origin")),
  ("xaxis_custom", Axes.inferxaxis sx (title := "Acceleration")
    (tickvalues := some #[.float 0, .float 2.5, .float 5, .float 7.5, .float 10])
    (axislength := some 200) (ticktextangle := π / 2) (ticktextsize := 9)),
  ("yaxis_ticktexts", Axes.inferyaxis
    (.categorical { domain := #[.int 4, .int 6, .int 8], codomain := (0, 100) })
    (title := "Cylinders") (ticktexts := some #["four", "six", "eight"])),
  ("axes_plot",
    (({ size := (300, 200) } : Marks.Frame) : Mark) +
    (({ positions := #[0, 2.5, 5, 7.5, 10].map fun t => ![lsx t, 0], l := 200 } :
      Marks.Grid) : Mark) +
    (({ positions := #[10, 20, 30, 40].map fun t => ![0, lsy t], l := 300, angle := 0 } :
      Marks.Grid) : Mark) +
    (({ scale := sx, title := "Horsepower", nticks := 5 } : Marks.XAxis) : Mark) +
    let a : Marks.YAxis :=
      { scale := sy, title := "Miles_per_Gallon", titleangle := π / 2, nticks := 5 }
    (a : Mark)),
  -- legends: categorical colors, sizes, a color bar, categories mapped to sizes
  ("legend_categorical",
    let sc : Encodings.Scale := .categoricalColor
      (Scales.CategoricalColor.between #[.string "USA", .string "Europe", .string "Japan"] red blue)
    let l : Marks.Legend := { scale := sc, fmark := Marks.Legend.color_circle, title := "Origin" }
    (l : Mark)),
  ("legend_size",
    let l : Marks.Legend := { scale := .linear { domain := (0, 100), codomain := (2, 10) },
                              fmark := Marks.Legend.size_circle, title := "Weight" }
    (l : Mark)),
  ("legend_colorbar",
    let sc : Encodings.Scale := .linearColor (Scales.LinearColor.between (0, 50) blue red)
    let l : Marks.Legend :=
      { scale := sc, fmark := Marks.Legend.size_circle, title := "Horsepower" }
    (l : Mark)),
  ("legend_categorical_size",
    let sc : Encodings.Scale :=
      .categorical { domain := #[.int 4, .int 6, .int 8], codomain := (2, 8) }
    let l : Marks.Legend :=
      { scale := sc, fmark := Marks.Legend.size_circle, title := "Cylinders", pad := 8 }
    (l : Mark)),
  -- plots: the thesis's Code 5.10, 5.11 and 5.12, a line plot and a plot with a title
  ("plot_scatter", plt),
  ("plot_diagram_mark", newPlt),
  ("plot_composition",
    let title : Marks.TextMark := { text := "Creating a New Viz", anchor := .c, fontsize := 20 }
    let frame : 𝕋 Mark := ({ fill_opacity := some 0, stroke_color := some black } : Style) *
      (translate ![400, 100] * (Prim.rect 370 1000 : Mark))
    newPlt + translate ![470, 0] * plt + frame + translate ![400, 250] * (title : Mark)),
  ("plot_line", plotD <| Marks.Plot.of series
    #[("x", { field := "t" }), ("y", { field := "v" }), ("color", { field := "s" })]
    (graphic := (Prim.mk (.polyline #[![0, 0], ![1, 1]]) {} : Mark))),
  -- color legends of the other kinds of scales: a color bar, and ordinal colors
  ("plot_color_quantitative", plotD <| Marks.Plot.of cars
    #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
      ("color", { field := "Acceleration" })]),
  ("plot_color_ordinal", plotD <| Marks.Plot.of cars
    #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
      ("color", { field := "Cylinders" })]),
  ("plot_title", plotD <| Marks.Plot.of cars
    #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" })]
    (config := { title := "Cars", figsize := (200, 150) })),
  -- bars: the mark, and bar charts with and without stacked colors
  ("bar_default", scale 30 * bar {} + translate ![100, 0] * (scale 10 * bar { h := 3, w := 1, c := ![1, 2] })),
  ("bar_horizontal", scale 20 * bar { h := 1, w := 3, orientation := .h } +
    translate ![100, 0] * (scale 20 * bar { h := 2, w := 1, angle := π / 6 })),
  ("plot_bar", plotD <| Marks.Plot.of sales
    #[("x", { field := "k" }), ("y", { field := "v", domain := some (.interval 0 10) })]
    (graphic := ({ fill_color := some steelblue } : Style) * bar { w := 30 })),
  -- histograms: the mark, and the plot of binned data (as `test_histogram.jl`)
  ("hist_default", scale 20 * hist {} + translate ![150, 0] * (scale 10 * hist
    { xs := #[1, 2, 3], ys := #[5, 2, 8], style := { fill_color := some (.rgb 1 0 0) } })),
  ("plot_hist", plotD <| Marks.plot #[("x", .of (Marks.bindata measures)),
    ("y", .of (Marks.countbin measures))] (graphic := hist {})),
  ("plot_bar_stacked", plotD <| Marks.Plot.of sales
    #[("x", { field := "k" }), ("y", { field := "v", domain := some (.interval 0 20) }),
      ("color", { field := "s" })]
    (graphic := ({ stroke_color := some black } : Style) * bar { w := 30 })),
  -- areas: the mark, and an area chart with an area per color
  ("area_default", scale 30 * area {} + translate ![60, 0] * (scale 20 * area
    { pts := #[![0, 1], ![1, 3], ![2, 2], ![3, 4]], color := .rgb 0 0 1, opacity := 0.6,
      level := -1 })),
  ("plot_area", plotD <| Marks.Plot.of series
    #[("x", { field := "t" }), ("y", { field := "v" }), ("color", { field := "s" })]
    (graphic := area {})),
  -- trails: a single width, and a width per point
  ("trail_default", scale 20 * trail { pts := #[![0, 0], ![2, 1], ![4, 0], ![6, 2]], ws := #[0.3] } +
    translate ![150, 0] * (({ fill_color := some steelblue } : Style) * (scale 20 * trail
      { pts := #[![0, 0], ![2, 0], ![3, 2], ![1, 3]], ws := #[0.1, 0.4, 0.2, 0.6] }))),
  -- box plots: the mark, and a box plot per group
  ("boxplot_default", scale 20 * boxplot {} + translate ![80, 0] *
    (({ fill_color := some steelblue } : Style) * (scale 10 * boxplot
      { data := #[10.0, -2.0, 3.5, 3.5, 7.25, 0.0, 1.0, 20.0], box_width := 3 }))),
  ("plot_boxplot", plotD <| Marks.Plot.of scores
    #[("x", { field := "g" }), ("y", { field := "v" }), ("color", { field := "g" })]
    (graphic := boxplot {})),
  -- faces, as in tutorial 2 (with a red smile in place of the dashed one)
  ("face_default", scale 20 * (face {} → face { eyestyle := { fill_color := some (.rgb 1 0 0) } } →
    face { smile := 1 } → face { smilestyle := { stroke_color := some (.rgb 1 0 0) }, smile := -1 } →
    face { headstyle := { fill_color := some (.rgb (128 / 255) (128 / 255) (128 / 255)) } })),
  -- pizzas: the mark (a pie and a donut), and the pie chart of tutorial 6
  ("pizza_default", scale 40 * pizza {} + translate ![100, 0] * (scale 40 * pizza
    { angles := #[1, 2, 0, 3], colors := #[.rgb 1 0 0, .rgb 0 (128 / 255) 0, .rgb 0 0 1,
        .rgb 1 (165 / 255) 0], rmajor := #[1, 0.8, 1, 0.9], rminor := #[0.4],
      angleinit := π / 4, style := { stroke_width := some (.px 1) } })),
  ("plot_pizza", plotD <| Marks.Plot.of slices
    #[("color", { field := "k", datatype := some .nominal }),
      ("angle", { field := "x"
                  datatype := some .quantitative
                  domain := some (.interval 0 14)
                  codomain := some (.interval 0 (2 * π)) }),
      ("r", { field := "y", codomain := some (.interval 80 120) })]
    (graphic := pizza {}) (config := { figsize := (300, 250) })),
  -- the radar plots of tutorial 6, in polar coordinates
  ("plot_radar", plotD <| Marks.Plot.of radar
    #[("r", { field := "y"
              datatype := some .quantitative
              domain := some (.interval 0 30)
              codomain := some (.interval 0 150) }),
      ("angle", { field := "k", datatype := some .nominal, codomain := some radarAngles })]
    (graphic := ((Prim.polygon #[![0, 0], ![1, 0], ![0, 1]] : Mark) : 𝕋 Mark) +
      ({ fill_color := some steelblue, opacity := some 1 } : Style) *
        ((Prim.circle 10 : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 300), coordinate := some .polar })),
  ("plot_radar_donut", plotD <| Marks.Plot.of radar
    #[("r", { field := "y"
              datatype := some .quantitative
              domain := some (.interval 0 40)
              codomain := some (.interval 70 150) }),
      ("angle", { field := "k", datatype := some .nominal, codomain := some radarAngles }),
      ("color", { field := "d", datatype := some .nominal }),
      ("size", { field := "e", datatype := some .quantitative })]
    (graphic := ((Prim.polyline #[![0, 0], ![1, 1]] : Mark) : 𝕋 Mark) +
      ({ opacity := some 1 } : Style) * ((Prim.circle 1 : Mark) : 𝕋 Mark))
    (config := { figsize := (300, 300), coordinate := some .polar })),
  -- the pie charts of tutorial 6 built from `Slice` (`Test/Tutorials/Polar.lean`)
  ("plot_pizza_slices", ((Tutorials.Polar.slicePlt : Mark) : 𝕋 Mark)),
  ("plot_pizza_labels", ((Tutorials.Polar.labelPlt : Mark) : 𝕋 Mark)),
  ("plot_replot", match replot1, replot2 with
    | .ok p1, .ok p2 => Marks.Plot.replot p1 p2
    | _, _ => NilD),
  ("gallery_floatingbar", plotD Gallery.FloatingBar.plt),
  ("gallery_groupedbar", plotD Gallery.GroupedBar.plt),
  ("gallery_groupedbar_h", plotD Gallery.GroupedBar.pltH),
  ("gallery_nightingale_polar", plotD Gallery.Nightingale.plt),
  ("gallery_nightingale_roses", Gallery.Nightingale.roses),
  ("gallery_nightingale", Gallery.Nightingale.d),
  ("gallery_hist", plotD Gallery.Histogram.hist),
  ("gallery_hist_text", plotD Gallery.Histogram.histText),
  ("gallery_hist_bars", plotD Gallery.Histogram.histBars),
  ("gallery_hist_manual", plotD Gallery.Histogram.histManual),
  ("gallery_hist2", plotD Gallery.Histogram.hist2),
  ("gallery_boxplot", plotD Gallery.BoxPlot.plt),
  ("gallery_boxplot_mark", plotD Gallery.BoxPlot.pltMark),
  ("gallery_boxplot_h", plotD Gallery.BoxPlot.pltH),
  ("gallery_penguin", Gallery.Penguins.penguin),
  ("gallery_penguins_1", plotD Gallery.Penguins.plt1),
  ("gallery_penguins_2", plotD Gallery.Penguins.plt2),
  ("gallery_penguins_3", plotD Gallery.Penguins.plt3),
  ("gallery_penguins_4", plotD Gallery.Penguins.plt4),
  ("gallery_minard_march", Gallery.Minard.march),
  ("gallery_minard_temp", plotD Gallery.Minard.pltTemp),
  ("gallery_minard", Gallery.Minard.full),
  ("gallery_moritz_petal", scale 50 * Gallery.Moritz.petal),
  ("gallery_moritz_flower", scale 50 * Gallery.Moritz.flower),
  ("gallery_moritz_stem", scale 30 * Gallery.Moritz.stem),
  ("gallery_moritz_plant", scale 30 * Gallery.Moritz.plant),
  ("gallery_moritz_scatter", Gallery.Moritz.plotD Gallery.Moritz.scatterPlt),
  ("gallery_moritz_flowers", Gallery.Moritz.plotD Gallery.Moritz.flowerPlt),
  ("gallery_moritz_plants", Gallery.Moritz.plotD Gallery.Moritz.plt),
  ("gallery_pca_line", Gallery.Pca.pltLine),
  ("gallery_pca_hist", Gallery.Pca.plotD Gallery.Pca.hist),
  ("gallery_pca", Gallery.Pca.viz),
  -- tutorial 2, from its page (`Docs/Tutorials/CustomMarks.lean`)
  ("tutorial2_arrow", Docs.Tutorials.CustomMarks.arrow),
  ("tutorial2_faces", Docs.Tutorials.CustomMarks.faces),
  ("tutorial2_combined", Docs.Tutorials.CustomMarks.combined),
  ("tutorial2_trees", Docs.Tutorials.CustomMarks.tree 2 → Docs.Tutorials.CustomMarks.tree 4),
  ("tutorial2_forest", ((({ n := 50 } : Docs.Tutorials.CustomMarks.Forest) : Mark) : 𝕋 Mark)),
  -- tutorial 3, from its page (`Docs/Tutorials/DataVisualization.lean`)
  ("tutorial3_random", Docs.Tutorials.DataVisualization.plt),
  -- not `d`: its plots are placed by the width of the bold titles, which Julia measures with
  -- the regular font (DEVIATIONS.md, "Text is measured with Adobe's font metrics")
  ("tutorial3_scatter", Docs.Tutorials.DataVisualization.plt₂),
  ("tutorial3_spec", Docs.Tutorials.DataVisualization.p),
  ("tutorial3_lines", Docs.Tutorials.DataVisualization.lines),
  ("tutorial3_lines_squares", Docs.Tutorials.DataVisualization.linesSquares),
  ("tutorial3_bars", Docs.Tutorials.DataVisualization.bars),
  ("tutorial3_stacked", Docs.Tutorials.DataVisualization.stackedBars),
  ("tutorial3_disasters", Docs.Tutorials.DataVisualization.disastersPlot),
  ("tutorial4_scatter", Docs.Tutorials.Expressiveness.scatter),
  ("tutorial4_lines", Docs.Tutorials.Expressiveness.lines),
  ("tutorial4_faces", Docs.Tutorials.Expressiveness.faces),
  ("tutorial4_arrows", Docs.Tutorials.Expressiveness.arrows),
  ("tutorial4_areas", Docs.Tutorials.Expressiveness.areas),
  ("tutorial4_total_bars", Docs.Tutorials.Expressiveness.totalBars),
  ("tutorial4_stacked", Docs.Tutorials.Expressiveness.stackedBars),
  ("tutorial4_stacked_text", Docs.Tutorials.Expressiveness.stackedText),
  ("tutorial4_stacked_widths", Docs.Tutorials.Expressiveness.stackedWidths),
  ("tutorial5_face_legend", Docs.Tutorials.Customization.faceLegend),
  ("tutorial5_custom_legend", Docs.Tutorials.Customization.customLegend),
  ("tutorial5_frames_axes", Docs.Tutorials.Customization.framesAxes),
  ("tutorial5_titled", Docs.Tutorials.Customization.titled),
  ("tutorial7_facet", Docs.Tutorials.Composite.facet),
  ("tutorial7_colored_facet", Docs.Tutorials.Composite.coloredFacet),
  ("tutorial7_spec_facet", Docs.Tutorials.Composite.specFacet),
  ("tutorial7_pies", Docs.Tutorials.Composite.pies),
  ("tutorial7_nested", Docs.Tutorials.Composite.nested),
  ("tutorial7_accept", Docs.Tutorials.DataVisualization.plotD Docs.Tutorials.Composite.pltAccept),
  ("tutorial7_hists", Docs.Tutorials.Composite.plt),
  ("tutorial7_integrated", Docs.Tutorials.Composite.d)
]

end Golden
