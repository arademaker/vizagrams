import VersoManual
import Docs.Viz
import Docs.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Sankey Diagram" =>
%%%
tag := "gallery-sankey"
htmlSplit := .never
%%%

A Sankey diagram shows flows between groups: each group is a bar, and each flow is a band
from one bar to another, as wide as the amount that flows. Here the flows are the paths of
students through three degrees: the country of their undergraduate degree, of their graduate
degree and of their postdoc.

```lean -show
namespace Docs.Gallery.Sankey
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open Docs.Tutorials.DataVisualization (plotD)
```

# A Smooth Wire

The bands are drawn with a new mark, `SmoothWire`: a band that starts at the point `ptstart`
with height `hstart` and ends at the point `ptend` with height `hend`. Its two long sides are
cubic Bézier curves whose control points lie halfway between the ends, so the band leaves and
reaches the bars horizontally. It is a closed shape made of Bézier curves (Julia's
`CBezierPolygon`): `bpts` are the corners and `cpts` the two control points of each side.

```lean
structure SmoothWire where
  ptstart : Vec2 := ![0, 0.5]
  ptend : Vec2 := ![1, 1.5]
  hstart : Float := 1
  hend : Float := 1
deriving TypeName

instance : MarkZeta SmoothWire := .mk fun w =>
  let stop := w.ptstart + ![0, w.hstart / 2]
  let sbot := w.ptstart + ![0, -w.hstart / 2]
  let etop := w.ptend + ![0, w.hend / 2]
  let ebot := w.ptend + ![0, -w.hend / 2]
  let midx := (w.ptend.x + w.ptstart.x) / 2
  ((Prim.mk (.cbezier_polygon #[sbot, stop, etop, ebot]
    #[sbot, stop, ![midx, stop.y], ![midx, etop.y], etop, ebot,
      ![midx, ebot.y], ![midx, sbot.y]]) {} : Mark) : 𝕋 Mark)

instance : Coe SmoothWire Mark := ⟨Mark.mk⟩
```

The bands of the diagram are grey, transparent and without a border. We draw a wire alone
with this style: Vizagrams.jl draws a shape of Bézier curves without a style as an outline,
while Lean fills it in black (see `DEVIATIONS.md`, "Default style of Slice and
CBezierPolygon").

```lean
/-- The style of the bands. -/
def wireStyle : Style :=
  { stroke_width := some (.px 0), fill_color := some grey
    fill_opacity := some 0.2 }

def wire : 𝕋 Mark := wireStyle * ((({} : SmoothWire) : Mark) : 𝕋 Mark)
```

```viz
fig wire
```

# The Data

Vizagrams.jl draws 1000 random students with Distributions.jl, after `Random.seed!(4)`: each
student has the country of their undergraduate degree (`under`), of their graduate degree
(`grad`) and of their postdoc (`pos`), where `NOTHING` means that the student stopped. Lean
has no Distributions.jl, so the file `data/sankey_students.csv`, written by that Julia code,
holds the students; we read it with `include_str`.

```lean
def students : DataTable :=
  (DataTable.ofCSV (include_str "data/sankey_students.csv")).toOption.getD {}

/-- The texts of column `c`. -/
def strs (d : DataTable) (c : String) : Array String :=
  (Array.range d.nrows).map fun i =>
    ((d.get? i c).bind DataTable.Value.toString?).getD ""

/-- The pairs of the texts of columns `a` and `b`. -/
def pairs (a b : String) : Array (String × String) :=
  (strs students a).zip (strs students b)
```

```lean -show
#guard students.nrows == 1000
```

Julia's DataFrames.jl groups the rows by some columns and sums a column in each group
(`combine(groupby(df, cols), :count => sum)`), keeping the groups in the order of their first
row. We do the same with plain arrays: `sumBy` sums the weights of equal keys, in the order in
which the keys first appear, and `groupsOf` splits an array into the groups of equal keys, in
the same order.

```lean
/-- The sum of the weights of each key, in order of first appearance. -/
def sumBy {α : Type} [BEq α] (xs : Array (α × Nat)) : Array (α × Nat) :=
  xs.foldl (init := #[]) fun acc (k, n) =>
    match acc.findIdx? (·.1 == k) with
    | some i => acc.modify i fun (k, m) => (k, m + n)
    | none => acc.push (k, n)

/-- The number of times of each key, in order of first appearance. -/
def countBy {α : Type} [BEq α] (keys : Array α) : Array (α × Nat) :=
  sumBy (keys.map (·, 1))

/-- The groups of the elements with the same key, in order of first
appearance (`groupby` of DataFrames.jl). -/
def groupsOf {α : Type} (xs : Array α) (key : α → String) : Array (Array α) :=
  let keys := xs.foldl (init := #[]) fun acc x =>
    if acc.contains (key x) then acc else acc.push (key x)
  keys.map fun k => xs.filter (key · == k)

/-- A stable sort, the largest `f` first (`sort(df, col; rev = true)`). -/
def sortDesc {α : Type} (xs : Array α) (f : α → Float) : Array α :=
  (xs.toList.mergeSort fun a b => f a ≥ f b).toArray
```

## The Vertices

The vertices of the graph are the students that follow each path between two consecutive
degrees: one vertex for each pair of countries of the undergraduate and the graduate degree,
and one for each pair of countries of the graduate degree and the postdoc. The vertices are
`under`, `grad` and `pos` vertices, by the degree whose country is the `country` of the vertex;
the students that stopped are left out of the last two.

```lean
structure Vertex where
  vertex : String
  country : String
  degree : String
  w : Nat

def vert : Array Vertex :=
  let ug := (countBy (pairs "under" "grad")).map fun ((u, g), n) =>
    { vertex := s!"under_{u}_{g}", country := u, degree := "under", w := n }
  let gp := (countBy (pairs "grad" "pos")).filter (·.1.1 != "NOTHING")
  let grad := gp.map fun ((g, p), n) =>
    { vertex := s!"grad_{g}_{p}", country := g, degree := "grad", w := n }
  let pos := (gp.filter (·.1.2 != "NOTHING")).map fun ((g, p), n) =>
    { vertex := s!"pos_{g}_{p}", country := p, degree := "pos", w := n }
  sortDesc (ug ++ grad ++ pos) (·.w.toFloat)
```

The bars of the diagram are the countries of each degree, with the number of students `w`;
`v` names the bar, as `degree_country`.

```lean
def dvRows : Array ((String × String) × Nat) :=
  sumBy (vert.map fun v => ((v.country, v.degree), v.w))

def dv : DataTable := .ofColumns! #[
  ("country", .of (dvRows.map (·.1.1))),
  ("degree", .of (dvRows.map (·.1.2))),
  ("w", .of (dvRows.map (·.2.toFloat))),
  ("v", .of (dvRows.map fun ((c, d), _) => s!"{d}_{c}"))]
```

```lean -show
-- The bars of the Julia notebook, in its order.
#guard dvRows.size == 15
#guard dvRows[0]! == (("CHINA", "under"), 468)
#guard dvRows[1]! == (("USA", "under"), 283)
#guard dvRows[14]! == (("OTHER", "pos"), 53)
```

# The Stacked Bars

The bars are a stacked bar plot: for each degree (`x`), the bars of its countries (`color`)
are stacked 10 apart (`↑[10]`, Julia's `↑(T(0, 10), …)`), ordered by country. The channels
`country` and `degree` keep the country and the degree of each row in the scaled data, with
the identity scale. In Lean, `∑` combines the pieces in the opposite order to Vizagrams.jl's,
so the countries are sorted the other way (ascending instead of `descend = true`), which
stacks them in the same order: Australia at the bottom.

Julia also gives the encodings of `x` and `y` the options `guide = (tickvalues = …)` and
`guide = (lim = (0, 1500),)`, which Vizagrams.jl does not read; they are left out.

```lean
/-- The number of column `c` in a row. -/
def num (row : DataTable) (c : String) : Float :=
  ((row.get? 0 c).bind number?).getD 0

def plt : Except String Plot :=
  plot #[("x", { source := "degree", datatype := some .nominal }),
      ("y", { source := "w", datatype := some .quantitative }),
      ("color", { source := "country", datatype := some .nominal }),
      ("country", { source := "country", datatype := some .nominal
                    scale := some .identity }),
      ("degree", { source := "degree", datatype := some .nominal
                   scale := some .identity })]
    dv
    (graphic :=
      ∑ (i := "x") (op := (· + ·))
        (∑ (i := "color") (op := fun a b => a ↑[10] b)
          (orderby := "country")
          (∑ fun row =>
            ({ fill_color := row.getColor? 0 "color" } : Style) *
              ((({ h := num row "y", c := ![num row "x", 0], w := 35 } :
                Bar) : Mark) : 𝕋 Mark))))
    (config := { title := "MyPlot", figsize := (400, 170) })
```

```viz
fig (plotD plt) (height := 500)
```

# The Positions of the Bars

The bands go from bar to bar, so we need where each bar was drawn. These are the bars of the
graphic of the plot on its scaled data (`plt.graphic(scaledata(plt))`), without the axes.

```lean
/-- The scaled data of the plot. -/
def scaled : DataTable := (plt >>= Plot.scaledData).toOption.getD {}

/-- The bars of the plot. -/
def bars : 𝕋 Mark :=
  match plt with
  | .ok p => p.graphicTree
  | .error _ => NilD
```

Vizagrams.jl gives each bar the style `:id => degree_country`, and reads the bars back from
the primitives of the drawing (`Vizagrams.flatten`), with their ids. The style of Lean has no
`id`, so we match each row of the scaled data with its primitive instead: the rectangle drawn
at the row's `x` (the stacking moves the bars only up) with the row's color. Within a degree
each country has its own color, so each row matches one rectangle. The name `v` of the bar
comes from the channels `degree` and `country` of the row, as Julia's id.

```lean
structure BarPos where
  v : String
  xbar : Float
  ybar : Float
  hbar : Float
  wbar : Float
deriving Inhabited

/-- The rectangles of the drawing: center, height, width and fill. -/
def rects : Array (Vec2 × Float × Float × Option Color) :=
  (flat bars).filterMap fun p =>
    match p.geom with
    | .rect h w c _ => some (c, h, w, p.style.fill_color)
    | _ => none

def barpos : Array BarPos := (Array.range scaled.nrows).filterMap fun i => do
  let row := scaled.gather #[i]
  let x := num row "x"
  let color := row.getColor? 0 "color"
  let r ← rects.find? fun r => (r.1.x - x).abs < 1e-9 && r.2.2.2 == color
  let (c, h, w, _) := r
  let v := s!"{(strs row "degree")[0]!}_{(strs row "country")[0]!}"
  return { v, xbar := c.x, ybar := c.y, hbar := h, wbar := w }

/-- The bar named `v`. -/
def bar? (v : String) : Option BarPos := barpos.find? (·.v == v)
```

```lean -show
-- Every bar is found, where Julia drew it.
#guard barpos.size == 15
#guard (bar? "under_CHINA").any fun b => (b.ybar - 120.16).abs < 0.01
#guard (bar? "pos_USA").any fun b => (b.hbar - 118.32).abs < 0.01
```

# The Bands

The bands are the edges of the graph: the students that go from a bar (`src`) to a bar
(`tgt`), from the undergraduate to the graduate degree and from the graduate degree to the
postdoc. The edges of the students that stopped have no target bar, and are left out
(Julia's `dropmissing`). The height `h` of a band is the share of its students in the height
of its source bar.

```lean
structure Edge where
  src : String
  tgt : String
  weight : Float
  s : BarPos
  t : BarPos
  /-- The students of the source bar. -/
  w : Float
  h : Float
  ySrc : Float
  yTgt : Float

/-- The number of students of bar `v`. -/
def dvW (v : String) : Float :=
  let i := ((strs dv "v").findIdx? (· == v)).getD 0
  ((dv.get? i "w").bind number?).getD 0

def edges : Array Edge :=
  let raw := #[("under", "grad"), ("grad", "pos")].flatMap fun (a, b) =>
    (countBy (pairs a b)).map fun ((x, y), n) =>
      (s!"{a}_{x}", s!"{b}_{y}", n.toFloat)
  raw.filterMap fun (src, tgt, weight) => do
    let s ← bar? src
    let t ← bar? tgt
    let w := dvW src
    return { src, tgt, weight, s, t, w, h := s.hbar * weight / w
             ySrc := s.ybar, yTgt := t.ybar }
```

The bands that leave a bar are stacked on it from the top down, in the order of the edges:
each band starts below the ones before it. `offsets` gives, for each band of a group, the
total height of the bands before it (Julia's `cumsum` of `h`, shifted by one).

```lean
/-- The total height of the bands before each band. -/
def offsets (g : Array Edge) : Array Float :=
  (g.foldl (init := (#[], 0)) fun (acc, s) e => (acc.push s, s + e.h)).1

/-- The bands of each source bar, stacked on it. -/
def stackSrc : Array Edge := (groupsOf edges (·.src)).flatMap fun g =>
  let g := sortDesc g (·.s.hbar)
  (g.zip (offsets g)).map fun (e, o) =>
    { e with ySrc := e.ySrc + e.s.hbar / 2 - e.h / 2 - o }
```

The bands that reach a bar are stacked on it in the same way. Julia sorts the bands by the
height of their source bar first, the tallest first, so that they reach their target in that
order.

```lean
/-- The bands of each target bar, stacked on it. -/
def gp : Array Edge :=
  (groupsOf (sortDesc stackSrc (·.s.hbar)) (·.tgt)).flatMap fun g =>
    (g.zip (offsets g)).map fun (e, o) =>
      { e with yTgt := e.yTgt + e.t.hbar / 2 - e.h / 2 - o }
```

```lean -show
-- The first band of Julia's table: from Chinese undergraduates to American
-- graduates.
#guard gp.size == 50
#guard (gp.find? fun e => e.src == "under_CHINA" && e.tgt == "grad_USA").any
  fun e => (e.h - 37.4).abs < 0.01 && (e.ySrc - 181.02).abs < 0.01 &&
    (e.yTgt - 338.86).abs < 0.01
```

# The Sankey Diagram

The table of the bands, as Julia's `gp`:

```lean
def gpTable : DataTable := .ofColumns! #[
  ("x_src", .of (gp.map (·.s.xbar))), ("y_src", .of (gp.map (·.ySrc))),
  ("x_tgt", .of (gp.map (·.t.xbar))), ("y_tgt", .of (gp.map (·.yTgt))),
  ("wbar", .of (gp.map (·.s.wbar))), ("h", .of (gp.map (·.h)))]
```

Each row of it is a wire from the right side of its source bar to the left side of its target
bar. The final diagram puts the bars over the wires.

```lean
def sankey : GraphicExpression DataTable := ∑ (op := (· + ·)) fun row =>
  wireStyle * ((({
    ptstart := ![num row "x_src" + num row "wbar" / 2, num row "y_src"]
    ptend := ![num row "x_tgt" - num row "wbar" / 2, num row "y_tgt"]
    hstart := num row "h", hend := num row "h" } : SmoothWire) : Mark) :
      𝕋 Mark)

def d : 𝕋 Mark := sankey gpTable + bars
```

```viz
fig d (height := 500)
```

```lean -show
end Docs.Gallery.Sankey
```
