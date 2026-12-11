import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Replicating OECD Better Life Visualization" =>
%%%
tag := "gallery-moritz"
htmlSplit := .never
%%%

In this page, we show how Vizagrams can be used to produce the
[OECD Better Life visualization](https://www.oecdbetterlifeindex.org) by Moritz Stefaner, with
custom marks: petals, flowers, stems and plants.

```lean -show
namespace Docs.Gallery.Moritz
open GraphicalMark GraphicalPrimitive GeometricPrimitive FreeMonad
open LinearAlgebra Envelope Sty
open Marks Plots Encodings
open DataTable (Value)
```

# Creating Petal

We start by creating the `Petal` mark, a closed cubic Bézier curve. Its primitives are given
directly (an instance of `MarkInterface`, Julia's `θ`). We also create a color scheme of twelve
colors picked from ColorSchemes.jl's `:rainbow` (Julia's `rainbow_12`), written as Julia
computes them.

```lean
/-- `rainbow_12`: twelve colors of ColorSchemes.jl's `:rainbow`. -/
def rainbow12 : Array String := #["#E69537", "#6EB38A", "#4F1EA9",
  "#DB2122", "#E67431", "#DCAB3C", "#B4BD4C", "#83BA70", "#5CA7A5",
  "#447CCD", "#4039C4", "#781C86"]

def rainbow12Scheme : Scales.ColorScheme :=
  { name := "rainbow_12"
    colors := rainbow12.map fun c => (Color.of_hex? c).getD (.rgb 0 0 0) }

structure Petal where
  height : Float := 1
  width : Float := 0.5
  color : String := "#4682B4"
deriving TypeName

instance : MarkZeta Petal := .mk fun p =>
  let style : Style := {
    fill_color := Color.of_hex? p.color
    stroke_width := some (.px 0) }
  ((Prim.mk (.cbezier_polygon #[![0, 0], ![0, p.height], ![0, 0]]
    #[![-p.width, p.height * 0.8], ![0, p.height], ![0, p.height],
      ![p.width, p.height * 0.8], ![0, 0], ![0, 0]]) style : Mark) : 𝕋 Mark)

instance : Coe Petal Mark := ⟨Mark.mk⟩

def petal : 𝕋 Mark := (({} : Petal) : Mark)
```

```viz
fig petal
```

# Creating Flower

The next step is to use the petal to create the `Flower`. This is done by passing the
respective heights, widths and colors of each petal. The flower is then produced by rotating
each petal accordingly.

```lean
structure Flower where
  heights : Array Float
  widths : Array Float
  colors : Array String
deriving TypeName

instance : MarkZeta Flower := .mk fun f =>
  let n := f.heights.size
  let petals := (Array.range n).map fun i =>
    rotate (-(2 * π * i.toFloat / n.toFloat)) *
      ((({ height := f.heights[i]!, width := f.widths.getD i 0,
           color := f.colors.getD i "#000000" } : Petal) : Mark) : 𝕋 Mark)
  match petals.toList with
  | [] => NilD
  | p :: ps => ps.foldl (· + ·) p

instance : Coe Flower Mark := ⟨Mark.mk⟩
```

Vizagrams.jl draws a flower of eight petals at random (`rand(8)` after `Random.seed!(4)`, and
colors from `get(colorschemes[:rainbow], rand())`); here the numbers and the colors are the
ones Julia gives.

```lean
/-- Julia's `rand(8)` after `Random.seed!(4)`. -/
def heights : Array Float := #[0.640560125688334, 0.3244420648938249,
  0.4284151183931746, 0.3539981006442484, 0.6240687276682546,
  0.6093405087159935, 0.8148945670877987, 0.8581761761029205]
def widths : Array Float := heights.map (· * 0.35)
/-- The colors that follow in Julia's random sequence. -/
def colors : Array String := #["#B4BD4C", "#E39C39", "#E69237", "#E68033",
  "#559FB0", "#4334BE", "#81BA72", "#9EBE5A"]

def flower : 𝕋 Mark := (({ heights, widths, colors } : Flower) : Mark)
```

```viz
fig flower
```

# Creating Stem

The `Stem` consists of a vertical bar together with a text in a white box, in the middle of
the bar.

```lean
structure Stem where
  height : Float
  text : String
deriving TypeName

instance : MarkZeta Stem := .mk fun s =>
  let stemBar : 𝕋 Mark := translate ![0, s.height] *
    (translate ![0, -s.height] *
      ((({ h := s.height, w := 0.05 } : Bar) : Mark) : 𝕋 Mark))
  let t : 𝕋 Mark :=
    (({ text := s.text, angle := π / 2, fontsize := 7 } : TextMark) : Mark)
  let textbox :=
    scale 1.2 * rectboundingbox t { fill_color := some (.rgb 1 1 1) } + t
  let textbox := scale 0.05 * textbox
  let textbox := amiddle stemBar textbox * textbox
  stemBar + textbox

instance : Coe Stem Mark := ⟨Mark.mk⟩

def stem : 𝕋 Mark := (({ height := 5, text := "Text" } : Stem) : Mark)
```

```viz
fig stem
```

# Creating Plant

With the flower and the stem, we can create the `Plant` mark as shown in the OECD Better Life
Index visualization.

```lean
structure Plant where
  flower_heights : Array Float
  flower_widths : Array Float
  flower_colors : Array String
  stem_height : Float
  stem_text : String
deriving TypeName

instance : MarkZeta Plant := .mk fun p =>
  let flower : 𝕋 Mark :=
    (({ heights := p.flower_heights, widths := p.flower_widths
        colors := p.flower_colors } : Flower) : Mark)
  let stem : 𝕋 Mark :=
    (({ height := p.stem_height, text := p.stem_text } : Stem) : Mark)
  stem + translate ![0, p.stem_height] * flower

instance : Coe Plant Mark := ⟨Mark.mk⟩

def plant : 𝕋 Mark :=
  (({ flower_heights := heights, flower_widths := widths
      flower_colors := colors, stem_height := 5, stem_text := "Text" } :
    Plant) : Mark)
```

```viz
fig plant
```

# Making the Plot

We use the [OECD Better Life Index](https://stats.oecd.org/Index.aspx?DataSetCode=BLI), the one
used by Moritz: the file `docs/src/assets/oecd.csv` of Vizagrams.jl, copied to `data/oecd.csv`.

The original dataset is not in the proper format for the visualization. We need to do some
transformations in order to get something more similar to the data used by Moritz. Thus, we do
some data normalization in order to compute the indexes for each topic. We do not claim that
the index values we compute are the actual correct indexes. But this does not matter to us, as
our goal is just to replicate the visualization, not the dataset.

Vizagrams.jl transforms the table with DataFrames.jl (`groupby`, `combine`, `leftjoin`). Here
the same steps are written with arrays, keeping the order of the rows of DataFrames.jl (the
groups in the order in which they first appear): each value is normalized to `[0, 1]` by
indicator, averaged by country and topic (`Value`), and summed by country (`Value_sum`).

```lean
def raw : DataTable :=
  (DataTable.ofCSV (include_str "data/oecd.csv")).toOption.getD {}

/-- The strings of column `c`. -/
def strs (d : DataTable) (c : String) : Array String :=
  (Array.range d.nrows).map fun i =>
    ((d.get? i c).bind (·.toString?)).getD ""

/-- The numbers of column `c`. -/
def nums (d : DataTable) (c : String) : Array Float :=
  (Array.range d.nrows).map fun i => ((d.get? i c).bind number?).getD 0

/-- The distinct values of `xs`, in the order in which they first appear. -/
def firsts {α : Type} [BEq α] (xs : Array α) : Array α :=
  xs.foldl (fun acc x => if acc.contains x then acc else acc.push x) #[]

/-- The index (the topic) of an indicator: `split(x, "_")[1]`. -/
def bliIndex (indicator : String) : String :=
  (indicator.splitOn "_").headD ""

/-- The country names of the visualization. -/
def rename (c : String) : String :=
  if c == "Korea" then "South Korea" else if c == "Türkiye" then "Turkey"
  else if c == "Slovak Republic" then "Slovakia" else c

/-- For each country and topic, the mean of the normalized values of the
topic's indicators. -/
def means : Array (String × String × Float) := Id.run do
  let countries := strs raw "Country"
  let indicators := strs raw "Indicator"
  let topics := (strs raw "INDICATOR").map bliIndex
  let values := nums raw "Value"
  -- the minimum and maximum of each indicator
  let mut range : Std.HashMap String (Float × Float) := {}
  for i in [0:raw.nrows] do
    let v := values[i]!
    range := range.insert indicators[i]! <| match range[indicators[i]!]? with
      | some (lo, hi) => (min lo v, max hi v)
      | none => (v, v)
  -- the sum and count of the normalized values by country and topic
  let mut index : Std.HashMap (String × String) Nat := {}
  let mut groups : Array (String × String × Float × Nat) := #[]
  for i in [0:raw.nrows] do
    let (lo, hi) := range[indicators[i]!]!
    let x := (values[i]! - lo) / (hi - lo)
    let key := (countries[i]!, topics[i]!)
    match index[key]? with
    | some k =>
      let (c, t, s, n) := groups[k]!
      groups := groups.set! k (c, t, s + x, n + 1)
    | none =>
      index := index.insert key groups.size
      groups := groups.push (key.1, key.2, x, 1)
  return groups.map fun (c, t, s, n) => (c, t, s / n.toFloat)

/-- The sum of the means of country `c`. -/
def sumOf (c : String) : Float :=
  means.foldl (fun a r => if r.1 == c then a + r.2.2 else a) 0

/-- The rows of the table, without the OECD total. -/
def dfRows : Array (String × String × Float × Float) :=
  (means.filter (·.1 != "OECD - Total")).map fun r =>
    (rename r.1, r.2.1, r.2.2, sumOf r.1)

def df : DataTable := .ofColumns! #[
  ("Country", .of (dfRows.map (·.1))),
  ("Topic", .of (dfRows.map (·.2.1))),
  ("Value", .of (dfRows.map (·.2.2.1))),
  ("Value_sum", .of (dfRows.map (·.2.2.2)))]

/-- The topics, in the order in which they appear (`unique(df.Topic)`). -/
def topics : Array Value := (firsts (strs df "Topic")).map .string

/-- The plot, or the empty diagram if it fails. -/
def plotD (p : Except String Plot) : 𝕋 Mark :=
  match p with
  | .ok p => ((p : Mark) : 𝕋 Mark)
  | .error _ => NilD

/-- The number of column `c` in the first row. -/
def num (rows : DataTable) (c : String) : Float :=
  ((rows.get? 0 c).bind number?).getD 0
```

```lean -show
-- The table agrees with the DataFrames.jl code (446 rows; the first and
-- last rows).
#guard df.nrows == 446
#guard (num df "Value" - 0.42156648588331513).abs < 1e-12
#guard (num df "Value_sum" - 6.547855775257226).abs < 1e-12
#guard (strs df "Country").back! == "Costa Rica"
#guard ((nums df "Value").back! - 0.6312056737588652).abs < 1e-12
#guard firsts (strs df "Topic") ==
  #["JE", "CG", "HO", "PS", "IW", "SC", "ES", "EQ", "HS", "SW", "WL"]
```

## Scatter Plot

We start with a simple scatter plot.

```lean
def color : PartialEncoding :=
  { field := "Topic", datatype := some .nominal
    domain := some (.values topics)
    codomain := some (.scheme rainbow12Scheme) }

def scatterPlt : Except String Plot :=
  Plot.of df #[
      ("x", { field := "Country", datatype := some .nominal }),
      ("y", { field := "Value", datatype := some .quantitative }),
      ("color", color)]
    (∑ fun row =>
      translate ![num row "x", num row "y"] *
        (({ fill_color := row.getColor? 0 "color", opacity := some 0.8 } :
          Style) * ((Prim.circle 3 : Mark) : 𝕋 Mark)))
    { title := "Scatter Plot"
      figsize := (1000, 200)
      xaxis := { title := some "Countries", ticktextangle := π / 2 }
      yaxis := { title := some "Value in Topics" } }
```

```viz
fig (plotD scatterPlt) (width := some 800)
```

## Flower Plot

Next, we use the flower mark as a nested plot that aggregates the values of the same country.

```lean
def flowerPlt : Except String Plot :=
  Plot.of df #[
      ("x", { field := "Country", datatype := some .nominal }),
      ("y", { field := "Value_sum", datatype := some .quantitative }),
      ("color", color),
      ("h", { field := "Value", datatype := some .quantitative
              scale := some .identity })]
    (∑ (i := "x") (orderby := "x") fun rows =>
      let h := nums rows "h"
      translate ![num rows "x", num rows "y"] * (scale 20 *
        ((({ heights := h, widths := h.map (0.30 * ·)
             colors := strs rows "color" } : Flower) : Mark) : 𝕋 Mark)))
    { title := "MyPlot"
      figsize := (1000, 200)
      xaxis := { title := some "Countries", ticktextangle := π / 2 }
      yaxis := { title := some "Value in Topics" } }
```

```viz
fig (plotD flowerPlt) (width := some 800)
```

## Plant Plot

We finish with the OECD Better Life Index plot using our plant mark. Julia's `ticktexts = ""`
is the same empty text for every tick.

```lean
/-- The plant of the rows of a country. -/
def plantOf (rows : DataTable) : 𝕋 Mark :=
  let h := nums rows "h"
  let p : Plant := {
    flower_heights := h
    flower_widths := h.map (0.30 * ·)
    flower_colors := strs rows "color"
    stem_height := num rows "y" / 20
    stem_text := (strs rows "text")[0]! }
  translate ![num rows "x", 0] * (scale 20 * ((p : Mark) : 𝕋 Mark))

def plt : Except String Plot :=
  Plot.of df #[
      ("x", { field := "Country", datatype := some .nominal }),
      ("y", { field := "Value_sum", datatype := some .quantitative
              domain := some (.interval 0 8) }),
      ("color", color),
      ("h", { field := "Value", datatype := some .quantitative
              scale := some .identity }),
      ("text", { field := "Country", datatype := some .nominal
                 scale := some .identity })]
    (∑ (i := "x") plantOf)
    { figsize := (1000, 200)
      frame := some NilD
      grid := some NilD
      xaxis := {
        ticktexts := some ((firsts (strs df "Country")).map fun _ => "")
        tickmark := some NilD }
      yaxis := { axisarrow := some NilD, title := some "" } }
```

```viz
fig (plotD plt) (width := some 800)
```

```lean -show
end Docs.Gallery.Moritz
```
