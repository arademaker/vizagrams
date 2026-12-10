# Vizagrams

[![Lean Action CI](https://github.com/arademaker/vizagrams/actions/workflows/lean_action_ci.yml/badge.svg)](https://github.com/arademaker/vizagrams/actions/workflows/lean_action_ci.yml)
[![Lean Version](https://img.shields.io/badge/Lean-4.37.0--rc2-blue)](https://lean-lang.org/)

Vizagrams is a visualization framework that integrates **diagramming**
and **data visualization**, with the goal of providing high
expressiveness with intuitive usability.

The framework implements a diagramming DSL together with a
visualization grammar, thus allowing users to create diagrams by
combining and transforming plots, as well as to create new
visualization specifications using diagram construction operations.

For the original Julia implementation, visit:

https://github.com/davibarreira/Vizagrams.jl

This Lean implementation is still under development. It follows the design described in
Davi Barreira's thesis *Data Visualization from a Category Theory Perspective*: graphical
marks are pairs `(A, θ_A)` with `θ_A : A → 𝕋 (Array Prim)`, diagrams are trees in the free
monad `𝕋`, and rendering is delegated to [Illuminate](https://github.com/leanprover/illuminate),
the library's only dependency.

## Project Structure

The Vizagrams library is organized into the following core modules:

### Core Modules

- **[LinearAlgebra](Vizagrams/LinearAlgebra.lean)** - Mathematical foundation for 2D geometric operations. Provides 2D vectors (`Vec2`, written `![x, y]`), 2×2 matrices (`Mat2`, written `!![a, b; c, d]`), affine transformations (`Mat2Vec2`), and geometric operations following Felix Klein's Erlanger Program.

- **[Geom](Vizagrams/Geom.lean)** - Geometric primitives with two representations:
  - `Geom`: Semantic representation (intuitive for users, e.g., circle defined by center and radius)
  - `CovGeom`: Covariant representation (points-based, ideal for applying transformations)

- **[Style](Vizagrams/Style.lean)** - Styling primitives for geometric objects. Defines `Color` (RGB with alpha) and `Style` (stroke/fill colors, stroke width in pixels or diagram units, gradient fill, the opacities `opacity`, `fill_opacity`, `stroke_opacity`, and the text attributes `text_anchor`, `font_weight`), with composable styling via the `++` operator.

- **[Prim](Vizagrams/Prim.lean)** - Graphical primitives that combine geometry with style, forming the basic building blocks of diagrams.

- **[FreeMonad](Vizagrams/FreeMonad.lean)** - Free monad `𝕋` over the expression functor `F` (composition and graphical transformation `ℍ = G × S`), with `μ`, catamorphisms, and the evaluation `alg_θ : 𝕋 (Array Prim) → Array Prim`.

- **[Mark](Vizagrams/Mark.lean)** - Graphical marks: `MarkInterface` (`θ : A → 𝕋 (Array Prim)`), marks built from other marks with `MarkZeta` (`ζ : A → 𝕋 Mark`), mark trees `𝕋 Mark` with `+` (composition) and `*` (transformation), and their evaluation `flat`.

- **[Text](Vizagrams/Text.lean)** - Text measurement: the ink box of a text from Adobe's font metrics of Helvetica, Times and Courier ([FontMetrics](Vizagrams/FontMetrics.lean), generated from `assets/fonts/adobe-core14-afm/`).
- **[TextMark](Vizagrams/Marks/TextMark.lean)** - The `TextMark` mark (a text placed by one of nine anchors, rotated around its position) and `Title`.
- **[Arrow](Vizagrams/Marks/Arrow.lean)** - The `Arrow` mark: a polyline with a head mark at its last point, turned along the last segment.
- **[Envelope](Vizagrams/Envelope.lean)** - Envelope functions and bounding box operations for layout. Provides precise positioning, alignment, and spatial composition using directional operators (`→`, `←`, `↑`, `↓`).
- **[Align](Vizagrams/Align.lean)** - Alignment by envelopes: `aleft`, `aright`, `atop`, `abottom`, `acenter`, `amiddle` and `align_transform` give the translation that lines a diagram up with another; `centralize_graphic` centers a diagram on the origin.
- **[Showoff](Vizagrams/Showoff.lean)** - Tick labels as Showoff.jl writes them: all the labels of an axis with the same number of decimals (`0.00, 0.25, …`), or in scientific notation (`5.0×10⁴`) for very large or small ranges.
- **[Frame](Vizagrams/Marks/Frame.lean)** and **[Grid](Vizagrams/Marks/Grid.lean)** - Guides: the rectangle a plot is drawn in (light grey border, no fill), and parallel dotted grey lines from given positions.

- **[VizBackend](Vizagrams/VizBackend.lean)** - Rendering through [Illuminate](https://github.com/leanprover/illuminate): `#diagram draw t` shows a diagram in the infoview, `to_svg`/`save_svg` produce SVG files.

- **[GraphicExpression](Vizagrams/GraphicExpression.lean)** - Graphic expressions (thesis Def. 4.7.1): split the data (`tableCoalg`: rows or groups of a column), draw each piece, combine the drawings (`opAlg`). Written `∑ (i := "color") (op := (· →[0.5] ·)) expr`, with the combinators `∘` (nesting, after `open GraphicExpression`), `+` and `t * Σ`.

- **[Data](Vizagrams/Data.lean)** - The `Dataset` class through which graphic expressions split (`rows`, `groupBy`), sort (`orderBy`) and read (`column?`) their data.

- **[Encoding](Vizagrams/Encoding.lean)** - Encodings (thesis §4.7.1): a channel, a field and a scale. `inferEncodings` infers the scales as Vizagrams.jl does (level of measurement, domain, codomain, scale type), and `scaleData` gives the scaled dataset, one column per channel.
- **[Axes](Vizagrams/Axes.lean)** - Axes of a scale: `get_tickvalues` (round numbers inside the codomain for a linear scale, the categories for a categorical one, with labels from `showoff`), `inferxaxis`/`inferyaxis` (axis line, ticks with labels, centered title), and the marks `XAxis`/`YAxis` that draw them, as in the thesis.
- **[Legend](Vizagrams/Legend.lean)** - The `Legend` mark: a bold title and the entries of a scale (a mark and a label per category or value) or a color bar.
- **[Graphics](Vizagrams/Graphics.lean)** - The graphics of scaled data: `scatter` (a mark per row, moved, scaled and colored by the channels) and `lineplot` (a line per color); a mark or a tree of marks becomes one of them (`ofTree`), and `▷` overrides styles.
- **[Plot](Vizagrams/Plot.lean)** - The `Spec` and `Plot` marks (thesis §5.4): a typed configuration, the inferred encodings, the guides (frame, grids, `XAxis`, `YAxis`, title, legends from `generatelegends`) and `ζ(plot) = spec + graphic(scaleData(data, encodings))`. `Plot.of data channels graphic config` infers the encodings.

- **[DataTable](DataTable.lean)** - A separate library (`lake build DataTable`) of typed data tables, independent of Vizagrams: columns of `Int`, `Float`, `String` or `Bool` with missing values, `groupBy`, `orderBy`, `unique` and CSV reading. It is the first instance of `Dataset`.

Where the port departs from the thesis or from Vizagrams.jl, and why, is recorded in
[DEVIATIONS.md](DEVIATIONS.md).

## Documentation and Examples

### Tutorials

Learn Vizagrams through hands-on tutorials in [Test/Tutorials](Test/Tutorials/):

- **[Basics.lean](docs/Docs/Tutorials/Basics.lean)** (a page of the documentation site) - Introduction to drawing simple diagrams, applying transformations, composition operations, and basic layout techniques.

- **[CustomMarks.lean](docs/Docs/Tutorials/CustomMarks.lean)** (a page of the documentation site) - Tutorial 2 of Vizagrams.jl: the library's marks (`Arrow`, `Face`) and custom marks, given by their `ζ` (a `MarkZeta` instance), such as a tree and a forest of trees.

- **[DataVisualization.lean](docs/Docs/Tutorials/DataVisualization.lean)** (a page of the documentation site) - Tutorial 3 of Vizagrams.jl: plots of datasets, their encodings, and line and bar charts.

- **[Expressiveness.lean](docs/Docs/Tutorials/Expressiveness.lean)** (a page of the documentation site) - Tutorial 4 of Vizagrams.jl: graphic expressions, from scatter and line plots to stacked bars with labels.

- **[Customization.lean](docs/Docs/Tutorials/Customization.lean)** (a page of the documentation site) - Tutorial 5 of Vizagrams.jl: custom legends, frames, axes and titles.

- **[Polar.lean](Test/Tutorials/Polar.lean)** - Tutorial 6 of Vizagrams.jl: pie charts (with the `Pizza` mark and with `Slice`s) and radar plots in polar coordinates.

- **[Composite.lean](docs/Docs/Tutorials/Composite.lean)** (a page of the documentation site) - Tutorial 7 of Vizagrams.jl: facets, plots inside plots, and plots joined by lines across their axes.

### Gallery

[Test/Gallery](Test/Gallery/) ports the gallery of Vizagrams.jl, one file per page, each with
the Julia code it follows in comments. The data they read, and its sources and licenses, are in
[Test/Gallery/data](Test/Gallery/data/README.md).

- **[FloatingBar.lean](Test/Gallery/FloatingBar.lean)** - Floating bars of temperature ranges, drawn with `Trail`s.
- **[GroupedBar.lean](Test/Gallery/GroupedBar.lean)** - Grouped bar charts, vertical and horizontal, by nesting graphic expressions.
- **[Nightingale.lean](Test/Gallery/Nightingale.lean)** - Florence Nightingale's rose diagrams in polar coordinates.
- **[Histogram.lean](Test/Gallery/Histogram.lean)** - Histograms: the `Hist` mark, bar charts of binned data, and counts on the bars.
- **[BoxPlot.lean](Test/Gallery/BoxPlot.lean)** - Box plots, with a custom mark and the library's `BoxPlot`.
- **[Penguins.lean](Test/Gallery/Penguins.lean)** - The Palmer penguins, with a custom penguin bill mark.
- **[Minard.lean](Test/Gallery/Minard.lean)** - Minard's chart of Napoleon's march on Russia.
- **[Moritz.lean](Test/Gallery/Moritz.lean)** - The OECD Better Life Index as flowers (after Moritz Stefaner), with petal, flower, stem and plant marks.
- **[Pca.lean](Test/Gallery/Pca.lean)** - A scatter plot with its principal component and the histogram of the errors, rotated onto the line.

## Building and Testing

The only dependency is [Illuminate](https://github.com/leanprover/illuminate). The
repository defines three lake libraries, all built by default:

- `Vizagrams` (`Vizagrams/`) — the library itself; it contains no tests.
- `VizagramsTest` (`Test/`) — the test suite. `Test/Validation/` holds one file per
  library module with `#guard` assertions; a failing `#guard` is a compile error.
  `Test/Tutorials/` holds the tutorials and `Test/Gallery/` the gallery, and `Test/Reference/`
  holds `#guard`s generated from Vizagrams.jl for numeric code such as ticks (see
  [Test/Reference/README.md](Test/Reference/README.md)).
- `VizagramsExamples` (`Examples/`) — examples such as the README quick start and the
  chess board.

The documentation site (`docs/`, see [docs/README.md](docs/README.md)) is a package of its
own, which also holds the golden tests: they compare the rendering with Vizagrams.jl (see
[docs/Golden/README.md](docs/Golden/README.md)).

```
lake build                                              # library + tests + examples
cd docs && lake build && lake exe docs --depth 2        # the documentation site
lake exe golden .lake/golden                            # golden tests: Lean SVGs ...
cd .. && python3 scripts/golden.py docs/.lake/golden    # ... compared with Vizagrams.jl
```

The golden tests need `rsvg-convert` (librsvg) and ImageMagick. CI runs all of
this on every pull request, on Linux, where text is drawn with another font;
`scripts/golden-linux.sh` runs the golden tests in a Docker container like CI's.

To get an SVG file instead of the infoview preview, use `save_svg`:

```lean
#eval save_svg "composition.svg" composition default_frame
```

## Installation
To use Vizagrams in your Lean project, add it as a dependency in your lakefile.lean:

```
require vizagrams from git "https://github.com/arademaker/vizagrams"
```

## Usage Guide

### Basic Concepts

Vizagrams uses a compositional approach to building diagrams:

1. **Marks** - The basic graphical elements (circles, rectangles, polygons, etc.)
2. **Transformations** - Geometric (`ℍ`) and style transformations applied with `*`
3. **Composition** - Combining marks with `+`
4. **Layout** - Positioning marks with directional operators (`→`, `←`, `↑`, `↓`)

### Quick Start

#### 1. Creating Basic Shapes

Start by importing the necessary modules and creating simple shapes:

<table>
<tr>
<td width="50%" style="border: none;">

```lean
import Vizagrams

open VizBackend
open Sty
-- Simple circle
def circle := new_circle 1 ![1,1] {fill_color := Color.rgb 1 0 0}

#diagram draw circle default_frame
```
</td>
<td width="50%" style="border: none;">
<img src="assets/readme/imgs/Creating Basic Shapes.png" width="400">
</td>
</tr>
</table> 

#### 2. Applying Transformations

Use the `*` operator to apply geometric and style transformations:

<table>
<tr>
<td width="50%" style="border: none;">

```lean
open LinearAlgebra
open FreeMonad
open GraphicalMark

def square := new_polygon #[![-1,-1], ![-1,1], ![1,1], ![1,-1]]
#diagram draw square default_frame
def rotated := rotate (π/4) * square
#diagram draw rotated default_frame
-- Scaling and styling

def styled := ℍ.mk {fill_color := Color.rgb 1 0 0,
                    stroke_color := Color.rgb 0 0 1,
                    stroke_width := Sty.StyleSize.px 4}
                   (scale 2) 

#diagram draw (styled * (square: 𝕋 Mark)) default_frame
```
</td>
<td width="50%" style="border: none;">
<img src="assets/readme/imgs/Applying Transformations.png" width="400">
</td>
</tr>
</table> 

#### 3. Composing Diagrams

Combine multiple marks using the `+` operator:

<table>
<tr>
<td width="50%" style="border: none;">

```lean
def blueCircle := 
    new_circle 1 ![0,0] {fill_color := Color.rgb 0 0 1}

def redTriangle := 
    new_polygon #[![-0.85,-0.5],![0.85,-0.5],![0,1]]
                               {fill_color := Color.rgb 1 0 0}
def greenSquare := 
    scale 0.5 * 
    new_polygon #[![-1,-1], ![-1,1], ![1,1], ![1,-1]]
                {fill_color := Color.rgb 0 1 0}

-- Combine all three shapes
def composition := 
    (blueCircle: 𝕋 Mark) + 
    (redTriangle : 𝕋 Mark) + 
    (greenSquare : 𝕋 Mark)

#diagram draw composition default_frame
```
</td>
<td width="50%" style="border: none;">
<img src="assets/readme/imgs/Composing Diagrams.png" width="400">
</td>
</tr>
</table> 

#### 4. Layout with Directional Operators

Use envelope-based positioning for precise layout:

<table>
<tr>
<td width="50%" style="border: none;">

```lean
def c₁ : 𝕋 Mark := 
  new_circle 1 ![0,0] {fill_color := Color.rgb 1 0 0}

def c₂ : 𝕋 Mark := 
  new_polygon #[![0,-0.5], ![1,-0.5], ![1,0.5], ![0,0.5]]
                     {fill_color := Color.rgb 0 0 1}

-- Place c₂ to the right of c₁ with gap of 1 unit
def layout := c₁ →[1] c₂

-- Vertical layout: c₁ above c₂
def vLayout := c₁ ↑[0.5] c₂

#diagram draw layout default_frame
```
</td>
<td width="50%" style="border: none;">
<img src="assets/readme/imgs/ayout with Directional Operators.png" width="400">
</td>
</tr>
</table> 

#### 5. Example: Nested Composition

<table>
<tr>
<td width="50%" style="border: none;">

```lean
-- Create a composed mark
def innerDiagram : 𝕋 Mark:= blueCircle →[1] redTriangle

-- Use it as part of a larger diagram
def outerCircle := new_circle 2.5 ![0,0]
  {fill_color := Color.rgb 1 1 1,
   stroke_color := Color.rgb 0 0 0,
   stroke_width := Sty.StyleSize.px 1}

def final := outerCircle + innerDiagram

#diagram draw final default_frame
```
</td>
<td width="50%" style="border: none;">
<img src="assets/readme/imgs/Nested Composition.png" width="400">
</td>
</tr>
</table> 

### Key Operators

- **`+`** - Compose marks (overlay)
- **`*`** - Apply transformation to mark
- **`→[gap]`** - Position right with gap
- **`←[gap]`** - Position left with gap
- **`↑[gap]`** - Position above with gap
- **`↓[gap]`** - Position below with gap

### Common Transformations

```lean
#check rotate (π/4)           -- Rotate 45 degrees
#check scale 2                -- Uniform scaling by factor 2
#check translate ![1, 2]      -- Translate by vector
#check ℍ.mk {} (rotate (π/4))        -- Combined style and geometric transformation
```

## Examples
Examples are in develop, now we just have an example of a chess game
<img src="assets/readme/imgs/ChessGame.png" width="700">
