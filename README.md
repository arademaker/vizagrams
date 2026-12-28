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

## Documentation

The documentation site, https://arademaker.github.io/vizagrams/, has a quick start, the
seven tutorials and the gallery of [Vizagrams.jl](https://davibarreira.github.io/Vizagrams.jl/dev/),
written in Lean. Every figure of the site is drawn by the Lean code shown above it, and is
compared with the drawing of Vizagrams.jl by the golden tests. The pages are Lean files in
[docs/Docs/Tutorials](docs/Docs/Tutorials/) and [docs/Docs/Gallery](docs/Docs/Gallery/),
built with [Verso](https://github.com/leanprover/verso).

A first diagram, a circle and a square beside it:

```lean
import Vizagrams
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra

def d : 𝕋 Mark :=
  (Prim.circle 1 : Mark) + translate ![2, 0] * (Prim.square 1 : Mark)

#diagram VizBackend.draw d           -- in the infoview
#eval VizBackend.save_svg "d.svg" d  -- as an SVG file
```

## Building and Testing

The only dependency is [Illuminate](https://github.com/leanprover/illuminate). The
repository defines three lake libraries, all built by default:

- `Vizagrams` (`Vizagrams/`) — the library itself; it contains no tests.
- `VizagramsTest` (`Test/`) — the test suite. `Test/Validation/` holds one file per
  library module with `#guard` assertions; a failing `#guard` is a compile error.
  `Test/Reference/` holds `#guard`s generated from Vizagrams.jl for numeric code such as
  ticks (see [Test/Reference/README.md](Test/Reference/README.md)).
- `VizagramsExamples` (`Examples/`) — examples such as the chess board.

The documentation site (`docs/`, see [docs/README.md](docs/README.md)) is a package of its
own, which also holds the tutorials, the gallery and the golden tests: they compare the
rendering with Vizagrams.jl (see [docs/Golden/README.md](docs/Golden/README.md)).

```
lake build                                              # library + tests + examples
cd docs && lake build && lake exe docs --depth 2        # the documentation site
lake exe golden .lake/golden                            # golden tests: Lean SVGs ...
cd .. && python3 scripts/golden.py docs/.lake/golden    # ... compared with Vizagrams.jl
```

The golden tests need `rsvg-convert` (librsvg) and ImageMagick. CI runs all of
this on every pull request, on Linux, where text is drawn with another font;
`scripts/golden-linux.sh` runs the golden tests in a Docker container like CI's.

## Installation
To use Vizagrams in your Lean project, add it as a dependency in your lakefile.lean:

```
require vizagrams from git "https://github.com/arademaker/vizagrams"
```

## Examples

`Examples/ChristmasTree.lean` draws a tree by composition. A tier is made of small marks, and a
tree is a tier with a smaller tree on top:

```lean
def tree (leaves : Nat → Style := greens) : Nat → 𝕋 Mark
  | 0 => tier (leaves 0) ↑[-0.2] (scale 0.28 * star)
  | n + 1 => tier (leaves (n + 1)) ↑[-0.62] (scale 0.8 * tree leaves n)
```

A diagram is a value, so the baubles of a finished tree can be replaced by any other mark:
faces, donuts, or whole trees with their own baubles (`applytomark Bauble trees tree`).

<img src="assets/readme/imgs/ChristmasTreePoster.png" width="700">

The same parts make a scene:

<img src="assets/readme/imgs/ChristmasTree.png" width="700">

[Examples/Chess/Example.lean](Examples/Chess/Example.lean) builds a playable 2D chess game in
pure Lean 4 (`Examples/Chess/Engine/`), combining a legal move engine (castling, *en passant*,
promotion, check, and checkmate) with Vizagrams' diagram algebra:

- Each Staunton piece is a first-class mark (`MarkZeta Piece` + `TypeName`), so pieces stay
  typed leaves in `𝕋 Mark` and can be queried or restyled via `getmark` and `applytomark`.
- Optional overlays (last move, check warning, legal targets) evaluate to `NilD` when inactive,
  composing uniformly with `+`, and bridge directly to Illuminate's interactive gadgets
  (`Slider`, `TextInput`, `Checkbox`) and `#animate`:

```lean
-- Play a Ruy Lopez opening and highlight the legal moves of the bishop on b5
#diagram renderInteractiveGame "e2e4 e7e5 g1f3 b8c6 f1b5 a7a6" "b5"

-- Animate Scholar's Mate move by move via Illuminate's #animate
#animate (fps := 3) scholarsMateSteps scholarsMateTimeline.animate
```

<table>
  <tr>
    <td align="center">
      <img src="assets/readme/imgs/ChessGame.png" width="380" alt="Chess board with legal moves highlighted"><br>
      <sub>Ruy Lopez with last-move and legal-target overlays</sub>
    </td>
    <td align="center">
      <img src="assets/readme/imgs/ChessScholarsMate.gif" width="380" alt="Animated Scholar's Mate"><br>
      <sub>Scholar's Mate animated via <code>Illuminate.Animation</code></sub>
    </td>
  </tr>
</table>
