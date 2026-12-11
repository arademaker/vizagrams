import VersoManual
import Docs.Viz
import Docs.Bib
import Docs.Tutorials.Basics
import Docs.Tutorials.CustomMarks
import Docs.Tutorials.DataVisualization
import Docs.Tutorials.Expressiveness
import Docs.Tutorials.Customization
import Docs.Tutorials.Polar
import Docs.Tutorials.Composite
import Docs.Gallery.FloatingBar
import Docs.Gallery.GroupedBar
import Docs.Gallery.Histogram
import Docs.Gallery.BoxPlot
import Docs.Gallery.Penguins
import Docs.Gallery.Nightingale
import Docs.Gallery.Minard
import Docs.Gallery.Moritz
import Docs.Gallery.Pca

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Vizagrams" =>
%%%
tag := "home"
%%%

Vizagrams is a visualization framework that integrates *diagramming* and *data
visualization*, with the goal of providing high expressiveness with intuitive usability.

This is a port to Lean of [Vizagrams.jl](https://github.com/davibarreira/Vizagrams.jl)
{citep Docs.Bib.barreira2025joss}[], based on the framework of {citet Docs.Bib.barreira2025}[],
whose categorical foundations of the diagrams (graphical primitives, marks and the free monad
over marks) are in {citet Docs.Bib.barreira2026cicm}[]. The tutorials and the gallery follow the
[documentation of Vizagrams.jl](https://davibarreira.github.io/Vizagrams.jl/dev/).
Every figure of this site is drawn by the Lean code shown above it, which is checked when the
site is built.

The framework implements a diagramming DSL together with a visualization grammar, thus allowing
users to create diagrams by combining and transforming plots, as well as to create new
visualization specifications using diagram construction operations.

# Introduction
%%%
tag := "introduction"
htmlSplit := .never
%%%

## Why another visualization package?

The motto of Vizagrams is "high expressiveness with intuitive usability." In other words, the
goal is for users to be able to produce (complex) visualizations without having to become power
users or resorting to ad hoc methods, where the complexity is hidden by several lines of code.
To achieve this, Vizagrams integrates graphic specification and diagramming.

The framework implements a _diagramming DSL_, and builds a _visualization grammar_ on top of
it. The idea of constructing data visualization tools on top of diagramming frameworks is not
new: [Gadfly.jl](http://gadflyjl.org/stable/) is built on top of
[Compose.jl](https://giovineitalia.github.io/Compose.jl/latest/), and the R package
[ggplot2](https://ggplot2.tidyverse.org) on top of grid. What makes Vizagrams distinct is how it
uses the concepts of _graphical marks_ and _graphic expressions_ to blur the distinction between
data visualization and diagramming. This allows users to produce plots and manipulate them
using diagramming operations such as composition, translation, rotation, style
transformations, and so on.

## Features

 * A diagramming DSL inspired by the Haskell library
   [Diagrams](https://archives.haskell.org/projects.haskell.org/diagrams/).
 * A visualization grammar with a syntax similar to [Vega-Lite](https://vega.github.io/vega-lite/).
 * Custom graphical marks.
 * Graphic expressions, to create new data visualization specifications.
 * Plots manipulated and combined with diagramming operations.

## Installation

Add Vizagrams to the `lakefile.lean` of your project:

```
require vizagrams from git
  "https://github.com/arademaker/vizagrams" @ "main"
```

The diagrams are drawn in the infoview with `#diagram draw d`, and saved as SVG with
`VizBackend.save_svg "d.svg" d`.

## Citing

To cite Vizagrams, cite the paper on Vizagrams.jl:

```
@article{Barreira2025,
  author = {Barreira, Davi Sales and Medeiros e Sá, Asla and
    Coelho, Flávio Codeço},
  title = {Vizagrams.jl: A Julia-based visualization framework that
    integrates diagramming and data visualization},
  journal = {Journal of Open Source Software},
  year = {2025},
  volume = {10},
  number = {114},
  pages = {9037},
  doi = {10.21105/joss.09037},
}
```

# Quickstart
%%%
tag := "quickstart"
htmlSplit := .never
%%%

```lean -show
namespace Docs.Home
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
open Docs.Tutorials.DataVisualization (cars plotD)
```

Let us do some simple examples to illustrate how to use Vizagrams. We start with a simple
diagram:

```lean
def d : 𝕋 Mark :=
  (Prim.circle 1 : Mark) + translate ![2, 0] * (Prim.square 1 : Mark)
```

```viz
fig d
```

Note that `+` represents composition, and `translate ![2, 0]` is a translation. Besides
translations, we have rotations (`rotate θ`), uniform scaling (`scale s`) and stylistic
transformations (`Style`). Let us extend our previous diagram:

```lean
def outlined : Style :=
  { fill_color := some (.rgb 1 1 1), stroke_color := some (.rgb 0 0 0) }

def d' : 𝕋 Mark := outlined * (Prim.circle 2 : Mark) + d
```

```viz
fig d'
```

For plotting, we use the visualization grammar. If you have used
[Vega-Lite](https://vega.github.io/vega-lite/), this might look familiar. `cars` is the table
of the cars dataset of vega-datasets, read in {ref "tutorial-data-visualization"}[the tutorial on
data visualization]:

```lean
def plt : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Origin" })]
  (graphic := (Prim.circle 5 : Mark))
```

```viz
fig plt (height := 300)
```

We can use our diagram `d'` as a mark for a new plot:

```lean
def newPlt : 𝕋 Mark := plotD <| Plot.of cars
  #[("x", { field := "Horsepower" }), ("y", { field := "Miles_per_Gallon" }),
    ("color", { field := "Origin" }), ("size", { field := "Acceleration" })]
  (graphic := d')
```

```viz
fig newPlt (height := 300)
```

We can manipulate our plots and add new diagram elements in order to produce a new
visualization:

```lean
def vizTitle : 𝕋 Mark :=
  let t : TextMark :=
    { text := "Creating a New Viz", anchor := .c, fontsize := 20 }
  ((t : Mark) : 𝕋 Mark)

def vizFrame : 𝕋 Mark :=
  ({ fill_opacity := some 0, stroke_color := some (.rgb 0 0 0) } : Style) *
    (translate ![400, 100] * (Prim.rect 370 1000 : Mark))

def newViz : 𝕋 Mark :=
  newPlt + translate ![470, 0] * plt + vizFrame +
    translate ![400, 250] * vizTitle
```

```viz
fig newViz (height := 300)
```


```lean -show
end Docs.Home
```

# Tutorials
%%%
tag := "tutorials"
%%%

The tutorials go step by step from the basics of diagramming to more complex visualizations.

{include 2 Docs.Tutorials.Basics}

{include 2 Docs.Tutorials.CustomMarks}

{include 2 Docs.Tutorials.DataVisualization}

{include 2 Docs.Tutorials.Expressiveness}

{include 2 Docs.Tutorials.Customization}

{include 2 Docs.Tutorials.Polar}

{include 2 Docs.Tutorials.Composite}

# Gallery
%%%
tag := "gallery"
%%%

The gallery of Vizagrams.jl, written in Lean: each page builds a visualization step by step.

{include 2 Docs.Gallery.BoxPlot}

{include 2 Docs.Gallery.GroupedBar}

{include 2 Docs.Gallery.FloatingBar}

{include 2 Docs.Gallery.Histogram}

{include 2 Docs.Gallery.Minard}

{include 2 Docs.Gallery.Moritz}

{include 2 Docs.Gallery.Pca}

{include 2 Docs.Gallery.Penguins}

{include 2 Docs.Gallery.Nightingale}
