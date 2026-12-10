import VersoManual
import Docs.Viz
import Docs.Tutorials.Basics
import Test.Tutorials.DataVisualization

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Vizagrams" =>
%%%
tag := "home"
%%%

Vizagrams is a visualization framework that integrates *diagramming* and *data
visualization*, with the goal of providing high expressiveness with intuitive usability.

This is a port to Lean of [Vizagrams.jl](https://github.com/davibarreira/Vizagrams.jl), by
Davi Sales Barreira, Asla Medeiros e Sá and Flávio Codeço Coelho, and of the framework of Davi
Barreira's thesis, _Data Visualization from a Category Theory Perspective_. The tutorials and
the gallery follow the [documentation of Vizagrams.jl](https://davibarreira.github.io/Vizagrams.jl/dev/),
with the Julia code of each example next to its Lean translation.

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
require vizagrams from git "https://github.com/arademaker/vizagrams" @ "main"
```

The diagrams are drawn in the infoview with `#diagram draw d`, and saved as SVG with
`VizBackend.save_svg "d.svg" d`.

## Citing

Vizagrams.jl:

```
@misc{Vizagrams.jl,
    author = {Davi Sales Barreira, Asla Medeiros e Sá, Flávio Codeço Coelho},
    title = {Vizagrams.jl},
    url = {https://github.com/davibarreira/Vizagrams.jl},
    version = {v0.1.0},
    year = {2024},
    month = {7},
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
open Tutorials.DataVisualization (cars plotD)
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
[Vega-Lite](https://vega.github.io/vega-lite/), this might look familiar. `cars` is a table
with a subset of the cars dataset of vega-datasets:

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

:::vizagramsJl
```
d = Circle() + T(2,0)*Square()
d = S(:fill=>:white,:stroke=>:black)*Circle(r=2) + d

plt = Plot(
    data=df,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Miles_per_Gallon,),
        color=(field=:Origin,)
    ),
    graphic=Circle(r=5)
)

new_plt = Plot(
    data=df,
    encodings=(
        x=(field=:Horsepower,),
        y=(field=:Miles_per_Gallon,),
        color=(field=:Origin,),
        size=(field=:Acceleration,),
    ),
    graphic = Mark(d)
)

viz_title = TextMark(text="Creating a New Viz",anchor=:c,fontsize=20)
viz_frame = S(:fillOpacity=>0,:stroke=>:black)T(400,100)*
    Rectangle(h=370,w=1000)
new_viz = new_plt + T(470,0)plt + viz_frame + T(400,250)*viz_title
```
:::

```lean -show
end Docs.Home
```

# Tutorials
%%%
tag := "tutorials"
%%%

The tutorials go step by step from the basics of diagramming to more complex visualizations.

{include 1 Docs.Tutorials.Basics}
