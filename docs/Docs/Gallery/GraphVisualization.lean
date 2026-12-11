import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Graph Visualization" =>
%%%
tag := "gallery-graph-visualization"
htmlSplit := .never
%%%

This example draws a graph: its nodes as circles and its edges as lines or arrows. It follows
the notebook `tutorials/graph_visualization.ipynb` of Vizagrams.jl. A plot places the nodes,
and its scales place the edges, which are drawn outside of the plot's graphic and then added to
the plot.

```lean -show
namespace Docs.Gallery.GraphVisualization
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
open Marks Plots Encodings
```

# The Graph

The notebook makes a random graph with Graphs.jl (`barabasi_albert(60, 1)` after
`Random.seed!(4)`), places its nodes with the `spring` layout of NetworkLayout.jl, and gives
each node a random value `c` for its color. Lean has neither package, so the 60 nodes (their
positions `x`, `y` and their value `c`) and the 59 edges (`src`, `dst`, numbering the nodes
from 1) are read from files with the numbers that the notebook's code gives.

```lean
def nodes : DataTable :=
  (DataTable.ofCSV (include_str "data/graph_nodes.csv")).toOption.getD {}

def edges : DataTable :=
  (DataTable.ofCSV (include_str "data/graph_edges.csv")).toOption.getD {}

/-- The number of column `c` in row `i`. -/
def num (t : DataTable) (i : Nat) (c : String) : Float :=
  ((t.get? i c).bind number?).getD 0

/-- The edges, as the pairs of their nodes, numbered from 0. -/
def edgeList : Array (Nat × Nat) :=
  (Array.range edges.nrows).map fun i =>
    ((num edges i "src").toUInt64.toNat - 1,
     (num edges i "dst").toUInt64.toNat - 1)

/-- The position of node `n`. -/
def pos (n : Nat) : Vec2 := ![num nodes n "x", num nodes n "y"]
```

```lean -show
#guard nodes.nrows == 60 ∧ edges.nrows == 59
```

# Nodes and Edges as Lines

The plot draws a circle for each node, colored by its value, with no legend for the colors.
The notebook also passes `config = (guide = false,)`; Vizagrams.jl replaces the guides only by a
mark, so this has no effect and the axes are drawn.

```lean
/-- The plot of the nodes, as circles of radius `r`. -/
def nodePlot (r : Float) : Except String Plot :=
  Plot.of nodes
    #[("x", { field := "x" }), ("y", { field := "y" }),
      ("color", { field := "c", legend := some { flag := false } })]
    (∑ fun row =>
      ({ fill_color := row.getColor? 0 "color" } : Style) *
        (translate ![num row 0 "x", num row 0 "y"] *
          ((Prim.circle r : Mark) : 𝕋 Mark)))
```

The edges are not data of the plot, so they are drawn apart: each end of an edge is placed by
the scales of the plot (`getscale`), as the nodes are. Then the specification of the plot (its
axes and frame), the edges and the graphic of the plot (the nodes) are added, in this order.

```lean
/-- The point `p` placed by the scales `x` and `y` of the plot. -/
def place (plt : Plot) (p : Vec2) : Vec2 :=
  let s (c : String) (v : Float) : Float :=
    (((plt.getscale c).bind fun sc => sc (.float v)).bind number?).getD 0
  ![s "x" p.x, s "y" p.y]

/-- The specification, the edges drawn by `edge`, and the graphic. -/
def withEdges (p : Except String Plot) (edge : Vec2 → Vec2 → 𝕋 Mark) :
    𝕋 Mark :=
  match p with
  | .ok plt =>
    let es := edgeList.toList.map fun (a, b) =>
      edge (place plt (pos a)) (place plt (pos b))
    ((plt.spec : Mark) : 𝕋 Mark) + es.foldr (· + ·) NilD + plt.graphicTree
  | .error _ => NilD

def graphLines : 𝕋 Mark :=
  withEdges (nodePlot 5) fun a b =>
    ((Prim.polyline #[a, b] : Mark) : 𝕋 Mark)
```

```viz
fig graphLines
```

# Edges as Arrows

A directed graph has arrows. Each arrow goes from the center of its first node to the edge of
the second one: it stops before the center of the second node by the size of its head plus 4.

```lean
/-- The arrow from `a` towards `b`, stopping `he + 4` before `b`. -/
def arrow (a b : Vec2) : 𝕋 Mark :=
  let he : Float := 2
  let le := Float.sqrt (norm_square (b - a))
  let α := 1 - (he + 4) / le
  let pte := (1 - α) • a + α • b
  ((({ pts := #[a, pte], headsize := 2 } : Arrow) : Mark) : 𝕋 Mark)

def graphArrows : 𝕋 Mark := withEdges (nodePlot 3) arrow
```

```viz
fig graphArrows (height := 400)
```

# A Diagram without a Plot

The graph can also be drawn as a plain diagram, without a plot: the nodes are circles at their
positions, as large as their values, and the edges are lines between them, all in the units of
the layout.

```lean
def graphDiagram : 𝕋 Mark :=
  let ngr := ((List.range nodes.nrows).map fun i =>
    translate (pos i) * (scale 0.5 *
      ((Prim.circle (num nodes i "c") : Mark) : 𝕋 Mark))).foldr (· + ·) NilD
  let egr := (edgeList.toList.map fun (a, b) =>
    ((Prim.polyline #[pos a, pos b] : Mark) : 𝕋 Mark)).foldr (· + ·) NilD
  ngr + egr
```

```viz
fig graphDiagram
```

```lean -show
end Docs.Gallery.GraphVisualization
```
