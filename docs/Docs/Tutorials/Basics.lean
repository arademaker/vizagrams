import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "1 - Diagramming Basics" =>
%%%
tag := "tutorial-basics"
htmlSplit := .never
%%%

In this tutorial, we show how Vizagrams can be used to produce diagrams.
We start from a simple example, and gradually present more complex examples.

```lean -show
namespace Docs.Tutorials.Basics
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty Marks
```

# Drawing a simple diagram

The basic building blocks for any diagram are graphical marks and graphical transformations.
We can think of graphical marks as graphical objects that can be drawn in the screen, while the
graphical transformations are actions such as translations, rotations, change of color, and so
on. Vizagrams provides some ready to use marks, but users can define their own marks, which is
the topic of another tutorial.

Let us start with a very simple example:

```lean
-- My first diagram
def d₁ : 𝕋 Mark := (Prim.circle 1 : Mark)
```

```viz
fig d₁
```

In the code above, we simply define a diagram `d₁` as containing a circle of radius `1` and
center `[0,0]`. `fig` turns the diagram into an SVG figure, which is then rendered by the
browser. It also scales the drawing to fit a specific height. The default height is 500; we can
pass another height in order to get either a smaller or larger figure.

```viz
fig d₁ (height := 100)
```

:::vizagramsJl
```
d = Circle()
draw(d)
draw(d, height=100, pad=20)
```
:::

# Applying Transformations

Graphical transformations can be either geometric or aesthetic. The geometric transformations
are translations (`translate ![x, y]`), rotations (`rotate θ`) and uniform scaling (`scale s`).
For aesthetic (stylistic) transformations we use a `Style`, such as
`{ fill_color := some (.rgb 1 0 0) }`, which applies the fill color red.

The way we apply transformations follows a mathematical notation. We use `*` to represent the
action of applying a transformation to a mark. Moreover, we can compose transformations also
using `*`. Let us do some examples to clarify.

```lean
def square : 𝕋 Mark := (Prim.square 1 : Mark)
```

```viz
fig square (height := 100)
```

```viz
fig (rotate (π / 4) * square) (height := 100)
```

```lean
def redBlue : Style :=
  { fill_color := some (.rgb 1 0 0), stroke_color := some (.rgb 0 0 1),
    stroke_width := some (.px 2) }
```

```viz
fig (redBlue * square) (height := 100)
```

```viz
fig (redBlue * (rotate (π / 4) * square)) (height := 100)
```

:::vizagramsJl
```
d = Square()
d = R(π/4)*Square()
d = S(:fill=>:red,:stroke=>:blue,:strokeWidth=>2)*Square()
d = S(:fill=>:red,:stroke=>:blue,:strokeWidth=>2)R(π/4)*Square()
```
:::

# Combining Marks for more complex Diagrams

A diagram with a single graphical mark is not very interesting. We can construct more complex
diagrams by "adding" marks together. The process of adding marks is akin to drawing a mark one
on top of the other, similar to how in an SVG file we write the tag for a different geometry one
after another.

```lean
def fill (c : Color) : Style := { fill_color := some c }

def circle : 𝕋 Mark := (Prim.circle 1 : Mark)
def triangle : 𝕋 Mark := (Prim.regular_polygon 3 : Mark)
```

```viz
fig (fill (.rgb 0 0 1) * circle + fill (.rgb 1 0 0) * triangle +
  fill (.rgb 0 (128 / 255) 0) * square) (height := 100)
```

We now have the tools to create very complex diagrams, it is just a matter of adding marks and
applying transformations.

```lean
def shapes : 𝕋 Mark :=
  translate ![3, 0] * circle + translate ![0, 2] * triangle +
    rotate (π / 10) * (scale 2 * square)
```

```viz
fig shapes (height := 100)
```

Note also that our `*` operator is distributive, hence, we can apply the same transformations
to several marks at once.

```lean
def redLine : Style :=
  { stroke_color := some (.rgb 1 0 0), stroke_width := some (.px 5) }
def line : 𝕋 Mark := (Prim.polyline #[![0, 0], ![3, 0], ![3, 3]] : Mark)
```

```viz
fig (fill (.rgb 0 0 1) * shapes + translate ![2, -2] * (redLine * line)) (height := 100)
```

:::vizagramsJl
```
d = S(:fill=>:blue)Circle() + S(:fill=>:red)RegularPolygon(n=3) + S(:fill=>:green)Square()
d = T(3,0)Circle() + T(0,2)RegularPolygon(n=3) + R(π/10)U(2)Square()
d = S(:fill=>:blue)*(T(3,0)Circle() + T(0,2)RegularPolygon(n=3) + R(π/10)U(2)Square()) +
    T(2,-2)S(:stroke=>:red,:strokeWidth=>5)Line([[0,0],[3,0],[3,3]])
```
:::

# Combining Diagrams

We can combine marks and apply transformations. Similarly, we can combine previously created
diagrams to create new diagrams.

```lean
def e₁ : 𝕋 Mark := circle + translate ![2, 0] * circle
def e₂ : 𝕋 Mark := fill (.rgb 0 0 1) * shapes
```

```viz
fig (e₁ + translate ![5, 0] * (rotate (π / 5) * e₂)) (height := 100)
```

:::vizagramsJl
```
d1 = Circle() + T(2,0)*Circle()
d2 = S(:fill=>:blue)*(T(3,0)Circle() + T(0,2)RegularPolygon(n=3) + R(π/10)U(2)Square())
d  = d1 + T(5,0)R(π/5)*d2
```
:::

# Stacking Diagrams

The basic geometric transformations are translations, rotations, reflections, and scaling. Yet,
Vizagrams provides some stacking operations to ease the process of diagram drawing. Stacking
places two marks one right next to the other in a given direction. This is done by computing
the envelope (similar to a bounding box) of each mark, and then translating the marks
accordingly.

```viz
fig (circle → circle ↑ square) (height := 100)
```

We can add some spacing between the stacked marks by giving it in brackets.

```viz
fig (circle →[0.5] (circle →[0.5] circle)) (height := 100)
```

One has to pay attention to the parentheses, as the order matters. Yet, we can use folds to
reduce the clutter. For example, let us stack several circles side by side with a 0.5 spacing.

```viz
fig ((List.replicate 4 circle).foldr (fun c d => c →[0.5] d) circle) (height := 100)
```

:::vizagramsJl
```
d = Circle() → Circle() ↑ Square()
d = Circle() → (T(0.5,0),Circle() → (T(0.5,0),Circle()))
d = mapreduce(c->Circle(), (x,y)-> x → (T(0.5,0),y), 1:5)
```
:::

# Text

Text is also a mark. Hence, we can apply geometric and aesthetic transformations.

```lean
def text (s : String) (anchor : Anchor := .c) (fontfamily := "Helvetica") :
    𝕋 Mark :=
  (({ text := s, anchor, fontsize := 1, fontfamily } : TextMark) : Mark)
```

```viz
fig (text "My Text" (fontfamily := "Futura")) (height := 100)
```

Let us alter the anchor values to show how it behaves. We draw a cross around the position of
the text, in order to make clear how the text moves.

```lean
def cross : 𝕋 Mark :=
  (Prim.polyline #[![-3, 0], ![3, 0]] : Mark) +
    rotate (π / 2) * (Prim.polyline #[![-3, 0], ![3, 0]] : Mark)

def anchors : List (Anchor × String) :=
  [(.c, "C"), (.s, "S"), (.n, "N"), (.e, "E"), (.w, "W"),
   (.se, "SE"), (.sw, "SW"), (.ne, "NE"), (.nw, "NW")]

def anchored (a : Anchor × String) : 𝕋 Mark := cross + text a.2 a.1
```

```viz
fig ((anchors.map anchored).foldr (fun c d => c →[0.5] d) NilD) (height := 80)
```

Vizagrams.jl can also write LaTeX formulas, with `TextMark(text=L"...")`. The Lean library does
not have this yet: it would need a TeX math layout engine.

:::vizagramsJl
```
d = S(:fontFamily=>"Futura")TextMark(text="My Text",anchor=:c,fontsize=1)

cross = Line([[-3,0],[3,0]]) + R(π/2)Line([[-3,0],[3,0]])
anchors = [:c, :s, :n, :e, :w, :se, :sw, :ne, :nw]
d = mapreduce(a ->cross + TextMark(text=uppercase("$a"),anchor=a,fontsize=1),
    (x,y)-> x → (T(0.5,0),y),anchors)
```
:::

# A Final Example

We end this tutorial with a fractal diagram.

```lean
def sierpinski : Nat → 𝕋 Mark
  | 0 => (Prim.polygon #[![1, 0], ![0, 0], ![1 / 2, 1]] : Mark)
  | n + 1 =>
    let t := sierpinski n
    scale 0.5 * (translate ![-1 / 2, 0] * t + translate ![0, 1] * t +
      translate ![1 / 2, 0] * t)
```

```viz
fig (sierpinski 5)
```

:::vizagramsJl
```
function sierpinski(n)
    if n == 0
        return Polygon([(1,0), (0,0), (1/2, 1)])
    else
        t = sierpinski(n - 1)
        return U(0.5) * (T(-1/2,0)t + T(0,1)t + T(1/2,0)t)
    end
end
d = sierpinski(5)
```
:::

```lean -show
end Docs.Tutorials.Basics
```
