import VersoManual
import Docs.Viz

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean
open Docs

#doc (Manual) "Working with Graphical Marks" =>
%%%
tag := "tutorial-custom-marks"
htmlSplit := .never
%%%

In Vizagrams, every drawing is, in final analysis, just a collection of graphical primitives.
These primitives are geometric shapes such as circles, lines, polygons, and so on. A graphical
mark is a type for which there exists a function that turns its values into diagrams; in other
words, a mark is a data type which we can represent as a diagram.

Note that, according to this definition, every primitive shape is itself a mark, since the
output diagram is just itself. Hence, when we define a diagram using primitives, this is
equivalent to using marks.

```lean -show
namespace Docs.Tutorials.CustomMarks
open GraphicalMark GraphicalPrimitive FreeMonad LinearAlgebra Envelope Sty
```

# Introducing Existing Marks

Vizagrams already comes with several graphical marks ready to use. Some of these graphical
marks are just the primitive geometric shapes (`Prim`), such as circles, rectangles, polygons,
lines and Bézier curves, while others are more complex, such as arrows and faces.

Vizagrams.jl lists them with `subtypes(Mark)`; Lean has no such command, but the marks of the
library are in the namespace `Marks`: `Arrow`, `Face`, `TextMark`, `Pizza`, `Bar`, `Area`,
`Trail`, `Hist`, `BoxPlot`, `Frame` and `Grid`. Many of them are components of data
visualizations, such as frames and grids. We are not going to use them now, as our goal is not
to introduce the data visualization aspects of Vizagrams. Let us instead start with some
simpler examples:

```lean
def arrow : 𝕋 Mark := (({} : Marks.Arrow) : Mark)
```

```viz
fig arrow (height := 100)
```

When we draw an `Arrow`, we are drawing a line together with a triangle. The advantage of
encapsulating them into a mark is that we can specify how to parametrize this mark in order to
get the desired behavior. This becomes clearer in the next example:

```lean
def face (f : Marks.Face) : 𝕋 Mark := ((f : Mark) : 𝕋 Mark)

def grey : Color := .rgb (128 / 255) (128 / 255) (128 / 255)

def faces : 𝕋 Mark :=
  face {} →
    face { eyestyle := { fill_color := some (.rgb 1 0 0) } } →
    face { smile := 1 } →
    face { smilestyle := { stroke_dash := some .dashed }, smile := -1 } →
    face { headstyle := { fill_color := some grey } }
```

```viz
fig faces (height := 100)
```

Note that the mark `Face` has parameters that allow us to modify some of its features, but not
everything. The overall "shape" of the face is kept.

We can combine different marks in the same diagram.

```lean
def angles : List Float := (List.range 11).map fun i => i.toFloat * π / 10

def ray (a : Float) : 𝕋 Mark :=
  rotate a *
    ((({ pts := #[![1, 0], ![2, 0]], headsize := a / 10 } : Marks.Arrow) :
      Mark) : 𝕋 Mark)

def combined : 𝕋 Mark :=
  face { smile := 0.5 } + (angles.map ray).foldr (· + ·) NilD +
    ({ fill_color := some grey } : Style) *
      (translate ![0, -1.5] * (Prim.rect 1 2 : Mark))
```

```viz
fig combined (height := 200)
```

# Creating Custom Marks

Besides the marks provided in Vizagrams, users can create their own marks and use them to
create diagrams. The process of mark creation can be divided in two steps. First, the user
creates a new data type, with an instance of `TypeName` (which `deriving TypeName` gives), so
that the diagrams keep the name of the mark. Secondly, the user gives an instance of
`MarkZeta`, whose function `ζ` turns the new mark into a diagram, and a coercion of the type to
`Mark`.

```lean
/-- A tree, `h` units tall. -/
structure Tree where
  h : Float := 2
deriving TypeName

def brown : Color := .rgb (165 / 255) (42 / 255) (42 / 255)
def green : Color := .rgb 0 (128 / 255) 0

-- Specifying how to draw a tree
instance : MarkZeta Tree := .mk fun tree =>
  let height := tree.h
  -- the trunk
  let trunk : 𝕋 Mark := ({ fill_color := some brown } : Style) *
    (translate ![0, height / 2] * (Prim.rect height 0.5 : Mark))
  -- the leaves
  let angles := (List.range 9).map fun i => i.toFloat * 0.7
  let leaf (x : Float) : 𝕋 Mark :=
    translate ![Float.cos x * 0.5, Float.sin x * 0.5] *
      (Prim.circle 0.3 : Mark)
  let leaves : 𝕋 Mark := ({ fill_color := some green } : Style) *
    ((Prim.circle 0.5 : Mark) + (angles.map leaf).foldr (· + ·) NilD)
  -- combining the trunk and the leaves to draw the tree
  trunk + translate ![0, height] * leaves

instance : Coe Tree Mark := ⟨Mark.mk⟩

def tree (h : Float := 2) : 𝕋 Mark := (({ h } : Tree) : Mark)
```

```viz
fig (tree 2 → tree 4)
```

The power of creating marks is that we can now use them to create other marks. Hence, we can
gradually increase the complexity of our marks. Let us use our tree mark to define a forest.
Vizagrams.jl places the trees at random; here the random numbers are the ones Julia's
`rand(n, 2)` gives after `Random.seed!(4)`, written out, so the forest is the same.

```lean -show
/-- The first 100 numbers of Julia's `rand()` after `Random.seed!(4)`. -/
def randoms : Array Float := #[
  0.640560125688334, 0.3244420648938249, 0.4284151183931746, 0.3539981006442484,
  0.6240687276682546, 0.6093405087159935, 0.8148945670877987, 0.8581761761029205,
  0.4037354612337182, 0.0465632242904217, 0.46079375823300184, 0.23653413851585414,
  0.5616823570640757, 0.8295347567225702, 0.6877230841636806, 0.48457722652079827,
  0.8574183603562568, 0.5019688218144165, 0.46509258174600643, 0.9139243738764997,
  0.8988924651705463, 0.21960977858670605, 0.06037385523635341, 0.11431932418843094,
  0.8276760414998834, 0.5475397233252607, 0.8159334877118128, 0.6791489434158131,
  0.9234073469913137, 0.588608026827289, 0.9655435124426841, 0.9689717890441853,
  0.3700511410277585, 0.9252731672804814, 0.36562522511027085, 0.15673193660803542,
  0.5761171392212233, 0.4815792427281611, 0.8499021885218158, 0.1512127891717162,
  0.6026315293750658, 0.8752427026103645, 0.4479437123418444, 0.6797418029178991,
  0.8951460038632557, 0.3753804665727667, 0.42139733688904235, 0.8162784435702374,
  0.4925105187447588, 0.21073940556559967, 0.33129739228282684, 0.4285687872702951,
  0.7705341197413721, 0.11200245309187484, 0.5380654173827643, 0.20485906499945394,
  0.6599616466199261, 0.5051499066121654, 0.6089184177322454, 0.8357702479228285,
  0.09942414283811873, 0.7330721267274701, 0.40800090600302463, 0.3676010970291791,
  0.9408622568595247, 0.6283323077663837, 0.4596363701822491, 0.38054865157982964,
  0.4202196080406787, 0.9357195644138552, 0.8749097390632607, 0.9887116589634328,
  0.8850442312936958, 0.654354549533481, 0.33035378144723415, 0.6362942989719393,
  0.5833842527846491, 0.7951315576134046, 0.1776254689978578, 0.25057409400489294,
  0.3091716853426798, 0.5701525393542016, 0.6994266946458999, 0.5763165356538221,
  0.8667895179398338, 0.5118850145976572, 0.7117564678568687, 0.5909473231353721,
  0.5628940413963958, 0.9770102709955509, 0.8877812184075815, 0.25634416951926386,
  0.7002010690740803, 0.062244153256606594, 0.5027044120217843, 0.10133253899454842,
  0.6260060524629513, 0.7912881561428027, 0.8176220920889817, 0.8510237962747135]
```

```lean
/-- A forest of `n` trees (at most 50). -/
structure Forest where
  n : Nat := 2
deriving TypeName

/-- `2 .* rand(n, 2) .- 1`: the positions of the trees, in a square of
side 2. Julia's matrices are stored by columns. -/
def positions (n : Nat) : Array Vec2 :=
  (Array.range n).map fun i =>
    let x : Float := randoms[i]!
    let y : Float := randoms[n + i]!
    ![2 * x - 1, 2 * y - 1]

instance : MarkZeta Forest := .mk fun m =>
  -- the trees behind (higher up) are drawn first
  let pos := (positions m.n).qsort fun p q => p.y > q.y
  let trees := pos.toList.map fun p => translate p * (scale 0.1 * tree)
  trees.foldr (· + ·) NilD +
    ({ fill_opacity := some 0.1 } : Style) * (Prim.square 2.5 : Mark)

instance : Coe Forest Mark := ⟨Mark.mk⟩
```

```viz
fig (({ n := 50 } : Forest) : Mark)
```

```lean -show
end Docs.Tutorials.CustomMarks
```
