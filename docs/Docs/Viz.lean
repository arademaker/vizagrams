import VersoManual
import Vizagrams
import Docs.VizBlock

/-!
# Figures of Vizagrams diagrams

`fig d (height := h)` is the counterpart of Vizagrams.jl's `draw(d, height = h)`: it draws the
diagram scaled so that it is `h` units tall. The `viz` code block renders such a figure with
one unit per CSS pixel, so the figures have the sizes of the Vizagrams.jl documentation.

````
```viz
fig (rotate (π/4) * square) (height := 100)
```
````

Verso's `diagram` code block cannot be used as it is: it pads the SVG with 5 units on each
side and sizes it in `em` or in `%`, and Vizagrams diagrams are often only a few units wide.
-/


namespace Docs

/-- The diagram `d`, drawn and scaled to be `height` units (pixels in a `viz` block) tall. -/
def fig (d : FreeMonad.𝕋 GraphicalMark.Mark) (height : Float := 500) :
    Illuminate.Diagram Illuminate.SVG :=
  let D := VizBackend.draw d
  let h := D.height
  if h > 0 then D.scale (height / h) else D

end Docs
