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

/-- The diagram `d`, drawn and scaled to be `height` units (pixels in a `viz` block) tall, or
`width` units wide when a width is given (Vizagrams.jl's `draw(d, width = w)`). -/
def fig (d : FreeMonad.𝕋 GraphicalMark.Mark) (height : Float := 500)
    (width : Option Float := none) : Illuminate.Diagram Illuminate.SVG :=
  let D := VizBackend.draw d
  match width with
  | some w => if D.width > 0 then D.scale (w / D.width) else D
  | none => if D.height > 0 then D.scale (height / D.height) else D

end Docs
