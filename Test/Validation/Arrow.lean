import Test.Helpers

/-! # Tests for `Marks.Arrow`, the alignment helpers and `Showoff`

The cases compared with Vizagrams.jl are in `Test/Reference/Align.lean`,
`Test/Reference/Showoff.lean` and the golden tests; these are the cases where the port
differs on purpose (`DEVIATIONS.md`), and a few readable examples. -/

open LinearAlgebra GraphicalPrimitive GeometricPrimitive GraphicalMark FreeMonad Envelope Sty Test

def arrowPrims (a : Marks.Arrow) : Array Prim := flat ((a : Mark) : 𝕋 Mark)

/-! ## Arrows -/

-- the default arrow: the line and a triangle
#guard (arrowPrims {}).size == 2
-- no head with head size zero, a negative head size (Julia: an error) or a single point
#guard (arrowPrims { headsize := 0 }).size == 1
#guard (arrowPrims { headsize := -1 }).size == 1
#guard (arrowPrims { pts := #[![1, 1]] }).size == 1
-- no points: the empty diagram, which does not move a bounding box or an alignment
#guard (arrowPrims { pts := #[] }).isEmpty
#guard
  let e : 𝕋 Mark := (({ pts := #[] } : Marks.Arrow) : Mark)
  let b := bounding_box_𝕋 (e + ((Prim.circle 1 ![5, 5] : Prim) : Mark))
  b.lower == ![4, 4] && b.upper == ![6, 6]
-- the head of a horizontal arrow is a triangle pointing right, half a head size past the end
#guard
  let b := bounding_box_prims (arrowPrims { pts := #[![0, 0], ![10, 0]], headsize := 2 })
  approx (b.upper 0) 13 1e-9
-- `ofXY` zips the coordinates; its default head size is 1, as in Julia
#guard (Marks.Arrow.ofXY #[0, 1] #[2, 3]).pts == #[![0, 2], ![1, 3]]
#guard (Marks.Arrow.ofXY #[0, 1] #[2, 3]).headsize == 1
-- the head style applies to the head only
#guard
  let ps := arrowPrims { headstyle := { fill_color := some (.rgb 1 0 0) } }
  ps[0]!.style.fill_color == none && ps[1]!.style.fill_color == some (.rgb 1 0 0)

-- the default head is a triangle primitive of radius `headsize`, as in Julia
#guard match (arrowPrims { headsize := 2 })[1]!.geom with
  | .regular_polygon 3 _ r _ => approx r 2 1e-9
  | _ => false
-- a head of another mark type, here a text mark: the arrow is still a mark that adds to the
-- others, and draws the text as its head
def textHead : Marks.Arrow :=
  { pts := #[![0, 0], ![10, 0]], headsize := 2,
    headmark := some ((({ text := "x" } : Marks.TextMark) : Mark) : 𝕋 Mark) }
#guard
  let d : 𝕋 Mark := (textHead : Mark) + (Prim.circle 1 : Mark)
  (flat d).any fun p => match p.geom with | .text .. => true | _ => false

/-! ## Alignment -/

def sqr (l : Float) (c : Vec2) : 𝕋 Mark := (Prim.square l c : Mark)

-- a square of side 2 at the origin and one of side 4 at (10, 10): the small one moves to the
-- left edge (x = 8), right edge (x = 12), top, bottom, center of the big one
#guard (aleft (sqr 4 ![10, 10]) (sqr 2 ![0, 0])).b == ![9, 0]
#guard (aright (sqr 4 ![10, 10]) (sqr 2 ![0, 0])).b == ![11, 0]
#guard (atop (sqr 4 ![10, 10]) (sqr 2 ![0, 0])).b == ![0, 11]
#guard (abottom (sqr 4 ![10, 10]) (sqr 2 ![0, 0])).b == ![0, 9]
#guard (acenter (sqr 4 ![10, 10]) (sqr 2 ![0, 0])).b == ![10, 0]
#guard (amiddle (sqr 4 ![10, 10]) (sqr 2 ![0, 0])).b == ![0, 10]
-- the empty diagram is not moved and moves nothing
#guard aleft NilD (sqr 2 ![0, 0]) == identity
#guard acenter (sqr 2 ![0, 0]) NilD == identity
-- `centralize_graphic` puts the center of the bounding box at the origin
#guard
  let b := bounding_box_𝕋 (centralize_graphic (sqr 4 ![10, -3]))
  b.lower == ![-2, -2] && b.upper == ![2, 2]
-- the empty diagram stays empty (Julia: an error, it has no bounding box)
#guard (flat (centralize_graphic NilD)).isEmpty

/-! ## Tick labels -/

#guard Showoff.showoff #[0, 0.25, 0.5, 0.75, 1] == #["0.00", "0.25", "0.50", "0.75", "1.00"]
#guard Showoff.showoff #[10, 20, 30] == #["10", "20", "30"]
#guard Showoff.showoff #[0, 50000, 100000] == #["0", "5.0×10⁴", "1.0×10⁵"]
-- no labels for no values (Julia: an error)
#guard Showoff.showoff #[] == #[]
