import Test.Helpers

/-! # Tests for `Vizagrams.GraphicExpression` -/

open LinearAlgebra GeometricPrimitive GraphicalPrimitive GraphicalMark FreeMonad Envelope Test
open GraphicExpression

/-- The centers of the primitives of a diagram, in drawing order. -/
def centers (t : 𝕋 Mark) : Array Vec2 :=
  (flat t).map fun p =>
    let bb := bounding_box_prim p
    (0.5 : Float) • (bb.lower + bb.upper)

def centersApprox (t : 𝕋 Mark) (cs : Array Vec2) : Bool :=
  ptsapprox (centers t) cs

def data : DataTable := .ofColumns! #[
  ("x", .of #[1.0, 2.0, 3.0]),
  ("c", .of #["a", "b", "a"])]

def xs (d : DataTable) : Array Float := (Array.range d.nrows).map (d.getFloatD · "x")

/-- A unit circle at `(x, 0)` for the first row. -/
def dot (row : DataTable) : 𝕋 Mark := (Prim.circle 1 ![row.getFloatD 0 "x", 0] : Mark)

/-! ## `opAlg`: the order of the data, `a op (b op (c op init))` -/

#guard opAlg (· ++ ·) "" ["a", "b", "c"] == "abc"
#guard opAlg (fun a b => s!"({a} {b})") "z" ["a", "b", "c"] == "(a (b (c z)))"
#guard opAlg (· ++ ·) "z" [] == "z"

/-! ## `tableCoalg`, branch by branch (Julia's `table_coalg`) -/

/-- The `x` values of each piece of `data`. -/
def pieces (coalg : DataTable → List DataTable) : List (Array Float) := (coalg data).map xs

-- no `i`: the rows
#guard pieces tableCoalg == [#[1], #[2], #[3]]
-- `i` a column: the groups, in order of first appearance
#guard pieces (tableCoalg (i := "c")) == [#[1, 3], #[2]]
-- `i` not a column: the rows, or the whole dataset with `groupAll`
#guard pieces (tableCoalg (i := "nope")) == [#[1], #[2], #[3]]
#guard pieces (tableCoalg (i := "nope") (groupAll := true)) == [#[1, 2, 3]]
-- `orderby` sorts before grouping
#guard pieces (tableCoalg (orderby := "x") (descend := true)) == [#[3], #[2], #[1]]
#guard pieces (tableCoalg (i := "c") (orderby := "x") (descend := true)) ==
  [#[3, 1], #[2]]
-- `orderby` not a column: unchanged
#guard pieces (tableCoalg (orderby := "nope")) == [#[1], #[2], #[3]]

/-! ## `∑` -/

-- composition, in the order of the data
#guard centersApprox ((∑ dot) data) #[![1, 0], ![2, 0], ![3, 0]]
-- stacking: the first piece stays, the next ones are placed to its right
#guard centersApprox ((∑ (op := (· →[0.5] ·)) dot) data) #[![1, 0], ![3.5, 0], ![6, 0]]
-- `NilD` (the default `init`) does not move anything, as Julia's `beside`
#guard centersApprox (NilD →[0.5] dot data) #[![1, 0]]
#guard centersApprox (dot data →[0.5] NilD) #[![1, 0]]
-- no data: just `init`
#guard (flat ((∑ dot) DataTable.empty)).size == 0
#guard centersApprox ((∑ (init := dot data) dot) DataTable.empty) #[![1, 0]]

/-! ## Combinators -/

-- `+`: both graphics on the same data
#guard centersApprox ((∑ dot + ∑ (op := (· →[0.5] ·)) dot) data)
  #[![1, 0], ![2, 0], ![3, 0], ![1, 0], ![3.5, 0], ![6, 0]]

-- `t * Σ` transforms each piece before they are combined: scaled circles of radius 2 at
-- 2, 4, 6, stacked with a gap of 0.5 (scaling the result would double the gaps)
#guard centersApprox ((scale 2 * ∑ (op := (· →[0.5] ·)) dot) data)
  #[![2, 0], ![6.5, 0], ![11, 0]]
#guard centersApprox (((translate ![0, 1] : Mat2Vec2) * ∑ dot) data)
  #[![1, 1], ![2, 1], ![3, 1]]

-- nesting: group by `c`, stack each group, compose the groups (thesis §4.7.2)
def stacked : GraphicExpression DataTable := ∑ (op := (· →[0.5] ·)) dot
#guard centersApprox ((∑ (i := "c") stacked) data) #[![1, 0], ![3.5, 0], ![2, 0]]
#guard centersApprox ((∑ (i := "c") dot ∘ stacked) data) #[![1, 0], ![3.5, 0], ![2, 0]]

-- `ofFn` keeps the data whole
#guard centersApprox ((ofFn dot) data) #[![1, 0]]

-- the `∘` of `GraphicExpression` does not hide function composition
#guard ((· + 1) ∘ (· * 2)) 3 == 7
