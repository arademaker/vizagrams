/-
Copyright (c) 2026 Vizagrams contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
import Vizagrams.Mark
import Vizagrams.Envelope
import Vizagrams.Data
import Lean.Parser.Term

/-!
# Graphic expressions

Port of `encoding/graphicalexpression.jl` of Vizagrams.jl (thesis §4.7.2).

A graphic expression (Def. 4.7.1) is a triple `(expr, alg, coalg)` over a dataset `D`:

```
expr  : D → 𝕋 Mark              -- draws one piece of the data
alg   : [𝕋 Mark] → 𝕋 Mark       -- combines the drawings (an algebra of the list functor)
coalg : D → [D]                 -- splits the data into pieces (a coalgebra)
```

and stands for the graphic `alg ∘ map expr ∘ coalg`, written `∑_{coalg}^{alg} expr` in the
thesis: split the data, draw each piece, combine the drawings (split-apply-combine).

| Vizagrams.jl | Lean |
|---|---|
| `GraphicExpression(expr, coalg, alg)` | `{ expr, alg, coalg }` (the thesis's order) |
| `graphic(data)` | `graphic data` (`CoeFun`), or `graphic.eval data` |
| `GraphicExpression(f)` | `GraphicExpression.ofFn f` |
| `table_coalg(; i, orderby, descend, group_all)` | `tableCoalg i orderby descend groupAll` |
| `op_alg(op; init)` | `opAlg op init` |
| `∑(expr; op, i, orderby, descend, init, group_all)` | `∑ (op := …) (i := …) … expr` |
| `Σ₂ ∘ Σ₁` | `Σ₂ ∘ Σ₁` (after `open GraphicExpression`), or `comp Σ₂ Σ₁` |
| `Σ₂ + Σ₁` | `Σ₂ + Σ₁` |
| `t * Σ` (`t` in `G`, `S` or `H`) | `t * Σ` (`Mat2Vec2`, `Style` or `ℍ`) |

The data is reached only through the `Dataset` class (`Vizagrams/Data.lean`), so `expr`
always receives a dataset: a row is a one-row dataset.

Differences from Vizagrams.jl (see `DEVIATIONS.md`): `opAlg` combines the drawings in the
order of the data, `a op (b op (c op init))`, as the thesis writes `∑`, where Julia's
`op_alg` gives `c op (b op (a op init))`; and a mark cannot yet be added to a graphic
expression (`mark + Σ`), since in Julia that turns the mark into a scatter plot, which
needs encodings.
-/

open GraphicalMark FreeMonad LinearAlgebra

/-- A graphic expression over datasets of type `D` (thesis Def. 4.7.1). -/
structure GraphicExpression (D : Type) where
  /-- Draws one piece of the data. -/
  expr : D → 𝕋 Mark
  /-- Combines the drawings of the pieces. -/
  alg : List (𝕋 Mark) → 𝕋 Mark
  /-- Splits the data into pieces. -/
  coalg : D → List D

namespace GraphicExpression

variable {D : Type}

/-- The graphic of `ge` on `d`: `alg ∘ map expr ∘ coalg`. -/
def eval (ge : GraphicExpression D) : D → 𝕋 Mark :=
  ge.alg ∘ List.map ge.expr ∘ ge.coalg

/-- A graphic expression is applied to data as a function. -/
instance : CoeFun (GraphicExpression D) (fun _ => D → 𝕋 Mark) := ⟨eval⟩

/-- A function as a graphic expression: the data is not split (`coalg d = [d]`) and the
drawing is kept as it is (`GraphicExpression(f)` in Julia). -/
def ofFn (f : D → 𝕋 Mark) : GraphicExpression D where
  expr := f
  alg := fun l => l.headD NilD
  coalg := fun d => [d]

/-- The algebra that combines a list with `op`, in order and starting from `init`:
`[a, b, c] ↦ a op (b op (c op init))` (`op_alg` in Julia, which reverses the list). -/
def opAlg {M : Type _} (op : M → M → M) (init : M) : List M → M :=
  fun xs => xs.foldr op init

/-- The coalgebra that splits a dataset (`table_coalg` in Julia):

- first, if `orderby` is a column, the rows are sorted by it (`descend` for descending);
- then, if `i` is a column, the rows are grouped by its values, in order of first
  appearance;
- otherwise, the dataset is split into its rows, or kept whole if `i` is given but is not a
  column and `groupAll` is set. -/
def tableCoalg [Dataset D] (i : Option String := none) (orderby : Option String := none)
    (descend : Bool := false) (groupAll : Bool := false) : D → List D := fun d =>
  let d := match orderby with
    | some c => Dataset.orderBy d c descend
    | none => d
  match i with
  | none => Dataset.rows d
  | some c =>
    match Dataset.groupBy d c with
    | some groups => groups
    | none => if groupAll then [d] else Dataset.rows d

/-- `∑ expr`: the graphic expression that splits the data with `tableCoalg` (by rows, or by
the groups of column `i`) and combines the drawings with `op` (composition `+` by default),
starting from `init` (the empty diagram by default). Written `∑ (i := "color") (op := …) expr`
(`∑(expr; op, i, orderby, descend, init, group_all)` in Julia). Since a graphic expression is
a function, `expr` may be another graphic expression: this nests them (thesis §4.7.2). -/
def sum [Dataset D] (expr : D → 𝕋 Mark) (op : 𝕋 Mark → 𝕋 Mark → 𝕋 Mark := (· + ·))
    (i : Option String := none) (orderby : Option String := none) (descend : Bool := false)
    (init : 𝕋 Mark := NilD) (groupAll : Bool := false) : GraphicExpression D where
  expr := expr
  alg := opAlg op init
  coalg := tableCoalg i orderby descend groupAll

/-- `∑ (op := …) (i := …) … expr` is `GraphicExpression.sum (op := …) (i := …) … expr`. The
named arguments come first, then `expr` as one argument (a name, a parenthesized term or a
`fun`), so `∑ f + ∑ g` is `(∑ f) + (∑ g)`. -/
syntax (name := graphicSum) "∑" (ppSpace colGt Lean.Parser.Term.namedArgument)* ppSpace colGt term:max : term

macro_rules
  | `(∑ $args:namedArgument* $e) =>
    -- the named arguments are spliced into the application as they are
    let args : Lean.TSyntaxArray `term := args.map (⟨·.raw⟩)
    `(GraphicExpression.sum $args* $e)

/-- Nesting: the graphic expression that splits and combines as `outer`, and draws each piece
with `inner` (`Σ₂ ∘ Σ₁` in Julia and in the thesis). -/
def comp (outer inner : GraphicExpression D) : GraphicExpression D where
  expr := inner.eval
  alg := outer.alg
  coalg := outer.coalg

/-- `Σ₂ ∘ Σ₁` is `comp Σ₂ Σ₁`. Scoped, so that function composition keeps its own error
messages elsewhere: write `open GraphicExpression` to use it. -/
scoped infixr:90 " ∘ " => GraphicExpression.comp

/-- `Σ₂ + Σ₁` draws both graphics on the same data and composes them. -/
instance : HAdd (GraphicExpression D) (GraphicExpression D) (GraphicExpression D) where
  hAdd a b := ofFn fun d => a d + b d

/-- `h * Σ` applies `h` to the drawing of each piece, before they are combined. -/
instance : HMul ℍ (GraphicExpression D) (GraphicExpression D) where
  hMul h ge := { ge with expr := fun d => h * ge.expr d }

/-- `g * Σ` applies the geometric transformation `g` to the drawing of each piece. -/
instance : HMul Mat2Vec2 (GraphicExpression D) (GraphicExpression D) where
  hMul g ge := { ge with expr := fun d => g * ge.expr d }

/-- `s * Σ` applies the style `s` to the drawing of each piece. -/
instance : HMul Sty.Style (GraphicExpression D) (GraphicExpression D) where
  hMul s ge := { ge with expr := fun d => s * ge.expr d }

end GraphicExpression
