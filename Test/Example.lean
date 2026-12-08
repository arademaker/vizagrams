import Vizagrams

open GeometricPrimitive
open VizBackend
open GraphicalPrimitive
open Sty
open GraphicalMark
open FreeMonad
open LinearAlgebra
-- Example: Drawing a "BarChart"
def data₁ : DataTable := .ofColumns! #[("h", .of #[1.0, 2.3, 0.7, 3.1, 0.3])]

def barPolygon (h : Float) (w : Float := 0.8) : Prim :=
  let pts : Array Vec2 :=
    #[![0, 0], ![w, 0], ![w, h], ![0, h]]
  new_polygon pts {fill_color := Color.mk (3*h/2) (2*h/3) (h/5) }

-- one bar per row: the coalgebra splits the table into its rows
def barExpr (row : DataTable) : 𝕋 Mark :=
  𝕋.pure (barPolygon (row.getFloatD 0 "h"))

def algBar (τ : List (𝕋 Mark)) : 𝕋 Mark :=
  match τ with
  | x :: xs => List.foldl (· →[0.5] ·) x xs
  | [] => 𝕋.pure Nil.mk

def bars : GraphicExpression DataTable := {
  expr := barExpr
  coalg := Dataset.rows
  alg := algBar
}

#diagram draw₁ ( bars.eval data₁)
