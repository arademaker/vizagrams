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
  new_polygon pts {fill_color := Color.rgb (3*h/2) (2*h/3) (h/5) }

def barExpr (row : DataTable) : 𝕋 Mark :=
  𝕋.pure (barPolygon (row.getFloatD 0 "h"))

-- one bar per row, each to the right of the previous one
def bars : GraphicExpression DataTable := ∑ (op := (· →[0.5] ·)) barExpr

#diagram draw₁ (bars data₁)
