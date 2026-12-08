import Vizagrams

/- # exemple 1 -/

-- Drawing a circle and a Square

def d₁ : GraphicalPrimitive.Prim := {
  geom := GeometricPrimitive.Geom.circle 1 ![0,0]
  style := {fill_color := Sty.Color.rgb 0 0 0}
}

def d₂ : GraphicalPrimitive.Prim := {
  geom := GeometricPrimitive.Geom.rect 1 1 ![0.5,0.5]
  style := {fill_color := Sty.Color.rgb 0 0 0}
}

def fr : ProofWidgets.Svg.Frame where
  xmin   := -3
  ymin   := -3
  xSize  := 10
  width  := 500
  height := 400

def d₃ := translate ![2,2] * d₂

#diagram VizBackend.draw
  (d₁ + ( translate ![2,0.5] * d₂ : GraphicalPrimitive.Prim) )
  fr

open VizBackend

open Sty
def c₁ := new_circle 1 ![0,0] {fill_color := Color.rgb 1 0 0}
def c₂ := new_polygon
  #[![0,-0.5], ![1,-0.5], ![1,0.5], ![0,0.5]]
  { stroke_color := Color.rgb 0 1 0,
    stroke_width := Sty.StyleSize.px 5,
    fill_color := Color.rgb 0 0 1}

#diagram draw (c₁ →[1] c₂ ) fr

def c₃ : FreeMonad.𝕋 GraphicalMark.Mark := (c₁ →[1] c₂)
def c₄ := new_circle 2.5 ![0,0]
  {fill_color := Color.rgb 1 1 1, stroke_color := Color.rgb 0 0 0, stroke_width := Sty.StyleSize.px 1  }

#diagram draw (c₄ + c₃ ) fr
