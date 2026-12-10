/-
Copyright (c) 2025 Henrique Borges. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
Authors: Davi Barreira, Henrique Borges
-/
import Illuminate
import Vizagrams.Style
import Vizagrams.Envelope
import Vizagrams.Mark

/-!
# Visualization Backend for Vizagrams

This module renders Vizagrams diagrams through
[Illuminate](https://github.com/leanprover/illuminate). Vizagrams keeps its own model
(primitives, graphical transformations, mark trees); the backend only translates the final
list of primitives into an `Illuminate.Diagram` and lets Illuminate produce SVG and the
infoview widget.

## Pipeline

```
𝕋 Mark ──flat──▶ Array Prim ──to_diagram──▶ Illuminate.Diagram SVG ──▶ SVG string / widget
```

## Drawing

- `#diagram draw t` shows a diagram `t : 𝕋 Mark` in the infoview, fitted to its content.
- `#diagram draw t fr` shows it inside a fixed `Frame` (a viewport in diagram units).
- `to_svg t` returns the SVG document as a string; `save_svg path t` writes it to a file.
- `draw_svg ps` does the same as `draw` for a plain `Array Prim`.

## Default style

Attributes left unset by a primitive's style are taken from `default_style`, as in
Vizagrams.jl: closed shapes are filled black, open curves get a black stroke.

## Gradients

A `Geom.linear_gradient id …` primitive draws nothing; the shapes of the same diagram with
`Style.fill_gradient := some id` are filled with it (in diagram units, so the gradient moves
with the transformations applied to its primitive). Text is always filled with a plain color.

## Units

Coordinates are diagram units with the y-axis pointing up. Stroke widths given with
`StyleSize.abs` are in diagram units. `StyleSize.px n` widths are converted to diagram units
assuming the drawing is displayed `nominal_width_px` (400) pixels wide; a stroke color
without a width gets 1 px. Text sizes are in diagram units; the text position is its
baseline start (approximately: Illuminate centers text vertically on its anchor).

`Geom.path d` strings are SVG path data in diagram units (y up); the commands
`M L H V C Q A Z` (absolute and relative) are supported.
-/

open GeometricPrimitive
open GraphicalPrimitive
open Sty
open FreeMonad
open GraphicalMark
open LinearAlgebra

namespace VizBackend

/-!
### Frames
-/

/-- A viewport in diagram units: the rectangle `[xmin, xmin + width] × [ymin, ymin + height]`.
Drawing inside a frame clips the diagram to it. -/
structure Frame where
  /-- Left edge. -/
  xmin : Float := -3
  /-- Bottom edge. -/
  ymin : Float := -3
  /-- Width. -/
  width : Float := 10
  /-- Height. -/
  height : Float := 10
deriving Repr, Inhabited

/-- Default frame: the square `[-3, 7] × [-3, 7]`. -/
def default_frame : Frame := {}

/--
Convert a bounding box to a frame that fits it exactly.
-/
def BoundingBox.toFrame (bb : Envelope.BoundingBox) : Frame :=
  { xmin := bb.lower 0, ymin := bb.lower 1,
    width := bb.upper 0 - bb.lower 0, height := bb.upper 1 - bb.lower 1 }

/-- Nominal display width, in pixels, used to convert `StyleSize.px` stroke widths. -/
def nominal_width_px : Float := 400

/-!
### Translation to Illuminate
-/

/-- Converts a vector to an Illuminate vector. -/
def to_ivec (v : Vec2) : Illuminate.Vec2 := ⟨v.x, v.y⟩

/-- Converts a color (components in `[0, 1]`) to an 8-bit Illuminate color, with its alpha
multiplied by `opacity` (`fill-opacity` or `stroke-opacity` in SVG). -/
def to_icolor (c : Sty.Color) (opacity : Float := 1) : Illuminate.Color :=
  let q (f : Float) : UInt8 := (Float.round (max 0 (min 1 f) * 255)).toUInt8
  { r := q c.r, g := q c.g, b := q c.b, a := max 0 (min 1 (c.a * opacity)) }

/-- The Illuminate dash pattern of a stroke; solid when unset. -/
def to_idash : Option Sty.StrokeDash → Illuminate.StrokeDash
  | none | some .solid => .solid
  | some .dashed => .dashed
  | some .dotted => .dotted
  | some .dashDot => .dashDot

/-- The line join of Illuminate for a stroke's `stroke_linejoin` (`miter` when unset). -/
def to_ijoin : Option Sty.LineJoin → Illuminate.LineJoin
  | none | some .miter => .miter
  | some .round => .round
  | some .bevel => .bevel

/-- The gradient with the alpha of its stops multiplied by `opacity` (`fill-opacity` on a
gradient fill in SVG). -/
def fade_gradient (opacity : Float) : Illuminate.Gradient → Illuminate.Gradient
  | .linear x1 y1 x2 y2 stops spread => .linear x1 y1 x2 y2 (fade stops) spread
  | .radial cx cy r fx fy fr stops spread => .radial cx cy r fx fy fr (fade stops) spread
where
  fade (stops : Array Illuminate.GradientStop) : Array Illuminate.GradientStop :=
    stops.map fun st => { st with color.a := max 0 (min 1 (st.color.a * opacity)) }

/-- Tokenizes SVG path data into command letters and numbers. -/
private def tokenize_path (d : String) : Array String := Id.run do
  let mut toks : Array String := #[]
  let mut cur := ""
  for c in d.toList do
    if c.isAlpha && c != 'e' && c != 'E' then
      if cur != "" then toks := toks.push cur
      toks := toks.push c.toString
      cur := ""
    else if c == ',' || c == ' ' || c == '\n' || c == '\t' then
      if cur != "" then toks := toks.push cur
      cur := ""
    else if c == '-' && cur != "" && !(cur.endsWith "e" || cur.endsWith "E") then
      toks := toks.push cur
      cur := "-"
    else
      cur := cur.push c
  if cur != "" then toks := toks.push cur
  return toks

/-- Parses a decimal number (optional sign and fractional part, no exponent). -/
private def parse_number (s : String) : Float :=
  let neg := s.startsWith "-"
  let s := if neg then (s.drop 1).toString else s
  let (ip, fp) := match s.splitOn "." with
    | [a, b] => (a, b)
    | [a] => (a, "")
    | _ => ("0", "")
  let v := (ip.toNat?.getD 0).toFloat +
    (if fp.isEmpty then 0 else (fp.toNat?.getD 0).toFloat / (10 : Float) ^ fp.length.toFloat)
  if neg then -v else v

/-- Parses SVG path data (`M L H V C Q A Z`, absolute and relative) in diagram units. -/
def parse_path (d : String) : Illuminate.PathData := Id.run do
  let toks := tokenize_path d
  let mut cmds : Array Illuminate.PathCmd := #[]
  let mut i := 0
  let mut op := 'M'
  let mut pos : Illuminate.Vec2 := 0
  let mut start : Illuminate.Vec2 := 0
  while i < toks.size do
    let t := toks[i]!
    if t.length == 1 && t.front.isAlpha then
      op := t.front
      i := i + 1
      if op == 'Z' || op == 'z' then
        cmds := cmds.push .closePath
        pos := start
      continue
    let rel := op.isLower
    let base : Illuminate.Vec2 := if rel then pos else 0
    let n (k : Nat) : Float := parse_number (toks[i + k]?.getD "0")
    let pt (k : Nat) : Illuminate.Vec2 := base + ⟨n k, n (k + 1)⟩
    match op.toUpper with
    | 'M' =>
      let p := pt 0
      cmds := cmds.push (.moveTo p); pos := p; start := p; i := i + 2
      op := if rel then 'l' else 'L'
    | 'L' =>
      let p := pt 0
      cmds := cmds.push (.lineTo p); pos := p; i := i + 2
    | 'H' =>
      let p : Illuminate.Vec2 := ⟨(if rel then pos.x else 0) + n 0, pos.y⟩
      cmds := cmds.push (.lineTo p); pos := p; i := i + 1
    | 'V' =>
      let p : Illuminate.Vec2 := ⟨pos.x, (if rel then pos.y else 0) + n 0⟩
      cmds := cmds.push (.lineTo p); pos := p; i := i + 1
    | 'C' =>
      let p := pt 4
      cmds := cmds.push (.curveTo (pt 0) (pt 2) p); pos := p; i := i + 6
    | 'Q' =>
      let q := pt 0
      let p := pt 2
      cmds := cmds.push
        (.curveTo (pos + (2 / 3 : Float) • (q - pos)) (p + (2 / 3 : Float) • (q - p)) p)
      pos := p; i := i + 4
    | 'A' =>
      let p := pt 5
      cmds := cmds.push (.arcTo (n 0) (n 1) (n 2) (n 3 != 0) (n 4 != 0) p); pos := p; i := i + 7
    | _ => i := i + 1
  return ⟨cmds⟩

/-- The Illuminate gradient of a `Geom.linear_gradient` (in diagram units); offsets and colors
are paired in order, extra ones are dropped. -/
def gradient_of : Geom → Option Illuminate.Gradient
  | .linear_gradient _ p1 p2 os cs =>
    some (.linear p1.x p1.y p2.x p2.y
      ((os.zip cs).map fun (o, c) => { offset := o, color := to_icolor c }))
  | _ => none

/-- The rotation of `v` by `θ`, for Illuminate vectors. -/
private def irotate (v : Illuminate.Vec2) (θ : Float) : Illuminate.Vec2 :=
  ⟨v.x * Float.cos θ - v.y * Float.sin θ, v.x * Float.sin θ + v.y * Float.cos θ⟩

/-- How far above the baseline Illuminate's text position is, in ems: Illuminate draws
text with `dominant-baseline: central`. -/
def text_baseline_shift : Float := 0.27

/-- The geometry of a primitive as an Illuminate diagram, with the given fill and stroke.
With `gradient` (in diagram units), the shape is filled with it instead of `fill`. -/
def geom_to_diagram (g : Geom) (fill : Illuminate.Fill) (stroke : Illuminate.Stroke)
    (textColor : Illuminate.Color) (gradient : Option Illuminate.Gradient := none)
    (textAnchor : Sty.TextAnchor := .start) (bold : Bool := false) (italic : Bool := false)
    (baselineShift : Float := text_baseline_shift) :
    Illuminate.Diagram Illuminate.SVG :=
  -- Illuminate reads gradient coordinates in the frame of the enclosing transform, so shapes
  -- drawn inside one (circle, ellipse, arc) get the gradient mapped by `toLocal`.
  let fillIn (toLocal : Illuminate.Vec2 → Illuminate.Vec2) : Illuminate.Fill :=
    match gradient with
    | some (.linear x1 y1 x2 y2 stops spread) =>
      let a := toLocal ⟨x1, y1⟩
      let b := toLocal ⟨x2, y2⟩
      .resolved (.gradient (.linear a.x a.y b.x b.y stops spread))
    | some gr => .resolved (.gradient gr)
    | none => fill
  let fill := fillIn id
  let path (cmds : Array Illuminate.PathCmd) : Illuminate.Diagram Illuminate.SVG :=
    .prim (.path ⟨cmds⟩ fill stroke)
  let poly (pts : Array Vec2) (closed : Bool) : Array Illuminate.PathCmd :=
    let cs := pts.mapIdx fun i p =>
      if i == 0 then Illuminate.PathCmd.moveTo (to_ivec p) else .lineTo (to_ivec p)
    if closed then cs.push .closePath else cs
  let start (bpts : Array Vec2) : Array Illuminate.PathCmd :=
    match bpts[0]? with | some p => #[.moveTo (to_ivec p)] | none => #[]
  -- quadratic segments are drawn as cubic ones (degree elevation)
  let qcurve (bpts : Array Vec2) (segs : Array (Vec2 × Vec2 × Vec2)) :=
    start bpts ++ segs.map fun (m, q, p) =>
      let m := to_ivec m
      let q := to_ivec q
      let p := to_ivec p
      Illuminate.PathCmd.curveTo (m + (2 / 3 : Float) • (q - m)) (p + (2 / 3 : Float) • (q - p)) p
  let ccurve (bpts : Array Vec2) (segs : Array (Vec2 × Vec2 × Vec2 × Vec2)) :=
    start bpts ++ segs.map fun (_, c₁, c₂, p) =>
      Illuminate.PathCmd.curveTo (to_ivec c₁) (to_ivec c₂) (to_ivec p)
  match g with
  | .line a b => .prim (.path (Illuminate.PathData.line (to_ivec a) (to_ivec b)) .none stroke)
  | .circle r c =>
    .transform (Illuminate.Matrix.translate c.x c.y)
      (.prim (.path (Illuminate.PathData.circle r) (fillIn (· - to_ivec c)) stroke))
  | .ellipse rx ry c θ =>
    .transform (Illuminate.Matrix.translate c.x c.y * Illuminate.Matrix.rotate θ)
      (.prim (.path (Illuminate.PathData.ellipse rx ry)
        (fillIn fun p => irotate (p - to_ivec c) (-θ)) stroke))
  | .rect h w c θ => path (poly (rect_corners h w c θ) true)
  | .polyline pts => .prim (.path ⟨poly pts false⟩ .none stroke)
  | .polygon pts => path (poly pts true)
  | .path d => .prim (.path (parse_path d) fill stroke)
  | .text p s size θ ff =>
    -- The font size is in points, as Vizagrams.jl writes it (`font-size: 10pt`): 4/3 of
    -- `size` in diagram units. Illuminate centers text vertically on its position
    -- (`dominant-baseline: central`), so the text is shifted up by `baselineShift` ems (in
    -- its own frame) to put `p` on the baseline; `to_svg` uses the alphabetic baseline and no
    -- shift instead.
    let px := 4 / 3 * size
    let anchor : Illuminate.TextAnchor := match textAnchor with
      | .start => .start
      | .middle => .middle
      | .end => .end
    .transform (Illuminate.Matrix.translate p.x p.y * Illuminate.Matrix.rotate θ *
        Illuminate.Matrix.translate 0 (baselineShift * px))
      (.prim (.text s
        { fontFamily := ff, fontSize := px, bold, italic, anchor, color := textColor }))
  | .arc rx ry c rot i f =>
    -- Built unrotated around the origin, then rotated and translated: Illuminate's
    -- `arcTo` rotation parameter is not used (its units are inconsistent upstream).
    let d := mod_2π (f - i)
    let p0 : Illuminate.Vec2 := ⟨rx * Float.cos i, ry * Float.sin i⟩
    let p1 : Illuminate.Vec2 := ⟨rx * Float.cos f, ry * Float.sin f⟩
    .transform (Illuminate.Matrix.translate c.x c.y * Illuminate.Matrix.rotate rot)
      (.prim (.path ⟨#[.moveTo p0, .arcTo rx ry 0 (d > π) true p1]⟩
        (fillIn fun p => irotate (p - to_ivec c) (-rot)) stroke))
  | .qbezier bpts cpts => path (qcurve bpts (qbezier_segments bpts cpts))
  | .cbezier bpts cpts => path (ccurve bpts (cbezier_segments bpts cpts))
  | .qbezier_polygon bpts cpts => path (qcurve bpts (qbezier_segments bpts cpts true) |>.push .closePath)
  | .cbezier_polygon bpts cpts => path (ccurve bpts (cbezier_segments bpts cpts true) |>.push .closePath)
  | .regular_polygon n c r θ => path (poly (regular_polygon_vertices n c r θ) true)
  | .square l c θ => path (poly (rect_corners l l c θ) true)
  | .slice rM rm c ang θ =>
    -- outer arc counter-clockwise, then the inner one back (or the center for a pie slice)
    let ang := slice_angle ang
    let pt (r α : Float) := to_ivec (slice_point c r α)
    let large := ang > π
    let back := if rm > 0 then #[.lineTo (pt rm (θ + ang)), .arcTo rm rm 0 large false (pt rm θ)]
      else #[.lineTo (to_ivec c)]
    path (#[.moveTo (pt rM θ), .arcTo rM rM 0 large true (pt rM (θ + ang))] ++ back ++
      #[.closePath])
  | .linear_gradient .. => .empty

/-- Balanced composition: keeps painting order (left before right) and bounds the
recursion depth for large diagrams. -/
partial def compose_all (ds : Array (Illuminate.Diagram Illuminate.SVG)) (lo hi : Nat) :
    Illuminate.Diagram Illuminate.SVG :=
  if hi ≤ lo then .empty
  else if hi = lo + 1 then ds[lo]!
  else
    let mid := (lo + hi) / 2
    .compose (compose_all ds lo mid) (compose_all ds mid hi)

/--
The style a primitive is drawn with when its own style leaves an attribute unset, as in the
SVG backend of Vizagrams.jl (`primtosvg`):

- open curves (`line`, `polyline`, `qbezier`, `cbezier`, `arc`): a black stroke and no fill;
- everything else: a black fill and no stroke (the SVG default, which Vizagrams.jl relies on
  for closed shapes).

Vizagrams.jl fills `Slice` blue and leaves `CBezierPolygon` unfilled; here both are filled
black like the other closed shapes (see `DEVIATIONS.md`).
-/
def default_style : Geom → Style
  | .line .. | .polyline _ | .qbezier .. | .cbezier .. | .arc .. =>
    { stroke_color := some (.rgb 0 0 0) }
  | _ => { fill_color := some (.rgb 0 0 0) }

/-- A primitive as an Illuminate diagram, with Vizagrams' envelope; `unitsPerPx` converts
pixel stroke widths and `gradients` gives the gradients of the diagram by id. The
primitive's style is completed with `default_style`.

`fill_opacity` and `stroke_opacity` multiply the alpha of the fill and stroke colors (and of
a gradient's stops). `opacity` fades the primitive as a whole, as the CSS `opacity` of an SVG
element: it is drawn in a group of that opacity (Illuminate's `cellophane`), so where the
stroke covers the fill, the fill does not show through. -/
def prim_to_diagram (unitsPerPx : Float) (p₀ : Prim)
    (gradients : Std.HashMap String Illuminate.Gradient := {})
    (baselineShift : Float := text_baseline_shift) :
    Illuminate.Diagram Illuminate.SVG :=
  let p : Prim := { p₀ with style := default_style p₀.geom ++ p₀.style }
  let fillOpacity := p.style.fill_opacity.getD 1
  let strokeOpacity := p.style.stroke_opacity.getD 1
  let fill : Illuminate.Fill := match p.style.fill_color with
    | some c => .solid { color := to_icolor c fillOpacity }
    | none => .none
  let w : Float := match p.style.stroke_width with
    | some (.abs u) => u
    | some (.px n) => n * unitsPerPx
    | none => unitsPerPx
  let stroke : Illuminate.Stroke := match p.style.stroke_color with
    | some c => { color := to_icolor c strokeOpacity, width := w, dash := to_idash p.style.stroke_dash,
                  lineJoin := to_ijoin p.style.stroke_linejoin }
    | none => { width := 0 }
  let textColor :=
    (p.style.fill_color.map (to_icolor · fillOpacity)).getD
      { Illuminate.Color.black with a := fillOpacity }
  -- Use Vizagrams' exact envelope (plus half the stroke width): Illuminate's envelopes of
  -- paths are only exact in the axis directions and always contain the origin.
  -- (Vizagrams has no envelope for raw SVG `path` strings, so Illuminate's is kept there.)
  let halfStroke := if p.style.stroke_color.isSome then w / 2 else 0
  let gradient := (p.style.fill_gradient.bind gradients.get?).map
    fun gr => if fillOpacity < 1 then fade_gradient fillOpacity gr else gr
  let d := geom_to_diagram p.geom fill stroke textColor gradient
    (p.style.text_anchor.getD .start) (p.style.font_weight == some .bold)
    (p.style.font_style == some .italic) baselineShift
  let d := match p.style.opacity with
    | some α => .cellophane α d
    | none => d
  match p.geom with
  | .path _ | .linear_gradient .. => d
  | _ => .withEnv (.nonempty fun v => Envelope.envelope_prim p ![v.x, v.y] + halfStroke) d

/-- The width in diagram units that corresponds to the nominal display width. -/
private def display_width (ps : Array Prim) (fr : Option Frame) : Float :=
  match fr with
  | some f => f.width
  | none =>
    let bb := Envelope.bounding_box_prims ps
    let w := max (bb.upper 0 - bb.lower 0) (bb.upper 1 - bb.lower 1)
    if w > 0 then w else 1

/--
**to_diagram**: Translate an array of primitives (drawn in order) to an Illuminate diagram.
With a frame, the diagram is clipped to it and its extent is the frame.
-/
def to_diagram (ps : Array Prim) (fr : Option Frame := none)
    (baselineShift : Float := text_baseline_shift) :
    Illuminate.Diagram Illuminate.SVG :=
  let unitsPerPx := display_width ps fr / nominal_width_px
  -- the gradients by id; with repeated ids the first one is used, as `url(#id)` in SVG
  let gradients := ps.foldl (init := ({} : Std.HashMap String Illuminate.Gradient)) fun m p =>
    match p.geom, gradient_of p.geom with
    | .linear_gradient id .., some gr => if m.contains id then m else m.insert id gr
    | _, _ => m
  let ds := ps.map (prim_to_diagram unitsPerPx · gradients baselineShift)
  let d := compose_all ds 0 ds.size
  match fr with
  | none => d
  | some f =>
    let lo : Illuminate.Vec2 := ⟨f.xmin, f.ymin⟩
    let hi : Illuminate.Vec2 := ⟨f.xmin + f.width, f.ymin + f.height⟩
    let box : Illuminate.PathData :=
      ⟨#[.moveTo lo, .lineTo ⟨hi.x, lo.y⟩, .lineTo hi, .lineTo ⟨lo.x, hi.y⟩, .closePath]⟩
    .withEnv (Illuminate.Envelope.ofBounds lo hi) (.clip box d)

/-!
### Drawing
-/

/-- Render an array of primitives (fitted to the content, or inside a frame).
Use as `#diagram draw_svg ps`. -/
def draw_svg (a : Array Prim) (fr : Option Frame := none) : Illuminate.Diagram Illuminate.SVG :=
  to_diagram a fr

/--
**draw**: Render a diagram tree, fitted to its content or inside a frame.

```lean
#diagram draw myDiagram
#diagram draw myDiagram { xmin := -5, ymin := -5, width := 10, height := 10 }
```
-/
def draw (t : 𝕋 GraphicalMark.Mark) (fr : Option Frame := none) :
    Illuminate.Diagram Illuminate.SVG :=
  draw_svg (flat t) fr

/-- **draw₁**: Render a diagram fitted to its content (same as `draw t`). -/
def draw₁ (t : 𝕋 GraphicalMark.Mark) : Illuminate.Diagram Illuminate.SVG :=
  draw t

/-- **to_svg**: The SVG document of a diagram, as a string.

Text is written on its baseline, as Vizagrams.jl writes it: Illuminate's
`dominant-baseline="central"` is replaced by `"alphabetic"`, and the text is not shifted. So
the text sits on its baseline whatever font the viewer uses (the `#diagram` preview of `draw`
keeps Illuminate's central baseline, shifted by `text_baseline_shift`, which is exact for
Helvetica only). -/
def to_svg (t : 𝕋 GraphicalMark.Mark) (fr : Option Frame := none) (padding : Float := 0) :
    String :=
  let svg := (to_diagram (flat t) fr (baselineShift := 0)).renderDiagram padding
  svg.replace "dominant-baseline=\"central\"" "dominant-baseline=\"alphabetic\""

/-- **save_svg**: Write the SVG document of a diagram to `path`. -/
def save_svg (path : System.FilePath) (t : 𝕋 GraphicalMark.Mark) (fr : Option Frame := none)
    (padding : Float := 0) : IO Unit :=
  IO.FS.writeFile path (to_svg t fr padding)

/-!
### Primitive Constructors

Convenience functions for creating common geometric primitives with sensible defaults.
These provide an ergonomic API for building diagrams without manually constructing
`Prim` structures.
-/

/--
Create a circle primitive.

**Parameters:**
- `r`: Radius (default: 1)
- `c`: Center position as `Vec2` (default: origin)
- `st`: Style (default: black fill)
-/
def new_circle (r : Float := 1) (c : Vec2 := ![0,0])
    (st : Style := {fill_color := Color.rgb 0 0 0}) : Prim :=
  let rc := Geom.circle r c
  {geom := rc, style := st}

/--
Create a polygon primitive from an array of vertices.

**Parameters:**
- `pts`: Array of vertices as `Vec2`
- `st`: Style (default: black fill)
-/
def new_polygon (pts : Array (Vec2)) (st : Style := {fill_color := Color.rgb 0 0 0}) : Prim :=
  let p := Geom.polygon pts
  {geom := p , style := st}

/--
Create a line segment primitive.

**Parameters:**
- `l₁`: Start point as `Vec2`
- `l₂`: End point as `Vec2`
- `st`: Style (default: black stroke)
-/
def new_line ( l₁ l₂  : Vec2 ) ( st : Style := {stroke_color := Color.rgb 0 0 0} ): Prim :=
  let line := Geom.line l₁ l₂
  {geom := line , style := st}

/--
Create a text primitive.

**Parameters:**
- `content`: The text string to display
- `pos`: Position as `Vec2` (default: origin)
- `size`: Font size (default: 1)
- `st`: Style (default: black fill)
-/
def new_text (content : String) (pos : Vec2 := ![0,0]) (size : Float := 1)
    (st : Style := {fill_color := Color.rgb 0 0 0}) : Prim :=
  let text := Geom.text pos content size
  {geom := text , style := st}

/--
Create a quadratic Bézier curve primitive.

**Parameters:**
- `m`: Start point (move-to position)
- `q`: Control point and end point as `Vec2 × Vec2`
- `st`: Style (default: empty)
-/
def new_qbezier (m : Vec2) (q : Vec2 × Vec2) (st : Style := {}) : Prim :=
  let bezier := Geom.qbezier #[m, q.2] #[q.1]
  {geom := bezier , style := st}

end VizBackend
