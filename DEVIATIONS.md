# Deviations from the thesis and from Vizagrams.jl

The port follows Davi Barreira's thesis, *Data Visualization from a Category Theory
Perspective* (the thesis), as closely as possible. Vizagrams.jl is the reference
implementation, but Julia can be less precise than Lean, so the port departs from it when
that brings the code closer to the thesis.

Every departure from either source is listed here so that it can be discussed later. Each
entry states what differs, why, and where it is in the code.

Status: **deliberate** means chosen to fit the thesis better or to use what Lean offers.
**Limitation** means a known gap that should eventually be closed.

## Geometric primitives (thesis §4.1)

### Slice: covariant form with five points (deliberate)
- **Julia:** `CovSlice` has four points: center, outer start, outer end, inner start.
- **Lean:** `CovGeom.slice` adds a fifth point, the middle of the outer arc.
- **Why:** with Julia's four points, a reflected slice cannot be told apart from a rotated
  one, so ψ returns the complementary angle `2π - ang`. Primitives would then not be closed
  under G, which the thesis requires (Prop. 4.1.7), and the thesis's G includes reflections
  (`M(p)`, §4.1.4). The extra point fixes the orientation.
- **Where:** `Vizagrams/Geom.lean`, `ϕ`/`ψ` for `slice`. Test: the reflection case in
  `Test/Validation/Prim.lean`.

### Slice envelope uses the four corners (deliberate)
- **Julia:** in a direction outside the sector, the envelope is the maximum over the center
  and the two outer endpoints.
- **Lean:** the maximum over the two outer and the two inner endpoints.
- **Why:** the center does not belong to an annular slice (`rminor > 0`), so Julia's envelope
  can be too large. The Lean one is exact.
- **Where:** `Vizagrams/Envelope.lean`, `envelope`, case `slice`.

### Text envelope is an approximate box (limitation)
- **Julia:** measures the ink box with the font's metrics (FreeType), in points (4/3 of the
  font size in pixels).
- **Lean:** a box `0.6 · size` wide per character and `size` high, from the baseline start,
  rotated by θ. There are no font metrics in pure Lean.
- **Where:** `Vizagrams/Envelope.lean`, case `text`.

### Path strings have no envelope (limitation)
- **Julia:** has no raw path primitive.
- **Lean:** `Geom.path d` has envelope 0 in every direction. When rendered, it keeps
  Illuminate's envelope of the parsed path.
- **Where:** `Vizagrams/Envelope.lean`, case `path`; `Vizagrams/VizBackend.lean`,
  `prim_to_diagram`.

### Arc envelopes are sampled (limitation)
- **Julia:** for arcs it uses the full ellipse's envelope when the direction falls inside
  the arc's angular range, and the two endpoints otherwise.
- **Lean:** arcs are sampled at 64 points. Within the tests' tolerance this is exact enough,
  but it is still an approximation. Bézier envelopes are exact, as in Julia
  (`envelope_qsegment` / `envelope_csegment`).
- **Where:** `Vizagrams/Envelope.lean`, case `arc`.

### Bézier curves with missing points (deliberate)
- **Julia:** the constructors of `QBezier`, `CBezier`, `QBezierPolygon` and `CBezierPolygon`
  assert the number of control points.
- **Lean:** `Geom` constructors cannot check this, so a curve with missing points ends early:
  `qbezier_segments` / `cbezier_segments` keep the segments that have all their points.
  Rendering and the envelope never fail.
- **Where:** `Vizagrams/Geom.lean`.

### Circles under non-uniform scaling stay circles (limitation, shared with Julia)
- **Thesis:** G contains only translations, rotations, uniform scalings and reflections, so
  this never happens there.
- **Lean:** `Mat2Vec2` is a general affine map, so a non-uniform scaling or a shear can be
  applied. Circles, rects and slices then come back as the nearest shape of the same kind,
  not as the true image.

## Graphical marks (thesis §4.2–4.3)

### Universe levels of marks (deliberate, Lean-specific)
`Mark` packs a type with its `MarkInterface` instance, so it lives one universe up. `𝕋 Mark`
values of different universes are combined with `ulift` (`Vizagrams/Mark.lean`). Nothing in
the thesis corresponds to this.

## Rendering

### Illuminate instead of SVG strings (deliberate)
- **Julia:** writes SVG strings directly.
- **Lean:** translates primitives to `Illuminate.Diagram SVG` (decision B1, #26), which gives
  `#diagram` previews in the infoview.
- **Where:** `Vizagrams/VizBackend.lean`.

### Pixel stroke widths are approximate (limitation)
`StyleSize.px` is converted to diagram units assuming the drawing is shown 400 pixels wide
(`nominal_width_px`), because Illuminate has no pixel-based stroke width.

### Text position is approximately the baseline (limitation)
Illuminate centers text vertically on its anchor. The backend shifts the text up by 0.3 of
the font size so that `pos` is close to the baseline start, as in Julia.
