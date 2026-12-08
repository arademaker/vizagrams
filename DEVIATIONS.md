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

### Gradients are filled by a typed style field (deliberate)
- **Julia:** a shape uses a gradient with the style `:fill => "url(#id)"`, a free SVG string,
  so a fill color and a gradient are the same `:fill` key.
- **Lean:** `Style` is typed, so the gradient goes in its own field, `fill_gradient := some id`.
  `++` treats `fill_color` and `fill_gradient` as one attribute: a style that sets either
  replaces both of the other style's. When the id names no gradient of the diagram, the
  backend uses `fill_color` (SVG would draw no fill).
- **Where:** `Vizagrams/Style.lean`, `Vizagrams/VizBackend.lean`, `to_diagram`.

### Opacity is typed style fields and a color component (deliberate)
- **Julia:** opacity is given with the free style keys `:opacity`, `:fillOpacity` and
  `:strokeOpacity`, and a color with alpha is an SVG string such as `"#FF000080"`. The SVG
  backend writes them as CSS on each primitive.
- **Lean:** `Style` has the fields `opacity`, `fill_opacity` and `stroke_opacity`, merged by
  `++` like the other attributes (the right-hand one wins; they do not multiply, as in
  Julia's dictionary merge), and `Color` has an alpha component `a` (default `1`).
  `fill_opacity` and `stroke_opacity` multiply the alpha of the fill and stroke colors.
  `opacity` fades the whole primitive, as CSS `opacity` on an SVG element: the primitive is
  drawn in an Illuminate `cellophane` group, so where the stroke covers the fill, the fill
  does not show through. Golden cases `opacity_stroke_fill`, `opacity_nested`,
  `fill_stroke_opacity`, `frame_fill_opacity_0` and `fill_rgba` check this against Julia
  (each fails if its opacity is dropped). `opacity_thesis` is Code 5.5 of the thesis; its
  rectangle at opacity 0.1 is too faint for the comparison's tolerance, so that case checks
  only the circle and the square.
- **Where:** `Vizagrams/Style.lean`, `Vizagrams/VizBackend.lean` (`prim_to_diagram`).

### Gradient points are in diagram units (deliberate)
- **Julia:** emits `<linearGradient>` without `gradientUnits`, so SVG reads the points in
  `objectBoundingBox` units (fractions of the filled shape's box), yet `act` moves them with
  the diagram's transformations.
- **Lean:** the points are in diagram units (`gradientUnits="userSpaceOnUse"`). Only then is
  moving them under G meaningful: scaling a diagram scales its gradients with it. The default
  gradient from `(0, 0)` to `(1, 0)` therefore spans one unit, not the whole shape.
- **Where:** `Vizagrams/VizBackend.lean`, `gradient_of`.

### Repeated gradient ids use the first gradient (limitation, shared with Julia)
As with `url(#id)` in SVG, all shapes with `fill_gradient := some id` use the first gradient
with that id. Two transformed copies of a mark that holds gradient `"g"` are both filled with
the first copy's gradient, so the second copy's points are ignored. Give each copy its own id.

### Gradients have no envelope (shared with Julia)
- **Julia:** `envelope` of a `LinearGradient` is `nothing`, and `fmax` skips it.
- **Lean:** `envelope` returns `-∞` (neutral for `max`), and `Geom.has_extent` lets
  `bounding_box_prims`, `bounding_box_group`, `envelope_array` and the `envelope_position`
  functions skip gradients. A lone gradient counts as an empty diagram: its bounding box is
  the point at the origin, and stacking next to it moves nothing (see "Layout").
- **Where:** `Vizagrams/Envelope.lean`.

### Gradient offsets and colors of different lengths (deliberate)
- **Julia:** the constructor asserts the same length.
- **Lean:** they are paired in order and the extra ones are dropped, as for Bézier curves.
- **Where:** `Vizagrams/VizBackend.lean`, `gradient_of`.

## Graphical marks (thesis §4.2–4.3)

### Universe levels of marks (deliberate, Lean-specific)
`Mark` packs a type with its `MarkInterface` instance, so it lives one universe up. `𝕋 Mark`
values of different universes are combined with `ulift` (`Vizagrams/Mark.lean`). Nothing in
the thesis corresponds to this.

## Layout

### Stacking with a gap (deliberate, Lean-specific)
- **Julia:** `a → b` has no gap. A gap is given by moving `b`, `a → (T(0.5, 0), b)`.
- **Lean:** `a →[g] b` (and `←`, `↑`, `↓`) adds the gap `g` along the direction. When either
  side is empty (no primitive with extent: `NilD`, or only gradients), nothing is moved and
  the gap is not added. This is Julia's `beside`, which returns `a + b` when an envelope is
  `nothing`.
- **Where:** `Vizagrams/Envelope.lean` (`envelope_array?`, `envelope_position*`). Tests:
  `Test/Validation/Envelope.lean`, golden cases `beside_empty_*`.

## Rendering

### Illuminate instead of SVG strings (deliberate)
- **Julia:** writes SVG strings directly.
- **Lean:** translates primitives to `Illuminate.Diagram SVG` (decision B1, #26), which gives
  `#diagram` previews in the infoview.
- **Where:** `Vizagrams/VizBackend.lean`.

### Default style of Slice and CBezierPolygon (deliberate)
- **Julia:** a primitive's unset attributes come from a per-type default in `primtosvg`.
  Open curves (`Line`, `QBezier`, `CBezier`, `Arc`) get a black stroke and no fill, and the
  other shapes get SVG's default, a black fill. Two exceptions have no stated reason: `Slice`
  is filled blue with a black stroke, and `CBezierPolygon` gets no fill and a black stroke,
  while `QBezierPolygon` is filled black.
- **Lean:** `default_style` follows Julia, except that `slice` and `cbezier_polygon` are
  closed shapes and get the same default as the others: a black fill and no stroke.
- **Where:** `Vizagrams/VizBackend.lean`, `default_style`. Tests: the default-style `#guard`s
  in `Test/Validation/VizBackend.lean`.

### Default style of path strings (deliberate, Lean-specific)
Julia has no raw path primitive. A `Geom.path d` string gets SVG's default, a black fill,
even when the path is open.

### Pixel stroke widths are approximate (limitation)
`StyleSize.px` is converted to diagram units assuming the drawing is shown 400 pixels wide
(`nominal_width_px`), because Illuminate has no pixel-based stroke width.

### Text position is approximately the baseline (limitation)
Illuminate centers text vertically on its anchor. The backend shifts the text up by 0.3 of
the font size so that `pos` is close to the baseline start, as in Julia.

### Text cannot be filled with a gradient (limitation)
Illuminate's text color is a plain color, so text with `fill_gradient` is drawn with its
`fill_color` (black by default). SVG would fill the glyphs with the gradient.

## Scales and ticks (thesis §4.7)

### Tick steps use a correctly rounded power of ten (deliberate)
- **Julia:** the Extended Wilkinson step is `j * q * 10.0^z`. Julia's `^` is not always
  correctly rounded (Julia 1.13: `10.0^-7.0 == 1.0000000000000001e-7`, and likewise for `-2`),
  so `lmin` can miss being an exact multiple of the step. Then the candidate loses its
  simplicity bonus and other labels win. For `(1e-6, 3e-6)` with 10 ticks, Vizagrams.jl
  chooses steps of 2.5e-7.
- **Lean:** `Float.pow` (C's `pow`) is correctly rounded, so the labels are 1.0, 1.2, …, 3.0
  (× 1e-6), as in exact arithmetic. This depends on the Julia version, not on the thesis or
  Vizagrams.jl, so the Lean port does not reproduce it.
- **Where:** `Vizagrams/Ticks.lean`, `wilk_ext`. Tests: `Test/Validation/Ticks.lean`. The
  case is left out of the generated references (`Test/Reference/reference.jl`).

### Exact remainder in the simplicity score (deliberate, Lean-specific)
Julia tests `abs(lmin % lstep) ≈ 0`, which with the default tolerances means an exact zero
remainder. Lean has no floating-point remainder, so `rem_is_zero` decides it exactly with
integer arithmetic on the mantissas and exponents.

### Scales are split by type (deliberate, Lean-specific)
Julia has one `Linear` and one `Categorical` whose codomain may be numbers, a color scheme
name or a pair of colors, dispatching at run time. Lean has one structure per case:
`Linear` and `LinearColor` (with `LinearColor.between` for two colors), `Categorical`,
`CategoricalTo` (any codomain array) and `CategoricalColor` (with `.between`). Color schemes
are values (`Scales.hawaii`, …) instead of symbols; `color_scheme? name` looks one up by
name. Only the schemes Vizagrams.jl uses by default are included (`Vizagrams/ColorSchemes.lean`).

### Values outside a categorical domain give `none` (deliberate)
- **Julia:** a value missing from the domain gives `nothing` for numeric codomains and the
  transparent color `"#00000000"` for color codomains.
- **Lean:** all categorical scales return an `Option`, and `none` in both cases. Colors now
  have alpha (`Color.transparent`), but the scales still give `none`, so that the scaled data
  marks the value as missing, without an arbitrary stand-in value. A value outside a
  domain set by hand is not an error: fixing the domain is a way to show only some
  categories, and real missing values take the same path. The marks of #23 (`scatter`, …)
  must not draw a row whose scaled color is missing; otherwise the default style would fill
  it black, where Julia's point is invisible.
- **Where:** `Vizagrams/Scales.lean`. Tests: `Test/Reference/Scales.lean`.

### The inverse of a linear scale (deliberate, fixes a Julia bug)
- **Julia:** `inverse(scale::Linear, y)` swaps domain and codomain and then applies the
  forward formula with the swapped names, which gives back `scale(y)`: for
  `Linear(domain=(0,10), codomain=(0,100))`, `inverse(scale, 1.0) == 10.0`.
- **Lean:** `Linear.inverse` is the actual inverse (`0.1` in the example), i.e. the linear
  scale from the codomain to the domain.
- **Reported:** Vizagrams.jl#108.
- **Where:** `Vizagrams/Scales.lean`. The generated references use the closed-form inverse
  (`Test/Reference/reference.jl`).

## Encodings (thesis §4.7.1)

### Colors in the scaled data are `#RRGGBB` strings (deliberate)
- **Julia:** a color scale gives `RGB` values, stored as such in the scaled `StructArray`.
- **Lean:** the scaled data is a `DataTable`, like any other dataset (thesis §4.7.3,
  `Graphic Expression ∘ Scale(Data, Encodings)`), so graphic expressions can split and group
  it. A color is stored as its `#RRGGBB` string (`#RRGGBBAA` if it is not opaque), as in the
  thesis's Fig. 4.12, and read back
  with `DataTable.getColor?`. Interpolated colors are thus rounded to 8 bits (at most 1/510
  per channel), as in an SVG file.
- **Where:** `Vizagrams/Encoding.lean` (`Scale.apply`, `scaleData`).

### Missing values are left out of the inference (deliberate)
- **Julia:** `minimum` and `maximum` fail on a column with `missing`, so `infer_scale` fails.
- **Lean:** the level of measurement, domain and codomain are inferred from the non-missing
  values; a missing value stays missing in the scaled data.
- **Where:** `Vizagrams/Encoding.lean`. Tests: `Test/Validation/Encoding.lean`.

### `size` with a single category (deliberate)
- **Julia:** the codomain `range(3, 10, length = 1)` fails.
- **Lean:** the category gets size 6.5, the middle of the range 3 to 10, as the categorical
  scale puts a single category in the middle of its codomain (for `x`, the center of the
  frame).
- **Where:** `Vizagrams/Encoding.lean` (`linspace`).

### Booleans are nominal (deliberate)
- **Julia:** `infer_datatype` makes a `Bool` column quantitative: `false` is 0 and `true` is
  1, so on a 300-pixel `x` axis they land near the edges (17.6 and 282.4) under ticks
  0.0, 0.2, …, 1.0, and as colors they are the two ends of a gradient.
- **Lean:** a `Bool` column is nominal, two categories, as Bertin's levels of measurement
  (thesis §1.3.1) suggest for a yes/no variable: on the same axis `false` is at 75 and `true`
  at 225, and as colors they are the first two colors of a categorical palette. A boolean
  field can still be declared quantitative (`datatype := some .quantitative`) to get Julia's
  scale.
- **Where:** `Vizagrams/Encoding.lean` (`inferDatatype`). Tests:
  `Test/Validation/Encoding.lean`; the boolean column is left out of
  `Test/Reference/encodings.jl`.

### Encodings keep their order (deliberate)
- **Julia:** the encodings come out of a `Dict`, so the columns of the scaled data are in no
  particular order.
- **Lean:** `inferEncodings` and `scaleData` keep the order in which the channels are given,
  as in Fig. 4.12.
- **Where:** `Vizagrams/Encoding.lean`.

### What is not inferred yet (limitation)
- A field must be a column name. Julia also accepts a function, a vector or a range as the
  field (`x = row -> …`, `x = [1, 2, 3]`), and adds it as a column; in Lean, add the column
  to the table first (`DataTable.addColumn`).
- Only cartesian coordinates: the polar rows of `infer_domain` and `infer_codomain` (`r`,
  `angle`) wait for #24.
- No date columns (see "Data" and #54), so no `Date`/`DateTime` rows in `infer_datatype`.
- Julia's `scale_range` is the same as `scale_codomain`; Lean has only `codomain`.
- **Where:** `Vizagrams/Encoding.lean`.

## Data (thesis §4.7, §6.2)

### Own typed table behind a `Dataset` class (deliberate)
- **Julia:** data is anything implementing Tables.jl; Vizagrams.jl converts it to a
  `StructArray` and splits and sorts it with Query.jl (`@groupby`, `@orderby`).
- **Lean:** graphic expressions reach data only through the `Dataset` class (`rows`,
  `groupBy`, `orderBy`, `column?`). Its first instance is `DataTable`, a separate library with
  typed columns (`Int`, `Float`, `String`, `Bool`) and missing values as `none`. It imports
  nothing from Vizagrams.
- **Why:** the thesis keeps the dataset `D` abstract (Def. 4.7.1) and suggests going beyond
  dataframes (§6.2). Lean has no Tables.jl, and a class keeps other data sources possible.
- **Where:** `Vizagrams/Data.lean`, `DataTable/`. Tests: `Test/Validation/Data.lean`,
  `Test/Validation/DataTable.lean`.

### Rows are one-row tables (deliberate)
- **Julia:** `table_coalg` without a grouping column gives the rows as `NamedTuple`s, but
  with one gives the groups as `StructArray`s. So `expr` receives a different type depending
  on the coalgebra.
- **Lean:** `Dataset.rows` gives each row as a one-row dataset, so the coalgebra has the
  type `D → [D]` of Def. 4.7.1 in every case. A cell is read with `getD`/`getFloatD` at row
  `0`, as in the thesis's `rows[1, :color]`.
- **Where:** `Vizagrams/Data.lean`, `DataTable.rows`.

### No date columns (limitation)
- **Julia:** `infer_datatype` treats `Date` columns as ordinal and `DateTime` as nominal.
- **Lean:** columns are `Int`, `Float`, `String` or `Bool` only. Dates have to be stored as
  numbers or strings. Date and time columns are planned in #54.
- **Where:** `DataTable/Column.lean`.

### CSV reading (deliberate differences, and limitations)
- **Julia:** CSV.jl.
- **Lean:** `DataTable.ofCSV` follows CSV.jl's defaults: type inference (`Int`, then `Bool`
  with `true`/`True`/`TRUE`/`false`/`False`/`FALSE`, then `Float` with `NaN` and `Inf`, then
  `String`), quoting with quoted line breaks, `\n`/`\r\n`/`\r` line ends, missing values,
  and column names (`Column<j>`, `makeunique`). This is checked against CSV.jl 1.3.0 by
  `Test/Reference/CSV.lean`. It differs on purpose in two cases:
  - a record with too few or too many fields is an error. CSV.jl pads it with missing
    values or drops the extra fields, with a warning, which a pure function cannot give;
  - with no records, or in a column with only missing values, the column is a `String`
    column. CSV.jl gives a `Missing` column, a type the port does not have.
- **Limitation:** no options (delimiter, header row, missing strings, decimal mark, …), no
  delimiter detection, no dates. Listed in #51.
- **Where:** `DataTable/CSV.lean`. Tests: `Test/Reference/CSV.lean` (generated by
  `Test/Reference/csv.jl`), `Test/Validation/DataTable.lean`.

## Graphic expressions (thesis §4.7.2)

### `∑` combines the pieces in the order of the data (deliberate)
- **Julia:** `op_alg(op; init)` is `foldl((acc, s) -> op(s, acc), xs; init)`, which gives
  `c op (b op (a op init))` for `[a, b, c]`. So `∑(op = →)` places the last row leftmost, and
  with `+` the first row is drawn on top.
- **Lean:** `opAlg op init` gives `a op (b op (c op init))`: the order of the data, as the
  thesis writes `∑` ("reduce(+)", Fig. 4.13). It nests to the right like the stacking operators
  (`a → b → c`).
- **Where:** `Vizagrams/GraphicExpression.lean`. Tests: `Test/Validation/GraphicExpression.lean`.
  The golden cases `gexpr_*` give Julia the rows in reverse, so the pictures match.

### `∑` syntax (Lean-specific)
- **Julia:** `∑(expr; op, i, orderby, descend, init, group_all)` or `∑(; i = :c) do row … end`.
- **Lean:** `∑ (op := …) (i := "c") … expr`: the named arguments first, then `expr` as one
  argument (a name, a parenthesized term or a `fun`). Columns are strings, not symbols.
  Nesting, `Σ₂ ∘ Σ₁`, needs `open GraphicExpression`: the notation is scoped so that `∘` on
  functions keeps its own error messages in every other file.
- **Where:** `Vizagrams/GraphicExpression.lean` (the `∑` macro).

### No `mark + Σ` and no `▷` on graphic expressions (limitation)
- **Julia:** `mark + Σ` turns the mark into a graphic expression with
  `GraphicExpression(mark)`, which is `scatter(mark = mark)`: it needs encodings. `t ▷ Σ`
  overrides the style of each piece.
- **Lean:** not yet. `mark + Σ` waits for encodings (port plan 4e) and the scatter mark (6);
  `▷` waits for the style override on `𝕋 Mark`, which the port does not have yet.
- **Where:** `Vizagrams/GraphicExpression.lean`.

