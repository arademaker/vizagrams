# Numeric references from Vizagrams.jl

`reference.jl` runs Vizagrams.jl on a grid of inputs and writes Lean files of `#guard`s that
compare the Lean functions with its results:

- `Ticks.lean`: `Ticks.wilk_ext` and `Ticks.generate_tick_labels` (Extended Wilkinson).
- `Scales.lean`: the scales of `Vizagrams/Scales.lean` (`Linear`, `LinearColor`,
  `Categorical*`, `histrange`, `BinScale`). Colors are compared as `#RRGGBB` strings.

- `Encodings.lean` (from `encodings.jl`): the inference of `Vizagrams/Encoding.lean`
  (`infer_datatype`, `infer_xy_axis_domain_q`, `infer_scale` on each channel, also in polar
  coordinates for `r`, `angle` and `color`, and `infer_encodings_data` with given domains,
  codomains, data types and scale types). The
  environment also needs StructArrays.jl (and Colors.jl, as for `reference.jl`).
- `Showoff.lean` (from `showoff.jl`): the tick labels of `Showoff.showoff` (Showoff.jl,
  through Vizagrams.jl) for the ticks Vizagrams.jl chooses and for hand-picked and random
  arrays, in every notation, and the digits of `writefixed` and `writeexp` (Julia's
  `Ryu.writefixed` and `Ryu.writeexp`). Labels are compared as exact strings.
- `Align.lean` (from `align.jl`): the translations of the alignment functions of
  `Vizagrams/Align.lean` for every pair of a set of diagrams (shapes, arrows, a text mark,
  the empty diagram), and the bounding boxes of these diagrams, which check the arrow heads.
  Pairs with text are compared with an absolute tolerance of 0.3, since the text is measured
  with other font files than Julia's.
- `Hist.lean` (from `hist.jl`): `bin_edges`, `bindata` and `countbin` on a set of arrays and
  numbers of bins, and the heights, widths, bounding boxes and fills of the bars of `Hist`
  marks (in reverse, as for `TreeManipulation.lean`).
- `Area.lean` (from `area.jl`): the primitives of `Area` marks, a polygon and a line: their
  points, fills, fill opacities, strokes and stroke widths.
- `Trail.lean` (from `trail.jl`): the vertices of the polygons of `Trail` marks (segments
  joined where they cross, where they cross once extended, and not joined), and
  `Trail.intersects` on pairs of segments.
- `BoxPlot.lean` (from `boxplot.jl`, with Statistics.jl): `quantile` on a set of arrays and
  probabilities, and the bounding boxes, fills, strokes and stroke widths of the primitives
  of `BoxPlot` marks.
- `Face.lean` (from `face.jl`): the bounding boxes, fills, strokes, opacities and stroke
  widths of the primitives of `Face` marks.
- `Pizza.lean` (from `pizza.jl`): the bounding boxes, fills, strokes, stroke widths and line
  joins of the slices of `Pizza` marks. The bounding boxes of annular slices are not compared,
  since Julia's envelope of a slice includes its center (DEVIATIONS.md, "Slice envelope uses
  the four corners").
- `TreeManipulation.lean` (from `treemanipulation.jl`, with StructArrays.jl): the guides
  that `getmark` finds in the specification of a small scatter plot, the circles that
  `getmarkpath` finds in its graphic (in reverse, since `∑` sums the rows in the other
  order), and the bounding boxes of the diagrams given by `replacemark`, `insertgs`,
  `applytomark`, `modifymark` and `getmarkpath` on `T(1, 1) * Frame() + Circle()`, and the
  transformations of `getmarkpath(M, d, G)` on a tree with nested ones.
- `QuickPlot.lean` (from `quickplot.jl`, with StructArrays.jl): the fields, levels of
  measurement and scaled values of plots whose channels are columns of the data, columns of
  values, ranges and functions of the rows (the cases of Vizagrams.jl's
  `test/encoding/test_quickplot.jl`, with fixed data).
- `CSV.lean` (from `csv.jl`, with CSV.jl): `DataTable.ofCSV` on CSV texts covering type
  inference, quoting, missing values, line ends and column names. Like the rest of the
  `DataTable` tests, it imports only `DataTable` (`CSVHelpers.lean`).

The generated files are committed, so `lake build` checks them without Julia. `Helpers.lean`
holds the comparison functions, with a relative tolerance of 1e-9. Inputs where the port
differs on purpose are left out of the grid, with a comment in `reference.jl`. They are
tested in `Test/Validation/` and listed in `DEVIATIONS.md`.

Current references: **Julia 1.13.4, Vizagrams.jl 0.2.16 (commit `1d9923a`)**.

To regenerate them after changing the grid or updating Vizagrams.jl, set up a Julia
environment with Vizagrams.jl as in [docs/Golden/README.md](../../docs/Golden/README.md), then run:

```
julia --project=<env> Test/Reference/reference.jl
```

The environment also needs ColorSchemes.jl and Colors.jl (`Pkg.add(["ColorSchemes",
"Colors"])`). The color schemes themselves are not a test: `colorschemes.jl` writes the
library file `Vizagrams/ColorSchemes.lean` from ColorSchemes.jl (currently 3.32.0, with
Colors.jl 0.13.4), with the provenance and license of each scheme. Run it the same way when the schemes change.

`csv.jl` only needs CSV.jl (currently 1.3.0): `julia --project=<env> -e 'using Pkg;
Pkg.add("CSV")'`, then `julia --project=<env> Test/Reference/csv.jl`.

Then update the versions in the header of `reference.jl` and in this file, run `lake build`,
and review the diff of the generated files.
