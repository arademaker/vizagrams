# Numeric references from Vizagrams.jl

`reference.jl` runs Vizagrams.jl on a grid of inputs and writes Lean files of `#guard`s that
compare the Lean functions with its results:

- `Ticks.lean`: `Ticks.wilk_ext` and `Ticks.generate_tick_labels` (Extended Wilkinson).
- `Scales.lean`: the scales of `Vizagrams/Scales.lean` (`Linear`, `LinearColor`,
  `Categorical*`, `histrange`, `BinScale`). Colors are compared as `#RRGGBB` strings.

- `Encodings.lean` (from `encodings.jl`): the inference of `Vizagrams/Encoding.lean`
  (`infer_datatype`, `infer_xy_axis_domain_q`, `infer_scale` on each channel, and
  `infer_encodings_data` with given domains, codomains, data types and scale types). The
  environment also needs StructArrays.jl (and Colors.jl, as for `reference.jl`).
- `CSV.lean` (from `csv.jl`, with CSV.jl): `DataTable.ofCSV` on CSV texts covering type
  inference, quoting, missing values, line ends and column names. Like the rest of the
  `DataTable` tests, it imports only `DataTable` (`CSVHelpers.lean`).

The generated files are committed, so `lake build` checks them without Julia. `Helpers.lean`
holds the comparison functions, with a relative tolerance of 1e-9. Inputs where the port
differs on purpose are left out of the grid, with a comment in `reference.jl`. They are
tested in `Test/Validation/` and listed in `DEVIATIONS.md`.

Current references: **Julia 1.13.4, Vizagrams.jl 0.2.16 (commit `1d9923a`)**.

To regenerate them after changing the grid or updating Vizagrams.jl, set up a Julia
environment with Vizagrams.jl as in [Test/Golden/README.md](../Golden/README.md), then run:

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
