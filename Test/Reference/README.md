# Numeric references from Vizagrams.jl

`reference.jl` runs Vizagrams.jl on a grid of inputs and writes Lean files of `#guard`s that
compare the Lean functions with its results:

- `Ticks.lean`: `Ticks.wilk_ext` and `Ticks.generate_tick_labels` (Extended Wilkinson).
- `Scales.lean`: the scales of `Vizagrams/Scales.lean` (`Linear`, `LinearColor`,
  `Categorical*`, `histrange`, `BinScale`). Colors are compared as `#RRGGBB` strings.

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

Then update the versions in the header of `reference.jl` and in this file, run `lake build`,
and review the diff of the generated files.
