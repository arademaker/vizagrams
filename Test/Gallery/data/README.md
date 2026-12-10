# Data of the gallery

The data files read by the gallery examples in `Test/Gallery/` (with `include_str`, when they
are compiled).

- `nightingale1.csv`, `nightingale2.csv`: `docs/src/assets/` of Vizagrams.jl (commit
  1d9923a, MIT license), as they are. Florence Nightingale's data on the causes of mortality
  in the army in the East, 1854–1856.
- `penguins.csv`: the Palmer Penguins dataset, `inst/extdata/penguins.csv` of
  https://github.com/allisonhorst/palmerpenguins (CC0 1.0), the data that Julia's
  `PalmerPenguins.load()` reads. The rows with a missing value (`NA`) are left out, as by the
  gallery's `dropmissing(df)`: 333 of the 344 rows remain. Horst AM, Hill AP, Gorman KB
  (2020). palmerpenguins: Palmer Archipelago (Antarctica) penguin data. Data originally
  published in Gorman KB, Williams TD, Fraser WR (2014), PLoS ONE 9(3):e90081.
