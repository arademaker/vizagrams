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
- `Minard.troops.csv`, `Minard.temp.csv`, `Minard.cities.csv`: the data of Minard's 1869 chart
  of Napoleon's march on Russia (troops, temperatures and cities), as the gallery reads them
  with `RDatasets.dataset("HistData", …)`: the tables of the R package HistData (Michael
  Friendly), from `data/HistData/` of https://github.com/JuliaStats/RDatasets.jl.
  `Minard.temp` and `Minard.cities` are its CSV files, uncompressed; `Minard.troops` is
  stored there only as an R data file, written out as CSV with R's `write.csv`.
- `oecd.csv`: `docs/src/assets/oecd.csv` of Vizagrams.jl (commit 1d9923a), as it is: the OECD
  Better Life Index (https://stats.oecd.org/Index.aspx?DataSetCode=BLI), © OECD, which the
  OECD publishes for reuse with attribution.
