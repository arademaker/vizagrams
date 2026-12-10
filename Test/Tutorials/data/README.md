# Data of the tutorials

The data files read by the tutorials in `Test/Tutorials/` (with `include_str`, when they are
compiled).

- `cars.csv`: the `cars` dataset as VegaDatasets.jl gives it to the tutorials of Vizagrams.jl
  (`dataset("cars")`), `data/cars.json` of https://github.com/vega/vega-datasets (commit
  f10342f, identical to the copy in VegaDatasets.jl), written as CSV, without the 14 rows with
  a missing value, as by the tutorials' `dropmissing(df)`: 392 of the 406 cars remain. The
  data comes from the StatLib Datasets Archive (http://lib.stat.cmu.edu/datasets/), where it
  was distributed in 1982 for educational and scientific purposes; vega-datasets is under the
  BSD-3-Clause license.
