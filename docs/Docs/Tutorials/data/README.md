# Data of the tutorials

The data files read by the tutorial pages in `docs/Docs/Tutorials/` (with `include_str`, when
they are compiled), and by the tutorials still in `Test/Tutorials/`.

- `cars.csv`: the `cars` dataset as VegaDatasets.jl gives it to the tutorials of Vizagrams.jl
  (`dataset("cars")`), `data/cars.json` of https://github.com/vega/vega-datasets (commit
  f10342f, identical to the copy in VegaDatasets.jl), written as CSV, without the 14 rows with
  a missing value, as by the tutorials' `dropmissing(df)`: 392 of the 406 cars remain. The
  data comes from the StatLib Datasets Archive (http://lib.stat.cmu.edu/datasets/), where it
  was distributed in 1982 for educational and scientific purposes; vega-datasets is under the
  BSD-3-Clause license.
- `admissions.csv`: the random data of section 3 of tutorial 7, drawn by the tutorial's own
  Julia code (`Random.seed!(4)`, then `toefl = 10randn(100) .+ 300`,
  `rating = 10randn(100) .+ 100`, `score = 5rand(100) .+ 5`, `accept = rand([0,0,1],100)`),
  with every number written out in full by `repr`.
