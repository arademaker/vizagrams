# Golden tests against Vizagrams.jl

These tests check that Vizagrams in Lean draws the same pictures as
[Vizagrams.jl](https://github.com/davibarreira/Vizagrams.jl), the reference implementation.

- `reference.jl` holds the diagrams in Julia, taken from the Vizagrams.jl README and from the
  tutorial "Basics of Diagram Drawing", plus checks of the default style (`default_*`), of
  stacking next to the empty diagram (`beside_empty_*`), of graphic expressions
  (`gexpr_*`), of opacity (`opacity_*`, `fill_stroke_opacity`, `frame_fill_opacity_0`,
  `fill_rgba`; `opacity_thesis` is Code 5.5 of the thesis without its text), of text
  (`text_*`, `textmark_*`), of arrows (`arrow_*`), of alignment (`align_corners`,
  `textmark_align_title`) and of guides (`frame_default`, `frame_styled`, `grid_lines`,
  `xaxis_*`, `yaxis_*`, `axes_plot`, `legend_*`). `yaxis_linear` and `axes_plot` are drawn
  in Lean with the `XAxis` and `YAxis` marks, the other axis cases with `inferxaxis` and
  `inferyaxis`.
- Cases with text (`text_*`, `textmark_*`, the axes and the legends) compare bounding boxes with a relative tolerance of 0.1%, since Lean uses
  Adobe's AFM metrics and Julia a Helvetica font file (see `DEVIATIONS.md`). Their pixels
  match when the renderer's Helvetica is the one both sides measured; CI installs
  `fonts-urw-base35` (Nimbus Sans) for this.
- Julia measures bold text with the regular font, so its boxes of `legend_colorbar` and
  `legend_categorical_size`, whose widest text is the bold title, are too narrow. For them
  the right edge of Lean's box may be larger (`BOLD_RIGHT_EDGE_CASES`).
- `legend_categorical` may differ in 2% of the pixels instead of 1% (`THRESHOLD_OVERRIDES`):
  it is mostly small text, whose placement depends on the font metrics, and Linux renders it
  with Nimbus Sans (1.4% there, 0.36% on macOS).
- The grid lines are dotted in Lean and dashed with `2` in Julia, so `grid_lines` and
  `axes_plot` differ in 0.03% and 0.06% of the pixels (see `DEVIATIONS.md`, "Dashed
  strokes").
- `Cases.lean` holds the same diagrams in Lean, written as literally as possible.
- `ref/` holds the reference output of `reference.jl`: one `<case>.svg` per case and
  `bboxes.tsv` (Julia's `boundingbox` of each case). These files are committed, so the tests
  do not need Julia.

Current references: **Julia 1.13.4, Vizagrams.jl 0.2.16 (commit `1d9923a`)**.

## Running

From the root of the repository:

```
(cd docs && lake exe golden .lake/golden)
python3 scripts/golden.py docs/.lake/golden
```

The cases live in the documentation package, rather than in the library's tests, so that
the cases of the tutorials and the gallery can use the definitions of their pages.

This needs `rsvg-convert` (librsvg) and ImageMagick (version 7, or 6 as on Ubuntu).

CI draws the images on Linux, where Nimbus Sans stands in for Helvetica, so a case with
text can pass on macOS and fail in CI. To compare as CI does, run

```
scripts/golden-linux.sh
```

It writes the Lean SVGs here and compares them in an Ubuntu container (Docker) with the
packages of the CI workflow; the image is built on the first run (`--rebuild` builds it
again). Its Ubuntu version must follow the `ubuntu-latest` of GitHub Actions.

For each case,
`scripts/golden.py` does three things:

- It checks that the Lean bounding box equals Julia's.
- It draws both SVGs in Julia's viewBox at the same pixel size and compares the pixels. At
  most 1% of the pixels may differ.
- It checks that a copy shifted by 2% fails the comparison, so the threshold is known to
  catch small misplacements.

CI runs the same commands after `lake build`.

## Adding a case

1. Add the diagram to `cases` in `reference.jl` and, with the same name, to `cases` in
   `Cases.lean`.
2. Regenerate the references (see below) and commit the new files in `ref/`.

## Updating the references after a new Vizagrams.jl release

1. Install Julia (for example with [juliaup](https://github.com/JuliaLang/juliaup)) and make
   an environment with the new Vizagrams.jl:

   ```
   julia --project=/tmp/vizagrams-env -e 'using Pkg; Pkg.add(["Vizagrams", "StructArrays", "StatsBase", "DataFrames", "Transducers"])'
   ```

   (StructArrays holds the data of the graphic expression cases; StatsBase and DataFrames
   are used by the gallery and tutorial cases, as in Vizagrams.jl's documentation, and
   Transducers by the trail study notebook. The CSV
   files of `docs/Docs/Gallery/data` and `docs/Docs/Tutorials/data` are read without CSV.jl,
   the cars dataset is read from `docs/Docs/Tutorials/data/cars.csv` (no VegaDatasets.jl),
   and the random data of the PCA page and of tutorial 7 is read from
   `docs/Docs/Gallery/data/pca.csv` and `docs/Docs/Tutorials/data/admissions.csv`, so
   Distributions.jl and MultivariateStats.jl are not needed.)

   Use `Pkg.develop(path="<clone of Vizagrams.jl>")` instead to test a specific commit.
2. Regenerate the references:

   ```
   julia --project=/tmp/vizagrams-env docs/Golden/reference.jl
   ```

3. Update the versions in the header of `reference.jl` and in this file.
4. Run the golden tests. Review every changed file in `ref/` with `git diff`. Each case that
   now fails is either a change that the port should follow, or a new difference that should
   be listed in `DEVIATIONS.md`.
