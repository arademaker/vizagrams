# Documentation site

The documentation site of Vizagrams, a [Verso](https://github.com/leanprover/verso) manual. It
is a Lake package of its own, so that the library does not depend on Verso; it requires the
library by path (`..`).

```
cd docs
lake build
lake exe docs --depth 2      # writes the site to _out/html-multi
python3 -m http.server -d _out/html-multi
```

The CI (`.github/workflows/docs.yml`) builds the site on every pull request and deploys it to
GitHub Pages on pushes to `main`.

It also holds the golden tests (`Golden/`, see [Golden/README.md](Golden/README.md)), which
compare the drawings with Vizagrams.jl; the CI runs them after building the site.

## Pages

- `Docs.lean`: the home page (introduction and quickstart) and the table of contents.
- `Docs/Tutorials/*.lean`: the tutorials of Vizagrams.jl, with their data in
  `Docs/Tutorials/data/`.
- `Docs/Gallery/*.lean`: the gallery of Vizagrams.jl, with its data in `Docs/Gallery/data/`.
- `Docs/Viz.lean`: `fig d (height := h)` and `fig d (width := some w)`, the counterparts of
  Vizagrams.jl's `draw(d, height = h)` and `draw(d, width = w)`.
- `Docs/Bib.lean`: the bibliography, cited with Verso's `{citep Docs.Bib.…}[]`.
- `Docs/Theme.lean`: light gray code blocks, with line numbers (a small script).
- `Docs/VizBlock.lean`: the `viz` code block, which shows the code of a figure, highlighted,
  and renders the figure below it as inline SVG, one diagram unit per CSS pixel.

A page is a `#doc (Manual)` module. Its `lean` code blocks are elaborated when the site is
built, and a `viz` block shows and evaluates a figure:

````
```lean
def square : 𝕋 Mark := (Prim.square 1 : Mark)
```

```viz
fig (rotate (π / 4) * square) (height := 100)
```
````
