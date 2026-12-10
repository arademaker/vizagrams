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

## Pages

- `Docs.lean`: the home page (introduction and quickstart) and the table of contents.
- `Docs/Tutorials/*.lean`: the tutorials of Vizagrams.jl.
- `Docs/Viz.lean`: `fig d (height := h)`, the counterpart of Vizagrams.jl's
  `draw(d, height = h)`.
- `Docs/VizBlock.lean`: the `viz` code block, which renders a figure as inline SVG, one
  diagram unit per CSS pixel, and the `vizagramsJl` directive, which shows the Julia code of
  the examples in a collapsed block.

A page is a `#doc (Manual)` module. Its `lean` code blocks are elaborated when the site is
built, and a `viz` block evaluates a figure:

````
```lean
def square : 𝕋 Mark := (Prim.square 1 : Mark)
```

```viz
fig (rotate (π / 4) * square) (height := 100)
```

:::vizagramsJl
```
draw(R(π/4)*Square(), height=100)
```
:::
````
