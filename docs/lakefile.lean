import Lake
open Lake DSL

/-
The documentation site, built with Verso. A package of its own so that the library does not
depend on Verso. Illuminate is required first, at the tag of the library, so that both
Vizagrams and Verso use the same revision.
-/
require illuminate from git
  "https://github.com/leanprover/illuminate" @ "v4.37.0-rc2"
require vizagrams from ".."
require verso from git
  "https://github.com/leanprover/verso" @ "v4.37.0-rc2"

package «vizagrams-docs» where
  leanOptions := #[⟨`autoImplicit, false⟩, ⟨`relaxedAutoImplicit, false⟩,
    -- the width of the code blocks of the pages (Verso warns over 60 columns by default)
    ⟨`weak.verso.code.warnLineLength, (80 : Nat)⟩,
    -- a linter of Mathlib (a dependency of the library), which warns about a page and a mark
    -- of the same name
    ⟨`weak.linter.dupNamespace, false⟩]

lean_lib Docs where

/-- The golden test cases: drawings compared with Vizagrams.jl (`Golden/README.md`). Here
rather than in the library, so that the cases of the tutorials and the gallery can use the
definitions of their pages. -/
lean_lib Golden where

/-- `lake exe golden <dir>`: the SVGs of the golden test cases, compared with Vizagrams.jl by
`scripts/golden.py`. -/
lean_exe golden where
  root := `Golden.Main

/-- `lake exe docs` writes the site to `_out/`. -/
@[default_target]
lean_exe docs where
  root := `DocsMain
  supportInterpreter := true
