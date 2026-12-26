import Lake
open Lake DSL

/-
The library depends on Illuminate (rendering to SVG and the infoview widget) and on CSLib (the
free monad of diagrams), both pinned to the tag matching the toolchain in `lean-toolchain`.
Upgrade them together.
-/
require illuminate from git
  "https://github.com/leanprover/illuminate" @ "v4.37.0-rc2"

/- `𝕋` is CSLib's `PFunctor.FreeM`. CSLib depends on Mathlib. -/
require cslib from git
  "https://github.com/leanprover/cslib" @ "v4.37.0-rc2"

package «vizagrams» where
  -- Unbound names are errors instead of new implicit variables (as in Illuminate).
  leanOptions := #[⟨`autoImplicit, false⟩, ⟨`relaxedAutoImplicit, false⟩]

/-- Typed data tables. Independent of Vizagrams: nothing in `DataTable/` imports it (checked
in CI), so it can later become a package of its own. -/
@[default_target]
lean_lib «DataTable» where

/-- The Vizagrams library. -/
@[default_target]
lean_lib «Vizagrams» where

/-- Tests: `#guard`-based validation of the library plus tutorials. Built by default so
that CI fails on any regression. -/
@[default_target]
lean_lib «VizagramsTest» where
  roots := #[`Test]
  globs := #[.submodules `Test]

/-- Examples (README quick start, chess board, …). Built by default so they stay in sync
with the library. -/
@[default_target]
lean_lib «VizagramsExamples» where
  roots := #[`Examples]
  globs := #[.submodules `Examples]
