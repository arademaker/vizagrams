import Lake
open Lake DSL

/-
The library depends only on ProofWidgets (for in-editor `#html` rendering), pinned to the
release matching the toolchain in `lean-toolchain`. Upgrade both together.
-/
require proofwidgets from git
  "https://github.com/leanprover-community/ProofWidgets4" @ "v0.0.122"

package «vizagrams» where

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
