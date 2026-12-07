import Lake
open Lake DSL

/-
Mathlib is pinned to the revision recorded in `lake-manifest.json`, which matches
the toolchain in `lean-toolchain` (v4.20.0-rc5). Upgrade both together.
-/
require mathlib from git
  "https://github.com/leanprover-community/mathlib4" @ "ae681ea322406e291843c3a77927dde5b6a5f593"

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
