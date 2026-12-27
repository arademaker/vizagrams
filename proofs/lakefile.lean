import Lake
open Lake DSL

/-
Proofs about the free monad of diagrams. A package of its own, so that the library does not
depend on CSLib and Mathlib.
-/
require vizagrams from ".."
require cslib from git "https://github.com/leanprover/cslib" @ "v4.37.0-rc2"

package «vizagrams-proofs» where
  leanOptions := #[⟨`autoImplicit, false⟩, ⟨`relaxedAutoImplicit, false⟩]

/-- The laws of `𝕋` and of drawing, without CSLib or Mathlib. -/
@[default_target]
lean_lib FreeMonadLaws where

/-- `𝕋` is isomorphic to CSLib's free monad of a polynomial functor. -/
@[default_target]
lean_lib CslibBridge where
