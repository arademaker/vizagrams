# Proofs about the free monad of diagrams

For the `𝕋` that the library defines by hand (`Vizagrams/FreeMonad.lean`). A package of its own:

- `FreeMonadLaws.lean`: the monad laws, the uniqueness of the fold, compositionality
  (`flat_bind`) and the monoid laws of drawn diagrams. It needs neither CSLib nor Mathlib.
- `CslibBridge.lean`: `𝕋` is isomorphic to CSLib's `PFunctor.FreeM`, as a monad and with its fold.

```
cd proofs
lake exe cache get    # Mathlib, compiled
lake build
```

This branch keeps the proofs; it has no pull request. It is the alternative to #98, which
defines `𝕋` as CSLib's `PFunctor.FreeM` instead (see also #25, #84 and #86).

AI disclosure: written with Claude Code (Claude Opus 5.6) under the author's direction.
